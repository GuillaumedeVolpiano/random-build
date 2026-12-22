{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators    #-}

module GHRB.IO
  ( randomBuild
  , terminate
  , allPackages
  , currentUntried
  ) where

import           Control.Exception             (IOException)
import           Control.Monad                 (when)
import qualified Data.ByteString.Char8         as BS (pack)
import           Data.List                     (isSuffixOf)
import qualified Data.Text                     as T (unpack)
import qualified Data.Text.Encoding            as TE (decodeUtf8With)
import           Data.Text.Encoding.Error      (lenientDecode)
import qualified Data.HashSet                  as Set (difference, intersection,
                                                       size)
import           Data.List                     (uncons)
import           Data.Time.Clock               (UTCTime)
import           Distribution.Portage.Types    (Package)
import           Effectful                     (Eff, (:>))
import           Effectful.Concurrent          (Concurrent)
import qualified Effectful.Exception           as E (try)
import           Effectful.FileSystem          (FileSystem)
import qualified Effectful.FileSystem.IO.ByteString as FS (readFile)
import           Effectful.Process             (Process,
                                                readProcessWithExitCode)
import           Effectful.Reader.Static       (Reader, asks)
import           Effectful.State.Static.Shared (State, get, gets, modify)
import           Effectful.Time                (Time, currentTime)
import           FlatParse.Basic               (Result (OK))
import           GHRB.Core                     (addReason, addTried,
                                                commandFailure,
                                                failedResolve,
                                                filePathPackage, hasCompleted,
                                                hasDowngraded, hasFailed,
                                                parseDowngrades,
                                                parsePackageList, prettyPackage,
                                                toDate, updateInstalled)
import           GHRB.Core.Diagnose            (BuildDiagnosis (ConfigureDeps, Diagnosis),
                                                CabalDep (cdConstraint, cdName),
                                                FailedBuild (fbCpv, fbLogFile),
                                                diagnoseBuildLog,
                                                downgradeAtom, findDowngrades,
                                                findFailedBuilds,
                                                prettyDowngrade,
                                                summarizeResolve)
import           GHRB.Core.Types               (Args,
                                                EmergeResult (BuildFailed, EmergeSuccess),
                                                PackageSet,
                                                PrelimEmergeResult (PrelimEmergeSuccess, ResolveFailed, TriedToDowngrade),
                                                Running (Aborted, Running, Terminated),
                                                St, Stderr, Stdout, failPackage,
                                                getAllPackages, getEmerge,
                                                getExplain,
                                                getHU, getPquery, installed,
                                                package, prettyPrintSt,
                                                successPackage, untried)
import           GHRB.Core.Utils               (prettyFail, prettyMessage,
                                                prettyPreMerge, prettyTry)
import           GHRB.IO.Cmd                   (defaultEmergeArgs,
                                                defaultHUArgs,
                                                defaultPqueryArgs,
                                                installedArgs, repo,
                                                runTransparent)
import           GHRB.IO.Utils                 (bStderr, bStdout, errorMessage,
                                                logOutput,
                                                stderr, stdout)
import           System.Exit                   (ExitCode (ExitFailure, ExitSuccess))

tmpLogRoot :: String
tmpLogRoot = "/tmp/random-pkg-"

-- | Run pquery and parse the package list it prints. On failure, the error
-- describes the command, its exit code and its output.
pqueryPackages ::
     (Process :> es) => FilePath -> [String] -> Eff es (Either String PackageSet)
pqueryPackages pquery args = do
  (exitCode, packageList, stdErr) <- readProcessWithExitCode pquery args ""
  let report = commandFailure pquery args (Just exitCode) packageList stdErr
  pure
    $ case exitCode of
        ExitSuccess ->
          case parsePackageList packageList of
            Just packageSet -> Right packageSet
            Nothing ->
              Left ("could not parse the output of pquery\n" ++ report)
        ExitFailure 127 ->
          Left ("pquery could not be run (is it installed?)\n" ++ report)
        ExitFailure _ -> Left ("pquery failed\n" ++ report)

allPackages ::
     (Process :> es) => FilePath -> Eff es (Either String PackageSet)
allPackages pquery = pqueryPackages pquery (defaultPqueryArgs ++ ["--repo", repo])

runEmerge ::
     (Process :> es, Reader Args :> es)
  => [String]
  -> Package
  -> Eff es (ExitCode, String, String)
runEmerge args pkg =
  asks getEmerge >>= \emerge ->
    readProcessWithExitCode
      emerge
      (defaultEmergeArgs ++ args ++ [T.unpack . prettyPackage $ pkg])
      ""

runHaskellUpdater ::
     ( 
      FileSystem :> es
     , Process :> es
     , Reader Args :> es
     , Concurrent :> es
     )
  => Eff es (ExitCode, Stdout, Stderr)
runHaskellUpdater =
  asks getHU >>= \haskellUpdater -> runTransparent haskellUpdater defaultHUArgs

currentUntried ::
     (FileSystem :> es, Reader Args :> es, Process :> es)
  => Eff es (Either Running PackageSet)
currentUntried = do
  ap <- asks getAllPackages
  rawInstalled <- currentInstalled
  case rawInstalled of
    Left _     -> pure rawInstalled
    Right inst -> pure . Right $ Set.difference ap inst

currentInstalled ::
     (Reader Args :> es, Process :> es, FileSystem :> es)
  => Eff es (Either Running PackageSet)
currentInstalled = do
  pquery <- asks getPquery
  result <- pqueryPackages pquery (installedArgs ++ defaultPqueryArgs)
  case result of
    Right packageSet -> pure (Right packageSet)
    Left err ->
      errorMessage ("Could not get the list of installed packages: " ++ err)
        >> pure (Left Aborted)

tryInstall ::
     ( FileSystem :> es
     , Reader Args :> es
     , Process :> es
     , State St :> es
     , Time :> es
     )
  => Eff es (PrelimEmergeResult, String)
tryInstall = do
  pkg <- gets package
  bStderr . prettyTry $ "Trying " ++ (T.unpack . prettyPackage $ pkg)
  bStderr . prettyMessage $ "Checking for downgrades..."
  (exitCode, output) <- capturePortageOutput pkg
  case exitCode of
    ExitSuccess -> processIfNotDowngrade output
    _           -> currentTime >>= \time -> pure (ResolveFailed time, output)

processIfNotDowngrade ::
     ( Reader Args :> es
     , FileSystem :> es
     , Process :> es
     , State St :> es
     , Time :> es
     )
  => String
  -> Eff es (PrelimEmergeResult, String)
processIfNotDowngrade output = do
  downgrade <- checkForDowngrades output
  if downgrade
    then currentTime >>= \time -> pure (TriedToDowngrade time, output)
    else pure (PrelimEmergeSuccess, output)

install ::
     ( 
     FileSystem :> es
     , State St :> es
     , Reader Args :> es
     , Process :> es
     , Time :> es
     , Concurrent :> es
     )
  => Eff es (EmergeResult, Running)
install = do
  pkg <- gets package
  bStderr . prettyMessage $ "Preliminary emerge run succeeded..."
  (exitCode, stdOut, stdErr) <- runEmerge ["--keep-going=y", "--color=n"] pkg
  time <- currentTime
  let result =
        if exitCode == ExitSuccess
          then EmergeSuccess time
          else BuildFailed time
  if exitCode == ExitSuccess
    then bStderr (successPackage pkg)
    else do
      let output = stdOut ++ stdErr
      bStderr (failPackage pkg)
      logPortageOutput time "build-failed-" pkg output
      explain <- asks getExplain
      when explain $ do
        reason <- diagnoseBuild pkg output
        bStderr . prettyFail $ "    " ++ reason
        modify (addReason pkg reason)
  (exitCode', _, _) <- runHaskellUpdater
  case exitCode' of
    ExitSuccess -> pure (result, Running)
    ExitFailure n -> do
      errorMessage
        $ "haskell-updater failed with exit code " ++ show n ++ ", stopping."
      pure (result, Aborted)

failed ::
     (State St :> es, Reader Args :> es, FileSystem :> es, Process :> es)
  => String
  -> PrelimEmergeResult
  -> Eff es ()
failed output result = do
  pkg <- gets package
  let (prefix, time, message, op) =
        case result of
          ResolveFailed t ->
            ( "resolve-failed-"
            , t
            , " failed while resolving with portage"
            , failedResolve)
          TriedToDowngrade t ->
            ("downgrade-", t, " tried to downgrade", hasDowngraded)
          _ -> undefined
  logPortageOutput time prefix pkg output
  bStderr . prettyPreMerge $ (T.unpack . prettyPackage $ pkg) ++ message
  modify (op time pkg)
  explain <- asks getExplain
  when explain $ do
    reason <-
      case result of
        TriedToDowngrade _ -> explainDowngrades pkg output
        _                  -> pure (summarizeResolve output)
    bStderr . prettyPreMerge $ "    " ++ reason
    modify (addReason pkg reason)

-- | Explain each downgrade found in a --pretend output, by asking portage
-- to keep the installed version and reporting what prevents it.
explainDowngrades ::
     (State St :> es, Reader Args :> es, FileSystem :> es, Process :> es)
  => Package
  -> String
  -> Eff es String
explainDowngrades pkg output =
  case findDowngrades output of
    [] -> pure "downgrade detected, but its target could not be identified"
    ds -> joinReasons <$> mapM explain (take 3 ds)
  where
    explain d = do
      bStderr . prettyMessage
        $ "Looking for the cause of the downgrade of " ++ prettyDowngrade d
      (exitCode, out, err) <-
        runEmerge ["--pretend", "--color=n", downgradeAtom d] pkg
      stderr ("pretend_return: " ++ out ++ err)
      let cause =
            case exitCode of
              ExitSuccess ->
                "keeping " ++ downgradeAtom d ++ " resolves fine, no forced cause"
              _ -> summarizeResolve (out ++ err)
      pure (prettyDowngrade d ++ " (cause: " ++ cause ++ ")")

-- | Summarize, on one line, why the packages of a failed emerge run failed.
diagnoseBuild ::
     (FileSystem :> es, Process :> es, Reader Args :> es)
  => Package
  -> String
  -> Eff es String
diagnoseBuild pkg output =
  case findFailedBuilds output of
    [] -> pure "emerge failed without reporting a failed package (see log)"
    fbs -> joinReasons <$> mapM explain fbs
  where
    target = T.unpack (prettyPackage pkg) ++ "-"
    explain fb = do
      logText <- maybe (pure Nothing) readBuildLog (fbLogFile fb)
      diag <-
        case diagnoseBuildLog <$> logText of
          Nothing -> pure "no readable build log"
          Just (Diagnosis d) -> pure d
          Just (ConfigureDeps deps) -> explainConfigureDeps deps
      let isTarget =
            target `isPrefixOf'` fbCpv fb
      pure
        $ if isTarget
            then fbCpv fb ++ " " ++ diag
            else "dependency " ++ fbCpv fb ++ " " ++ diag
    isPrefixOf' a b = take (length a) b == a

joinReasons :: [String] -> String
joinReasons []     = ""
joinReasons (r:rs) = r ++ concatMap ("; " ++) rs

-- | Read a build log, decompressing it if needed.
readBuildLog ::
     (FileSystem :> es, Process :> es) => FilePath -> Eff es (Maybe String)
readBuildLog path
  | ".gz" `isSuffixOf` path = do
    r <- E.try (readProcessWithExitCode "gzip" ["-dc", path] "")
    pure
      $ case r of
          Right (ExitSuccess, out, _) -> Just out
          Right _                     -> Nothing
          Left e                      -> const Nothing (e :: IOException)
  | otherwise = do
    r <- E.try (FS.readFile path)
    pure
      $ case r of
          Right bytes -> Just (T.unpack (TE.decodeUtf8With lenientDecode bytes))
          Left e      -> const Nothing (e :: IOException)

-- | Tell apart, among the dependencies Cabal could not find, those that are
-- installed in a version outside the bounds and those that are absent.
explainConfigureDeps :: (Process :> es) => [CabalDep] -> Eff es String
explainConfigureDeps deps = do
  found <- mapM (\d -> (,) d <$> installedVersions (cdName d)) deps
  let unknown = [cdConstraint d | (d, Nothing) <- found]
      bounds =
        [ cdConstraint d ++ " (installed " ++ unwords vs ++ ")"
        | (d, Just vs@(_:_)) <- found
        ]
      missing = [cdConstraint d | (d, Just []) <- found]
      section _ [] = []
      section name xs = [name ++ ": " ++ commas xs]
      commas []     = ""
      commas (x:xs) = x ++ concatMap (", " ++) xs
      sections =
        section "out of bounds" bounds
          ++ section "missing dependency" missing
          ++ section "unsatisfied" unknown
  pure $ "configure: " ++ joinSections sections
  where
    joinSections []     = ""
    joinSections (x:xs) = x ++ concatMap ("; " ++) xs

-- | The installed versions of a GHC package: Nothing when ghc-pkg cannot be
-- queried, Just [] when the package is not installed.
installedVersions :: (Process :> es) => String -> Eff es (Maybe [String])
installedVersions name = do
  r <-
    E.try
      (readProcessWithExitCode
         "ghc-pkg"
         ["--simple-output", "field", name, "version"]
         "")
  pure
    $ case r of
        Right (ExitSuccess, out, _)    -> Just (words out)
        Right (ExitFailure 1, _, _)    -> Just []
        Right _                        -> Nothing
        Left e                         -> const Nothing (e :: IOException)

logPortageOutput ::
     (FileSystem :> es, Reader Args :> es)
  => UTCTime
  -> String
  -> Package
  -> String
  -> Eff es ()
logPortageOutput time pathCircumstances pkg output = do
  let fullPath = tmpLogRoot ++ pathCircumstances ++ filePathPackage pkg
  stderr $ "Saving output to " ++ fullPath
  logOutput
    fullPath
    ((T.unpack . toDate $ time)
       ++ "\n"
       ++ (T.unpack . prettyPackage $ pkg)
       ++ "\n"
       ++ output)

totalStats ::
     (State St :> es, Reader Args :> es, Process :> es) => Eff es String
totalStats = do
  inst <- gets installed
  total <- asks getAllPackages
  let is = Set.size . Set.intersection total $ inst
      ts = Set.size total
      pc = (100 * is) `div` ts
  pure
    $ show is
        ++ " installed out of "
        ++ show ts
        ++ " total, "
        ++ show pc
        ++ "%."

terminate ::
     (FileSystem :> es, Reader Args :> es, State St :> es, Process :> es)
  => Eff es ()
terminate = do
  st <- get :: (State St :> es) => Eff es St
  bStdout . prettyPrintSt $ st
  stdout "\n"
  totalStats >>= stdout

capturePortageOutput ::
     (FileSystem :> es, Reader Args :> es, Process :> es)
  => Package
  -> Eff es (ExitCode, String)
capturePortageOutput pkg = do
  emerge <- asks getEmerge
  stderr
    (emerge ++ " " ++ unwords defaultEmergeArgs ++ " " ++ "--pretend --color=y")
  (exitCode, stdOut, stdErr) <- runEmerge ["--pretend", "--color=y"] pkg
  let output = stdOut ++ stdErr
  stderr ("pretend_return: " ++ output)
  pure (exitCode, output)

checkForDowngrades ::
     (FileSystem :> es, Reader Args :> es, State St :> es)
  => String
  -> Eff es Bool
checkForDowngrades portageOutput = do
  let result = parseDowngrades . BS.pack $ portageOutput
  case result of
    OK downgraded _ ->
      if downgraded
        then gets package >>= \pkg ->
               stderr
                 ("Downgrade detected: " ++ (T.unpack . prettyPackage $ pkg))
                 >> pure downgraded
        else stderr "No downgrade detected" >> pure downgraded
    _ -> error "generic parser error"

randomBuild ::
     ( FileSystem :> es
     , State St :> es
     , Reader Args :> es
     , Process :> es
     , Time :> es
     , Concurrent :> es
     )
  => Eff es Running
randomBuild = do
  u <- gets untried
  case uncons u of
    Nothing -> pure Terminated
    Just (pkg, ps) -> do
      modify (\st -> st {package = pkg})
      modify (addTried pkg)
      bStderr . prettyMessage
        $ show (length ps + 1) ++ " packages left to consider.\n"
      (preliminaryEmergeResult, preliminaryOutput) <- tryInstall
      r <-
        case preliminaryEmergeResult of
          PrelimEmergeSuccess -> do
            (emergeResult, running) <- install
            case emergeResult of
              BuildFailed t   -> modify (hasFailed t pkg)
              EmergeSuccess t -> modify (hasCompleted t pkg)
            pure running
          _ -> failed preliminaryOutput preliminaryEmergeResult >> pure Running
      if r == Running
        then do
          rawInstalled <- currentInstalled
          case rawInstalled of
            Left r' -> pure r'
            Right inst ->
              currentTime >>= \time ->
                modify (updateInstalled time ps inst)
                  >> totalStats
                  >>= stderr
                  >> pure r
        else pure r
