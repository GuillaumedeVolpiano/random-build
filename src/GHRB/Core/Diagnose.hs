-- | Pure helpers turning emerge output and build logs into one-line
-- summaries of why a package failed.
module GHRB.Core.Diagnose
  ( -- * Generic helpers
    stripAnsi
  , cleanLines
    -- * Resolution failures
  , summarizeResolve
    -- * Downgrades
  , Downgrade(..)
  , findDowngrades
  , downgradeAtom
  , prettyDowngrade
    -- * Build failures
  , FailedBuild(..)
  , findFailedBuilds
  , BuildDiagnosis(..)
  , CabalDep(..)
  , diagnoseBuildLog
  ) where

import           Control.Monad (guard)
import           Data.Char  (isDigit, isSpace)
import           Data.List  (isInfixOf, isPrefixOf, isSuffixOf, nub,
                             stripPrefix)
import           Data.Maybe (fromMaybe, listToMaybe, mapMaybe)

-- * Generic helpers

-- | Remove ANSI escape sequences (CSI sequences such as colours).
stripAnsi :: String -> String
stripAnsi ('\ESC':'[':rest) =
  case dropWhile (\c -> c < '@' || c > '~') rest of
    []      -> []
    (_:xs)  -> stripAnsi xs
stripAnsi ('\ESC':rest) = stripAnsi rest
stripAnsi (c:rest) = c : stripAnsi rest
stripAnsi [] = []

-- | Strip escape codes and carriage returns, then split into lines.
cleanLines :: String -> [String]
cleanLines = lines . filter (/= '\r') . stripAnsi

trim :: String -> String
trim = dropWhileEnd' isSpace . dropWhile isSpace
  where
    dropWhileEnd' p = reverse . dropWhile p . reverse

-- | Remove the " * " prefix that portage's einfo/eerror put on lines.
unstar :: String -> String
unstar l =
  case dropWhile isSpace l of
    ('*':rest) -> dropWhile isSpace rest
    other      -> other

joinWith :: String -> [String] -> String
joinWith _ []     = ""
joinWith sep (x:xs) = x ++ concatMap (sep ++) xs

-- | Keep at most n items, mentioning how many were dropped.
capList :: Int -> [String] -> [String]
capList n xs
  | length xs <= n = xs
  | otherwise = take n xs ++ ["+" ++ show (length xs - n) ++ " more"]

-- | Text between the first pair of matching delimiters.
between :: Char -> Char -> String -> Maybe String
between open close s =
  case dropWhile (/= open) s of
    (_:rest) ->
      case break (== close) rest of
        (inside, _:_) -> Just inside
        _             -> Nothing
    [] -> Nothing

-- | Text quoted by any of the usual quote styles (GHC uses ‘…’, older
-- tools `…' or "…").
quoted :: String -> Maybe String
quoted s =
  listToMaybe
    . mapMaybe (\(o, c) -> between o c s)
    . filter (\(o, _) -> o `elem` s)
    $ [('‘', '’'), ('`', '\''), ('"', '"'), ('\'', '\'')]

-- | Turn a portage package description such as
-- @(dev-haskell/foo-1.0:0/1.0::haskell, installed)@ or
-- @dev-haskell/foo-1.0:0/1.0::haskell@ into @dev-haskell/foo-1.0@,
-- appending @(installed)@ when relevant.
shortPkg :: String -> String
shortPkg s = cpv ++ installedMark
  where
    body = fromMaybe (trim s) (between '(' ')' s)
    cpv = takeWhile (\c -> c /= ':' && c /= ',' && not (isSpace c)) body
    installedMark
      | ", installed" `isInfixOf` body = " (installed)"
      | otherwise = ""

-- | Split a cpv (category/name-version) into (category/name, version).
splitCpv :: String -> Maybe (String, String)
splitCpv cpv = go (reverse (hyphens cpv))
  where
    hyphens str = [i | (i, '-') <- zip [0 :: Int ..] str]
    go [] = Nothing
    go (i:is) =
      let (cp, rest) = splitAt i cpv
          ver = drop 1 rest
       in case ver of
            ('r':ds)
              | not (null ds) && all isDigit ds -> go is
            (d:_)
              | isDigit d -> Just (cp, ver)
            _ -> go is

-- * Resolution failures

-- | Summarize, on one line, why emerge could not compute a dependency
-- graph.
summarizeResolve :: String -> String
summarizeResolve output =
  case concatMap ($ ls) detectors of
    [] -> fallback
    xs -> joinWith "; " (nub xs)
  where
    ls = cleanLines output
    detectors =
      [ slotConflicts
      , noEbuilds
      , requiredUse
      , neededChanges
      , blockers
      , circular
      ]
    fallback =
      maybe
        "unknown resolution failure (see log)"
        trim
        (listToMaybe
           [ l
           | l <- ls
           , let t = dropWhile isSpace l
           , "!!!" `isPrefixOf` t
               || "emerge:" `isPrefixOf` t
               || "Error" `isPrefixOf` unstar t
           ])

-- | The first @(dependency required by "…")@ line after index i.
requiredByAfter :: [String] -> String
requiredByAfter rest =
  case [ l | l <- take 30 rest, "(dependency required by" `isPrefixOf` trim l] of
    (l:_) -> maybe "" ((" (required by " ++) . (++ ")") . shortPkg) (quoted l)
    []    -> ""

slotConflicts :: [String] -> [String]
slotConflicts ls =
  case dropWhile (not . ("Multiple package instances within a single" `isInfixOf`)) ls of
    [] -> []
    (_:rest) -> map renderConflict (groupConflicts (takeWhile notEnd rest))
  where
    notEnd l =
      not
        (any (`isPrefixOf` trim l)
           [ "It may be possible"
           , "It might be possible"
           , "For more information"
           , "NOTE:"
           , "!!! The slot conflict"
           , "!!! Enabling --newuse"
           ])
    -- A slot atom header sits in column 0; instances are indented by two
    -- and start with '('; parents are indented further.
    isHeader l =
      case l of
        (c:_) -> not (isSpace c) && '/' `elem` l && not ("!!!" `isPrefixOf` l)
        []    -> False
    isInstance l = "  (" `isPrefixOf` l && not ("   " `isPrefixOf` l)
    groupConflicts [] = []
    groupConflicts (l:rest)
      | isHeader l =
        let (body, rest') = break isHeader rest
         in (trim l, instances body) : groupConflicts rest'
      | otherwise = groupConflicts rest
    instances [] = []
    instances (l:rest)
      | isInstance l =
        let (body, rest') = break isInstance rest
         in (shortPkg l, mapMaybe parent body) : instances rest'
      | otherwise = instances rest
    parent l =
      case breakOn " required by " (trim l) of
        Just (atom, who) -> Just (atom ++ " by " ++ shortPkg who)
        Nothing
          | "(and " `isPrefixOf` trim l ->
            Just (takeWhile (/= ' ') (drop 5 (trim l)) ++ " more")
          | otherwise -> Nothing
    renderConflict (slot, insts) =
      "slot conflict on "
        ++ slot
        ++ ": "
        ++ joinWith
             " vs "
             [ pkg ++ if null ps then "" else " [" ++ joinWith ", " (capList 2 ps) ++ "]"
             | (pkg, ps) <- insts
             ]

breakOn :: String -> String -> Maybe (String, String)
breakOn needle = go ""
  where
    go _ [] = Nothing
    go acc s@(c:cs)
      | needle `isPrefixOf` s = Just (reverse acc, drop (length needle) s)
      | otherwise = go (c : acc) cs

noEbuilds :: [String] -> [String]
noEbuilds = go
  where
    go [] = []
    go (l:rest)
      | Just r <- stripPrefix "emerge: there are no ebuilds built with USE flags to satisfy " t =
        ("no ebuild with the right USE flags satisfies " ++ atomOf r ++ requiredByAfter rest)
          : go rest
      | Just r <- stripPrefix "emerge: there are no ebuilds to satisfy " t =
        ("no ebuild satisfies " ++ atomOf r ++ requiredByAfter rest) : go rest
      | Just r <- stripPrefix "!!! All ebuilds that could satisfy " t =
        ("all ebuilds satisfying "
           ++ atomOf r
           ++ " are masked"
           ++ maskReason rest
           ++ requiredByAfter rest)
          : go rest
      | otherwise = go rest
      where
        t = trim l
    atomOf r = fromMaybe (takeWhile (not . isSpace) r) (quoted r)
    maskReason rest =
      case [ m | l <- take 10 rest, "- " `isPrefixOf` l, Just m <- [maskedBy l]] of
        (m:_) -> " (" ++ m ++ ")"
        []    -> ""
    maskedBy l =
      ("masked by: " ++) . takeWhile (/= ')') . snd <$> breakOn "(masked by: " l

requiredUse :: [String] -> [String]
requiredUse = go
  where
    go [] = []
    go (l:rest)
      | "has unmet requirements" `isInfixOf` l =
        let pkg =
              case [ x | x <- take 5 rest, "- " `isPrefixOf` x] of
                (x:_) -> shortPkg (drop 2 x)
                []    -> maybe "?" shortPkg (quoted l)
            constraint =
              case dropWhile (not . ("REQUIRED_USE flag constraints" `isInfixOf`)) rest of
                (_:c:_) -> ": " ++ trim c
                _       -> ""
         in ("REQUIRED_USE unmet for " ++ pkg ++ constraint ++ requiredByAfter rest)
              : go rest
      | otherwise = go rest

neededChanges :: [String] -> [String]
neededChanges = go
  where
    go [] = []
    go (l:rest)
      | Just r <- stripPrefix "The following " (trim l)
      , "are necessary to proceed" `isInfixOf` r =
        let kind = trim (fromMaybe r (fst <$> breakOn " are necessary" r))
            block = takeWhile (not . null . trim) (drop 1 rest)
            changes = [trim x | x <- block, not ("#" `isPrefixOf` trim x)]
            reqBy =
              case mapMaybe (stripPrefix "# required by " . trim) block of
                (x:_) -> " (required by " ++ shortPkg (takeWhile (/= ' ') x) ++ ")"
                []    -> ""
         in ("needs " ++ kind ++ ": " ++ joinWith ", " (capList 3 changes) ++ reqBy)
              : go rest
      | otherwise = go rest

blockers :: [String] -> [String]
blockers ls
  | any ("cannot be installed" `isInfixOf`) ls
      || any ("at the same time on the same system" `isInfixOf`) ls =
    case [ trim (drop 1 (dropWhile (/= ']') l)) | l <- ls, "[blocks B" `isPrefixOf` trim l] of
      [] -> ["blocker conflict (see log)"]
      bs -> ["blocker: " ++ joinWith ", " (capList 3 bs)]
  | otherwise = []

circular :: [String] -> [String]
circular ls =
  case dropWhile (not . ("circular dependencies:" `isInfixOf`)) ls of
    [] -> []
    (_:rest) ->
      let pkgs =
            nub
              [ shortPkg l
              | l <- takeWhile (not . null . trim) (dropWhile (null . trim) rest)
              , '(' `elem` l
              ]
       in ["circular dependencies between " ++ joinWith ", " (capList 4 pkgs)]

-- * Downgrades

data Downgrade = Downgrade
  { dgPackage :: String -- ^ category/name
  , dgFrom    :: String -- ^ installed version
  , dgTo      :: String -- ^ version emerge wanted
  , dgSlot    :: Maybe String
  } deriving (Show, Eq)

-- | Find the downgrades in the merge list of an emerge --pretend output.
findDowngrades :: String -> [Downgrade]
findDowngrades = mapMaybe parseLine . cleanLines
  where
    parseLine l = do
      rest <- stripPrefix "[" (dropWhile isSpace l)
      let (flags, rest') = break (== ']') rest
      kind <- listToMaybe (words flags)
      guard (kind `elem` ["ebuild", "binary"] && 'D' `elem` drop (length kind) flags)
      (newPkg:_) <- Just (words (drop 1 rest'))
      old <- between '[' ']' (drop 1 rest')
      let cpv = takeWhile (/= ':') newPkg
          slot =
            case dropWhile (/= ':') newPkg of
              (':':s)
                | not (":" `isPrefixOf` s) ->
                  Just (takeWhile (\c -> c /= '/' && c /= ':') s)
              _ -> Nothing
      (cp, newVer) <- splitCpv cpv
      pure
        Downgrade
          { dgPackage = cp
          , dgFrom = takeWhile (\c -> c /= ':' && c /= ',') old
          , dgTo = newVer
          , dgSlot = slot
          }

-- | An atom requiring the currently installed version (or better), used to
-- ask portage why it cannot be kept.
downgradeAtom :: Downgrade -> String
downgradeAtom d =
  ">=" ++ dgPackage d ++ "-" ++ dgFrom d ++ maybe "" (':' :) (dgSlot d)

prettyDowngrade :: Downgrade -> String
prettyDowngrade d = dgPackage d ++ " " ++ dgFrom d ++ " -> " ++ dgTo d

-- * Build failures

data FailedBuild = FailedBuild
  { fbCpv     :: String
  , fbLogFile :: Maybe FilePath
  } deriving (Show, Eq)

-- | Find which packages failed, and where their logs are, in the output of
-- an emerge run.
findFailedBuilds :: String -> [FailedBuild]
findFailedBuilds output =
  case summary of
    [] -> fromErrors
    fs -> fs
  where
    ls = map unstar (cleanLines output)
    summary =
      case dropWhile (not . ("failed to build, install" `isInfixOf`)) ls of
        [] -> []
        (_:rest) ->
          parseSummary
            . takeWhile (not . null . trim)
            . dropWhile (null . trim)
            $ dropWhile (\l -> not (null (trim l)) && not ("(" `isPrefixOf` l)) rest
    parseSummary [] = []
    parseSummary (l:rest)
      | "(" `isPrefixOf` l =
        let logFile =
              case rest of
                (n:_)
                  | ", Log file:" `isSuffixOf` l -> between '\'' '\'' n
                _ -> Nothing
         in FailedBuild (shortCpv l) logFile : parseSummary rest
      | otherwise = parseSummary rest
    shortCpv = takeWhile (\c -> c /= ':' && c /= ',') . drop 1
    -- Fallback: the eerror block printed when a phase dies.
    fromErrors =
      nub
        [ FailedBuild cpv (logAfter rest)
        | (l:rest) <- tailsOf ls
        , Just r <- [stripPrefix "ERROR: " l]
        , " failed" `isInfixOf` r
        , let cpv = takeWhile (\c -> c /= ':' && not (isSpace c)) r
        ]
    logAfter rest =
      listToMaybe
        [ p
        | l <- take 40 rest
        , "build log is located at" `isInfixOf` l
        , Just p <- [between '\'' '\'' l]
        ]

tailsOf :: [a] -> [[a]]
tailsOf [] = []
tailsOf xs@(_:rest) = xs : tailsOf rest

-- | A dependency Cabal reported as missing at configure time.
data CabalDep = CabalDep
  { cdName       :: String
  , cdConstraint :: String -- ^ the whole entry, e.g. "foo >=1.2 && <1.3"
  } deriving (Show, Eq)

data BuildDiagnosis
  = ConfigureDeps [CabalDep]
    -- ^ Cabal refused to configure; whether these are bounds problems or
    -- absent packages has to be checked against the package database.
  | Diagnosis String
  deriving (Show, Eq)

-- | Classify a build log.
diagnoseBuildLog :: String -> BuildDiagnosis
diagnoseBuildLog logText =
  fromMaybe (Diagnosis (phaseLabel ++ dieMessage)) . listToMaybe $ mapMaybe ($ ls) rules
  where
    ls = cleanLines logText
    phase =
      listToMaybe
        [ takeWhile (not . isSpace) p
        | l <- ls
        , Just r <- [stripPrefix "ERROR: " (unstar l)]
        , Just (_, p) <- [breakOn " failed (" r]
        ]
    phaseLabel = maybe "" (++ ": ") phase
    dieMessage =
      case dropWhile (not . isErrorLine) ls of
        (_:rest) ->
          case [ m | l <- take 5 rest, let m = unstar l, not (null m)
               , not ("Call stack" `isPrefixOf` m), not ("ERROR:" `isPrefixOf` m) ] of
            (m:_) -> m
            []    -> "failed (see log)"
        [] -> "failed (see log)"
    isErrorLine l = "ERROR: " `isPrefixOf` unstar l && " failed (" `isInfixOf` l
    inPhase ps = maybe True (`elem` ps) phase
    rules =
      [ \x -> if inPhase ["configure"] then configureDeps x else Nothing
      , \x -> if inPhase ["configure", "compile", "test"] then requiredProgram x else Nothing
      , \x -> if inPhase ["test"] then testFailure x else Nothing
      , \x -> if inPhase ["compile", "test", "install"] then missingModule x else Nothing
      , \x -> if inPhase ["compile", "test", "install"] then compileError x else Nothing
      , \x -> if inPhase ["compile", "test", "install"] then linkError x else Nothing
      , collisions
      ]
    withPhase def msg = Diagnosis (fromMaybe def phase ++ ": " ++ msg)
    configureDeps xs =
      case dropWhile (not . ("Encountered missing" `isInfixOf`)) xs of
        [] -> Nothing
        (_:rest) ->
          let block =
                takeWhile
                  (\l ->
                     not (null (trim l))
                       && not (any (`isPrefixOf` dropWhile isSpace l) ["*", "!!!", ">>>"]))
                  rest
              entries = filter (not . null) . map trim . splitOn ',' $ unwords (map trim block)
              deps =
                [ CabalDep (takeWhile (\c -> c /= ':' && not (isSpace c)) e) e
                | e <- entries
                ]
           in if null deps then Nothing else Just (ConfigureDeps deps)
    requiredProgram xs =
      listToMaybe
        [ withPhase "configure" ("missing build tool: " ++ trim (dropTillProgram l))
        | l <- xs
        , "is required but" `isInfixOf` l
        ]
    dropTillProgram l =
      case breakOn "The " l of
        Just (_, r) -> "The " ++ r
        Nothing     -> l
    testFailure xs =
      let suites =
            nub [ takeWhile (/= ':') r
                | l <- xs
                , Just r <- [stripPrefix "Test suite " (trim l)]
                , ": FAIL" `isInfixOf` r ]
          counts =
            [ trim l
            | l <- xs
            , let t = trim l
            , ("examples," `isInfixOf` t && "failure" `isInfixOf` t)
                || ("tests failed" `isInfixOf` t && " out of " `isInfixOf` t)
                || ("Cases:" `isPrefixOf` t && "Failures:" `isInfixOf` t)
            ]
       in if null suites && null counts
            then Nothing
            else Just
                   (Diagnosis
                      ("test: "
                         ++ (if null suites
                               then "failed"
                               else "suite " ++ joinWith ", " suites ++ " failed")
                         ++ maybe "" (\c -> " (" ++ c ++ ")") (listToMaybe (reverse counts))))
    missingModule xs =
      listToMaybe
        [ withPhase "compile" msg
        | (l:rest) <- tailsOf xs
        , let t = trim l
        , "Could not find module" `isInfixOf` t || "Could not load module" `isInfixOf` t
        , Just m <- [quoted (dropTill "module" t)]
        , let hidden =
                listToMaybe
                  [ p
                  | x <- take 6 rest
                  , "hidden package" `isInfixOf` x
                  , Just p <- [quoted (dropTill "hidden package" x)]
                  ]
              msg =
                case hidden of
                  Just p ->
                    "module " ++ m ++ " is in hidden package " ++ p
                      ++ " (not in build-depends)"
                  Nothing -> "missing dependency: module " ++ m ++ " not found"
        ]
    dropTill needle s = maybe s snd (breakOn needle s)
    compileError xs =
      listToMaybe
        [ withPhase "compile" (loc ++ ": " ++ msg)
        | (l:rest) <- tailsOf xs
        , not ("*" `isPrefixOf` dropWhile isSpace l)
        , Just (loc, after) <- [breakOn ": error:" l]
        , not (null loc)
        , not (any isSpace (trim loc))
        , let sameLine = trim (dropGhcCode after)
              msg =
                if null sameLine
                  then maybe "error" trim (listToMaybe (filter (not . null . trim) rest))
                  else sameLine
        ]
    dropGhcCode s =
      case dropWhile isSpace s of
        ('[':r) -> drop 1 (dropWhile (/= ']') r)
        other   -> other
    linkError xs =
      listToMaybe
        [ withPhase "compile" ("link: " ++ trim (dropTill "undefined reference" l))
        | l <- xs
        , "undefined reference to" `isInfixOf` l
        ]
    collisions xs
      | any ("NOT merged due to file collisions" `isInfixOf`) xs =
        Just (Diagnosis "merge: file collisions with installed packages")
      | otherwise = Nothing

splitOn :: Char -> String -> [String]
splitOn c s =
  case break (== c) s of
    (a, _:rest) -> a : splitOn c rest
    (a, [])     -> [a]
