# Revision history for gentoo-haskell-random-builder

## 0.3.0.0 -- 2026-12-22

### New features

* Every failure now comes with a one-line explanation, printed when it
  happens and next to the package in the final results:
  * build failures: the failed phase and the cause (dependencies out of
    bounds or missing at configure time, missing build tool, missing
    module, compile or link error, failed test suite, file collision…),
    read from the build log; a failed dependency is named as such;
  * resolution failures: slot conflicts and what pulled each side in,
    unsatisfiable or masked dependencies, REQUIRED_USE, needed
    USE/keyword/mask changes, blockers, circular dependencies;
  * downgrades: what was downgraded and what prevents keeping the
    installed version.
* `--no-explain` (`-n`) turns these explanations off, together with the
  extra work they need (reading build logs, querying `ghc-pkg`, extra
  `emerge --pretend` runs for downgrades).
* The output of failed builds is saved to
  `/tmp/random-pkg-build-failed-<package>.log`.

### Fixes

* When `pquery` fails, the error shows the command run, its exit code and
  its stdout and stderr (#4).
* Fatal errors are always printed, even with `--quiet`, and also go to the
  log file when there is one.
* random-build exits with code 1 when it stops because of an error
  (`pquery` or `haskell-updater` failing).
* A `haskell-updater` failure is reported instead of stopping silently.
* The main loop no longer ignores the result of every other build attempt,
  which could keep it running after a fatal error.

### Breaking changes

* `-e` now stands for `--stderr` and `--emerge` moved to `-E` (both used
  `-e` before).
* random-build uses `containers` instead of `unordered-containers`, and no
  longer needs `Hashable` instances, which portage-hs has dropped. The
  final package lists are now sorted.
* Library API: `Args` has a new `getExplain` field, `St` a new `reasons`
  field, `Running` a new `Aborted` constructor, `allPackages` returns
  `Either String PackageSet`, and the package sets are `Data.Set`s.

## 0.1.0.0 -- YYYY-mm-dd

* First version. Released on an unsuspecting world.
