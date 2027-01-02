## R CMD check results

0 errors | 0 warnings | 0 notes

## New in this version

* This is the first version with compiled code: one small C file. It looks up
  whether the values of a vector are already in memory (ALTREP), so that the
  package does not make a lazy file reader read data before the user's script
  does. It reads and changes no values.
* `audit_pipeline()` and `audit_on()` record what a script does to its data
  frames. While an audit runs, one environment is attached to the search path,
  with stand-ins for functions such as `dplyr::left_join()`. This is how the
  audit works, and the help says so. The code reaches `attach()` through
  `get()`, so R CMD check does not list the call.
* When the audit ends, also after an error, the environment is detached, and the
  hooks and the task callback that go with it are removed. Under `Rscript`,
  `audit_on()` also registers a global calling handler for errors. `audit_off()`
  removes it, unless it is called from inside another function. Then the handler
  stays and does nothing. The help says this too.
* Reports go to a temporary file unless the user gives a path.

## Changes for users

* The older audit trail (`audit_trail()`, the `*_tap()` functions and those that
  go with them) is deprecated. The functions still work, and warn once per
  session.
* Two functions now stop where they used to go on: `compare_tables()` when a key
  column has different types in the two tables, such as text and numbers, and
  `audit_transform()` when the result has another type than the input.

## Reverse dependencies

There are none.

## Test environments

* macOS 27 (arm64), R 4.6.1, local
* Ubuntu (latest), R devel, release and oldrel-1, GitHub Actions
* macOS (latest), R release, GitHub Actions
* Windows (latest), R release, GitHub Actions
