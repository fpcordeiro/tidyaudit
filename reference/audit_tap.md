# Record a Pipeline Snapshot

Deprecated since tidyaudit 0.3.0. Please use
[`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)
instead.

Adds a snapshot of `.data` to the trail and returns `.data` unchanged.

## Usage

``` r
audit_tap(
  .data,
  .trail,
  .label = NULL,
  .fns = NULL,
  .numeric_summary = TRUE,
  .cols_include = NULL,
  .cols_exclude = NULL
)
```

## Arguments

- .data:

  A data frame.

- .trail:

  An audit trail made by
  [`audit_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_trail.md).

- .label:

  Name of the snapshot, which must be new in the trail. Defaults to
  `"step_1"`, `"step_2"` and so on.

- .fns:

  Named list of functions or formulas to run on `.data`. The snapshot
  keeps their results.

- .numeric_summary:

  If `FALSE`, do not summarize the numeric columns.

- .cols_include, .cols_exclude:

  Names of the columns to describe, or to leave out. Only one of the two
  can be given. By default, every column is described.

## Value

`.data`, invisibly.

## See also

Other audit trail:
[`audit_diff()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_diff.md),
[`audit_report()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_report.md),
[`audit_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_trail.md),
[`tab_tap()`](https://fpcordeiro.github.io/tidyaudit/reference/tab_tap.md)

## Examples

``` r
trail <- audit_trail("example")
mtcars |>
  audit_tap(trail, "raw", .fns = list(cars = nrow)) |>
  dplyr::filter(mpg > 20) |>
  audit_tap(trail, "filtered")
trail
#> 
#> ── Audit Trail: "example" ──────────────────────────────────────────────────────
#> Created: 2027-01-02 13:10:35
#> Snapshots: 2
#> 
#>   #  Label     Rows  Cols  NAs  Type
#>   ─  ────────  ────  ────  ───  ────
#>   1  raw         32    11    0  tap 
#>      ↳ cars: 32
#>   2  filtered    14    11    0  tap 
#> 
#> Changes:
#>   From  To        Rows  Cols  NAs
#>   ────  ────────  ────  ────  ───
#>   raw   filtered   -18     =    =
```
