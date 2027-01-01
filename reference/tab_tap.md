# Record a Tabulation Snapshot in a Pipeline

Deprecated since tidyaudit 0.3.0. Please use
[`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)
instead, or
[`tab()`](https://fpcordeiro.github.io/tidyaudit/reference/tab.md) for a
single table.

Works like
[`audit_tap()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_tap.md),
and the snapshot also keeps the result of
[`tab()`](https://fpcordeiro.github.io/tidyaudit/reference/tab.md).

## Usage

``` r
tab_tap(
  .data,
  ...,
  .trail,
  .label = NULL,
  .wt = NULL,
  .sort = c("value_asc", "value_desc", "freq_desc", "freq_asc"),
  .cutoff = NULL,
  .na = c("include", "exclude", "only"),
  .display = c("count", "row_pct", "col_pct", "total_pct"),
  .numeric_summary = TRUE,
  .cols_include = NULL,
  .cols_exclude = NULL
)
```

## Arguments

- .data:

  A data frame.

- ..., .wt, .sort, .cutoff, .na, .display:

  Passed on to
  [`tab()`](https://fpcordeiro.github.io/tidyaudit/reference/tab.md).

- .trail:

  An audit trail made by
  [`audit_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_trail.md).

- .label:

  Name of the snapshot, which must be new in the trail. Defaults to
  `"step_1"`, `"step_2"` and so on.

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
[`audit_tap()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_tap.md),
[`audit_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_trail.md)

## Examples

``` r
trail <- audit_trail("example")
mtcars |>
  tab_tap(cyl, .trail = trail, .label = "raw") |>
  dplyr::filter(mpg > 20) |>
  tab_tap(cyl, .trail = trail, .label = "filtered")
audit_report(trail)
#> ── Audit Report: "example" ─────────────────────────────────────────────────────
#> Created: 2027-01-01 22:29:06
#> Total snapshots: 2
#> 
#> 
#> ── Audit Trail: "example" ──────────────────────────────────────────────────────
#> Created: 2027-01-01 22:29:06
#> Snapshots: 2
#> 
#>   #  Label     Rows  Cols  NAs  Type
#>   ─  ────────  ────  ────  ───  ────
#>   1  raw         32    11    0  tap 
#>      ↳ tab(cyl): [complex — see audit_report()]
#>   2  filtered    14    11    0  tap 
#>      ↳ tab(cyl): [complex — see audit_report()]
#> 
#> Changes:
#>   From  To        Rows  Cols  NAs
#>   ────  ────────  ────  ────  ───
#>   raw   filtered   -18     =    =
#> 
#> ── Detailed Diffs ──────────────────────────────────────────────────────────────
#> 
#> 
#> ── Audit Diff: "raw" → "filtered" ──
#> 
#>   Metric  Before  After  Delta
#>   ──────  ──────  ─────  ─────
#>   Rows        32     14    -18
#>   Cols        11     11      =
#>   NAs          0      0      =
#> 
#> ℹ No columns added or removed
#> 
#> Numeric shifts (common columns):
#>     Column  Mean before  Mean after    Shift
#>     ──────  ───────────  ──────────  ───────
#>     mpg           20.09       25.48    +5.39
#>     cyl            6.19        4.43    -1.76
#>     disp         230.72      123.89  -106.83
#>     hp           146.69       88.50   -58.19
#>     drat           3.60        3.98    +0.38
#>     wt             3.22        2.42     -0.8
#>     qsec          17.85       18.82    +0.97
#>     vs             0.44        0.79    +0.35
#>     am             0.41        0.71    +0.31
#>     gear           3.69        4.00    +0.31
#>     carb           2.81        1.86    -0.96
#> 
#> ── Custom Diagnostics ──────────────────────────────────────────────────────────
#> 
#> raw:
#> 
#> ── Tabulation: cyl ─────────────────────────────────────────────────────────────
#> 32 observations
#> 
#>   Value  Freq  Percent    Cum.
#>   ─────  ────  ───────  ──────
#>   4        11    34.4%   34.4%
#>   6         7    21.9%   56.3%
#>   8        14    43.8%  100.0%
#>   ─────  ────  ───────  ──────
#>   Total    32   100.0%        
#> 
#> filtered:
#> 
#> ── Tabulation: cyl ─────────────────────────────────────────────────────────────
#> 14 observations
#> 
#>   Value  Freq  Percent    Cum.
#>   ─────  ────  ───────  ──────
#>   4        11    78.6%   78.6%
#>   6         3    21.4%  100.0%
#>   ─────  ────  ───────  ──────
#>   Total    14   100.0%        
#> 
#> ── Final Snapshot Profile ──────────────────────────────────────────────────────
#> 
#> filtered (14 rows x 11 cols)
#> Column types: 11 numeric
#> ✔ No missing values
#> 
#> Numeric summary:
#>     Column    Min    Mean  Median     Max
#>     ──────  ─────  ──────  ──────  ──────
#>     mpg     21.00   25.48   23.60   33.90
#>     cyl      4.00    4.43    4.00    6.00
#>     disp    71.10  123.89  120.20  258.00
#>     hp      52.00   88.50   94.00  113.00
#>     drat     3.08    3.98    3.91    4.93
#>     wt       1.51    2.42    2.39    3.21
#>     qsec    16.46   18.82   18.75   22.90
#>     vs       0.00    0.79    1.00    1.00
#>     am       0.00    0.71    1.00    1.00
#>     gear     3.00    4.00    4.00    5.00
#>     carb     1.00    1.86    2.00    4.00
#> 
#> ────────────────────────────────────────────────────────────────────────────────
```
