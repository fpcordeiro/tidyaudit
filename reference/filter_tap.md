# Operation-Aware Filter Taps

Deprecated since tidyaudit 0.3.0. Please use
[`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)
instead, or
[`filter_keep()`](https://fpcordeiro.github.io/tidyaudit/reference/filter_keep.md)
and
[`filter_drop()`](https://fpcordeiro.github.io/tidyaudit/reference/filter_drop.md)
to check a single filter.

`filter_tap()` keeps the rows that meet the conditions and
`filter_out_tap()` drops them. Both print how many rows were dropped and
add a snapshot of the result to the trail. Without conditions, both
return the input unchanged, while
[`dplyr::filter_out()`](https://dplyr.tidyverse.org/reference/filter.html)
drops every row.

## Usage

``` r
filter_tap(
  .data,
  ...,
  .by = NULL,
  .preserve = FALSE,
  .trail = NULL,
  .label = NULL,
  .stat = NULL,
  .quiet = FALSE,
  .warn_threshold = NULL,
  .numeric_summary = TRUE,
  .cols_include = NULL,
  .cols_exclude = NULL
)

filter_out_tap(
  .data,
  ...,
  .by = NULL,
  .preserve = FALSE,
  .trail = NULL,
  .label = NULL,
  .stat = NULL,
  .quiet = FALSE,
  .warn_threshold = NULL,
  .numeric_summary = TRUE,
  .cols_include = NULL,
  .cols_exclude = NULL
)
```

## Arguments

- .data:

  A data frame.

- ...:

  Filter conditions, evaluated in the context of `.data` using tidy
  evaluation (same as
  [`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html)).

- .by:

  Optional tidy selection of columns to group by for this filter only,
  as in
  [`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html).

- .preserve:

  Keep existing groups even when a group has no rows left. Cannot be
  `TRUE` with `.by`.

- .trail:

  An audit trail made by
  [`audit_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_trail.md).
  Without one, the rows are only filtered, by
  [`filter_keep()`](https://fpcordeiro.github.io/tidyaudit/reference/filter_keep.md)
  or
  [`filter_drop()`](https://fpcordeiro.github.io/tidyaudit/reference/filter_drop.md)
  if `.stat`, `.quiet` or `.warn_threshold` is given.

- .label:

  Name of the snapshot, which must be new in the trail. Defaults to the
  filter and the number of the snapshot, such as `"filter_2"`.

- .stat:

  Numeric column or expression to add up over the dropped rows, as in
  [`filter_keep()`](https://fpcordeiro.github.io/tidyaudit/reference/filter_keep.md).

- .quiet:

  If `TRUE`, print nothing.

- .warn_threshold:

  Numeric between 0 and 1. If set and the proportion of dropped rows
  exceeds this threshold, a warning is issued.

- .numeric_summary:

  If `FALSE`, do not summarize the numeric columns.

- .cols_include, .cols_exclude:

  Names of the columns to describe, or to leave out. Only one of the two
  can be given. By default, every column is described.

## Value

The filtered table.

## See also

Other operation taps:
[`join_tap`](https://fpcordeiro.github.io/tidyaudit/reference/join_tap.md)

## Examples

``` r
orders <- data.frame(id = 1:4, amount = c(100, 200, 300, 400))

trail <- audit_trail("example")
orders |>
  audit_tap(trail, "raw") |>
  filter_tap(amount > 150, .trail = trail, .label = "large", .stat = amount)
#> ℹ filter_tap: amount > 150
#> Dropped 1 of 4 rows (25.0%)
#> Stat amount: dropped 100 of 1,000
#>   id amount
#> 1  2    200
#> 2  3    300
#> 3  4    400
trail
#> 
#> ── Audit Trail: "example" ──────────────────────────────────────────────────────
#> Created: 2027-01-02 13:10:38
#> Snapshots: 2
#> 
#>   #  Label  Rows  Cols  NAs  Type                        
#>   ─  ─────  ────  ────  ───  ────────────────────────────
#>   1  raw       4     2    0  tap                         
#>   2  large     3     2    0  filter (dropped 1 rows, 25%)
#> 
#> Changes:
#>   From  To     Rows  Cols  NAs
#>   ────  ─────  ────  ────  ───
#>   raw   large    -1     =    =
```
