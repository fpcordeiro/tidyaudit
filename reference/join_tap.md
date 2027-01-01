# Operation-Aware Join Taps

Deprecated since tidyaudit 0.3.0. Please use
[`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)
instead, or
[`validate_join()`](https://fpcordeiro.github.io/tidyaudit/reference/validate_join.md)
to check a single join.

Each function does the dplyr join of the same name and adds a snapshot
of the result to the trail. For a join on equal keys, with `by` given by
name, the snapshot also has the match rates, the relationship between
the tables and whether keys repeat.

## Usage

``` r
left_join_tap(
  .data,
  y,
  ...,
  .trail = NULL,
  .label = NULL,
  .stat = NULL,
  .numeric_summary = TRUE,
  .cols_include = NULL,
  .cols_exclude = NULL
)

right_join_tap(
  .data,
  y,
  ...,
  .trail = NULL,
  .label = NULL,
  .stat = NULL,
  .numeric_summary = TRUE,
  .cols_include = NULL,
  .cols_exclude = NULL
)

inner_join_tap(
  .data,
  y,
  ...,
  .trail = NULL,
  .label = NULL,
  .stat = NULL,
  .numeric_summary = TRUE,
  .cols_include = NULL,
  .cols_exclude = NULL
)

full_join_tap(
  .data,
  y,
  ...,
  .trail = NULL,
  .label = NULL,
  .stat = NULL,
  .numeric_summary = TRUE,
  .cols_include = NULL,
  .cols_exclude = NULL
)

anti_join_tap(
  .data,
  y,
  ...,
  .trail = NULL,
  .label = NULL,
  .stat = NULL,
  .numeric_summary = TRUE,
  .cols_include = NULL,
  .cols_exclude = NULL
)

semi_join_tap(
  .data,
  y,
  ...,
  .trail = NULL,
  .label = NULL,
  .stat = NULL,
  .numeric_summary = TRUE,
  .cols_include = NULL,
  .cols_exclude = NULL
)
```

## Arguments

- .data, y:

  Data frames to join.

- ...:

  Passed on to the dplyr join, such as `by`, `multiple` or `suffix`.

- .trail:

  An audit trail made by
  [`audit_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_trail.md).
  Without one, only the join is done.

- .label:

  Name of the snapshot, which must be new in the trail. Defaults to the
  join and the number of the snapshot, such as `"left_join_2"`.

- .stat:

  Unquoted name of a numeric column that both tables have. It is added
  up over the matched and the unmatched rows, as in
  [`validate_join()`](https://fpcordeiro.github.io/tidyaudit/reference/validate_join.md).
  Without a trail, this prints the result of
  [`validate_join()`](https://fpcordeiro.github.io/tidyaudit/reference/validate_join.md).

- .numeric_summary:

  If `FALSE`, do not summarize the numeric columns.

- .cols_include, .cols_exclude:

  Names of the columns to describe, or to leave out. Only one of the two
  can be given. By default, every column is described.

## Value

The joined table.

## See also

Other operation taps:
[`filter_tap()`](https://fpcordeiro.github.io/tidyaudit/reference/filter_tap.md)

## Examples

``` r
orders <- data.frame(id = 1:4, amount = c(100, 200, 300, 400))
customers <- data.frame(id = c(2, 3, 5), name = c("A", "B", "C"))

trail <- audit_trail("example")
orders |>
  audit_tap(trail, "raw") |>
  left_join_tap(customers, by = "id", .trail = trail, .label = "joined")
#>   id amount name
#> 1  1    100 <NA>
#> 2  2    200    A
#> 3  3    300    B
#> 4  4    400 <NA>
trail
#> 
#> ── Audit Trail: "example" ──────────────────────────────────────────────────────
#> Created: 2027-01-01 22:29:06
#> Snapshots: 2
#> 
#>   #  Label   Rows  Cols  NAs  Type                               
#>   ─  ──────  ────  ────  ───  ───────────────────────────────────
#>   1  raw        4     2    0  tap                                
#>   2  joined     4     3    2  left_join (one-to-one, 50% matched)
#> 
#> Changes:
#>   From  To      Rows  Cols  NAs
#>   ────  ──────  ────  ────  ───
#>   raw   joined     =    +1   +2
```
