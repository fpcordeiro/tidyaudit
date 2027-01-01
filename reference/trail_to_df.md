# Convert an Audit Trail to a Data Frame

Deprecated since tidyaudit 0.3.0. Please use
[`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)
instead.

Turns a trail into a data frame with one row for each snapshot. Details
such as the schema are list columns.

## Usage

``` r
trail_to_df(.trail)
```

## Arguments

- .trail:

  An audit trail made by
  [`audit_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_trail.md).

## Value

A data frame. Its attributes `trail_name` and `created_at` hold the name
of the trail and the time it was made.

## See also

Other audit export:
[`read_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/read_trail.md),
[`trail_to_list()`](https://fpcordeiro.github.io/tidyaudit/reference/trail_to_list.md),
[`write_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/write_trail.md)

## Examples

``` r
trail <- audit_trail("example")
mtcars |> audit_tap(trail, "raw")
trail_to_df(trail)[c("label", "type", "nrow", "ncol", "total_nas")]
#>   label type nrow ncol total_nas
#> 1   raw  tap   32   11         0
```
