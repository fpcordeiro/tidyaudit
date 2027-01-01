# Convert an Audit Trail to a Plain List

Deprecated since tidyaudit 0.3.0. Please use
[`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)
instead.

Turns a trail into a list that can be written as JSON. Times become text
and data frames become lists of rows.

## Usage

``` r
trail_to_list(.trail)
```

## Arguments

- .trail:

  An audit trail made by
  [`audit_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_trail.md).

## Value

A list with `name`, `created_at`, `n_snapshots` and `snapshots`.

## See also

Other audit export:
[`read_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/read_trail.md),
[`trail_to_df()`](https://fpcordeiro.github.io/tidyaudit/reference/trail_to_df.md),
[`write_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/write_trail.md)

## Examples

``` r
trail <- audit_trail("example")
mtcars |> audit_tap(trail, "raw")
str(trail_to_list(trail), max.level = 2)
#> List of 4
#>  $ name       : chr "example"
#>  $ created_at : chr "2027-01-01T22:29:06Z"
#>  $ n_snapshots: int 1
#>  $ snapshots  :List of 1
#>   ..$ raw:List of 15
```
