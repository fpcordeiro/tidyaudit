# Write an Audit Trail to a File

Deprecated since tidyaudit 0.3.0. Please use
[`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)
instead.

Saves a trail for
[`read_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/read_trail.md).
RDS keeps everything. JSON can be read by other tools, but results of
`.fns` may lose their R classes.

## Usage

``` r
write_trail(.trail, file, format = c("rds", "json"))
```

## Arguments

- .trail:

  An audit trail made by
  [`audit_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_trail.md).

- file:

  Path of the file to write.

- format:

  `"rds"` or `"json"`. JSON needs the jsonlite package.

## Value

`.trail`, invisibly.

## See also

Other audit export:
[`read_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/read_trail.md),
[`trail_to_df()`](https://fpcordeiro.github.io/tidyaudit/reference/trail_to_df.md),
[`trail_to_list()`](https://fpcordeiro.github.io/tidyaudit/reference/trail_to_list.md)

## Examples

``` r
trail <- audit_trail("example")
mtcars |> audit_tap(trail, "raw")
file <- tempfile(fileext = ".rds")
write_trail(trail, file)
read_trail(file)
#> 
#> ── Audit Trail: "example" ──────────────────────────────────────────────────────
#> Created: 2027-01-01 22:29:07
#> Snapshots: 1
#> 
#>   #  Label  Rows  Cols  NAs  Type
#>   ─  ─────  ────  ────  ───  ────
#>   1  raw      32    11    0  tap 
```
