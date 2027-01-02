# Read an Audit Trail from a File

Deprecated since tidyaudit 0.3.0. Please use
[`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)
instead.

Reads a trail that
[`write_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/write_trail.md)
saved, also with an earlier version of tidyaudit.

## Usage

``` r
read_trail(file, format = NULL)
```

## Arguments

- file:

  Path of the file.

- format:

  `"rds"` or `"json"`. By default, the extension of the file decides.

## Value

An `audit_trail` object.

## See also

Other audit export:
[`trail_to_df()`](https://fpcordeiro.github.io/tidyaudit/reference/trail_to_df.md),
[`trail_to_list()`](https://fpcordeiro.github.io/tidyaudit/reference/trail_to_list.md),
[`write_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/write_trail.md)

## Examples

``` r
trail <- audit_trail("example")
mtcars |> audit_tap(trail, "raw")
file <- tempfile(fileext = ".rds")
write_trail(trail, file)
read_trail(file)
#> 
#> ── Audit Trail: "example" ──────────────────────────────────────────────────────
#> Created: 2027-01-02 13:10:39
#> Snapshots: 1
#> 
#>   #  Label  Rows  Cols  NAs  Type
#>   ─  ─────  ────  ────  ───  ────
#>   1  raw      32    11    0  tap 
```
