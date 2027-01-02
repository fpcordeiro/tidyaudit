# Create an Audit Trail

Deprecated since tidyaudit 0.3.0. Please use
[`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)
instead, which audits your scripts as they are.

An audit trail collects snapshots of a table along a pipeline: its size,
columns and missing values.
[`audit_tap()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_tap.md)
and the other taps add them from inside the pipe.

## Usage

``` r
audit_trail(name = NULL)

# S3 method for class 'audit_trail'
print(x, show_custom = TRUE, ...)

# S3 method for class 'audit_snap'
print(x, ...)
```

## Arguments

- name:

  Name of the trail. Defaults to one with the date and time.

- x:

  An audit trail, or one of its snapshots.

- show_custom:

  If `FALSE`, leave out the results of `.fns`.

- ...:

  Not used.

## Value

An `audit_trail` object. The taps change it in place.

## See also

Other audit trail:
[`audit_diff()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_diff.md),
[`audit_report()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_report.md),
[`audit_tap()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_tap.md),
[`tab_tap()`](https://fpcordeiro.github.io/tidyaudit/reference/tab_tap.md)

## Examples

``` r
trail <- audit_trail("example")
mtcars |>
  audit_tap(trail, "raw") |>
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
#>   2  filtered    14    11    0  tap 
#> 
#> Changes:
#>   From  To        Rows  Cols  NAs
#>   ────  ────────  ────  ────  ───
#>   raw   filtered   -18     =    =
```
