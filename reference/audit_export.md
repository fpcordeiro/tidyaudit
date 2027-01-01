# Export an Audit as an HTML File

Writes the report of a pipeline audit: one HTML file that opens in any
browser, also without an internet connection.
[`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)
and
[`audit_on()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_on.md)
write it themselves when they are given a `report`. Needs the jsonlite
package.

Exporting an audit trail is deprecated since tidyaudit 0.3.0. It still
writes the snapshots as a diagram.

## Usage

``` r
audit_export(.trail, file = NULL)
```

## Arguments

- .trail:

  The audit returned by
  [`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md),
  [`audit_off()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_on.md)
  or
  [`audit_last()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_last.md),
  or an audit trail made by
  [`audit_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_trail.md).

- file:

  Path of the HTML file. By default, a temporary file that opens in the
  browser. A file that already exists is replaced only if it is empty or
  an earlier report. The diagram of a trail replaces any file.

## Value

The path of the file, invisibly.

## See also

[`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)

## Examples

``` r
audit <- audit_pipeline({
  cars <- dplyr::filter(mtcars, mpg > 20)
}, quiet = TRUE, open = FALSE)
audit_export(audit, tempfile(fileext = ".html"))
```
