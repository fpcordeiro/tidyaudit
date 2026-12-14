# Retrieve the Most Recent Pipeline Audit

Returns the result of the last
[`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)
run or
[`audit_on()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_on.md)/[`audit_off()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_on.md)
session, including one that ended because the script failed.

## Usage

``` r
audit_last()
```

## Value

A `pipeline_audit` object, or `NULL` if no audit has finished in this
session.

## See also

Other pipeline audit:
[`audit_on()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_on.md),
[`print.pipeline_audit()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)

## Examples

``` r
audit_last()
#> NULL
```
