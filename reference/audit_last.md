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
[`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)

## Examples

``` r
audit_last()
#> 
#> ── Pipeline audit: "code block" ────────────────────────────────────────────────
#> 1 statement · 1 table · 2 steps
#> Ran in 69 ms (audit overhead 62 ms)
#> 
#> Findings: 0 high · 0 medium · 1 info
#> ℹ filter dropped 56.2% of rows (mpg > 20): 32 to 14
```
