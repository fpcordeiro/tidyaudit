# Audit a Script From the Inside

Put `tidyaudit::audit_on()` at the top of a script, and what follows is
audited as
[`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)
would do it, however the script is run: with
[`source()`](https://rdrr.io/r/base/source.html), with the Source button
of an editor, with `Rscript`, or line by line at the console.
`tidyaudit::audit_off()` ends the audit.

## Usage

``` r
audit_on(
  name = NULL,
  report = NULL,
  open = interactive(),
  quiet = FALSE,
  values = TRUE,
  keys = NULL,
  baseline = NULL,
  messages = NULL,
  ...
)

audit_off()
```

## Arguments

- name:

  Name of the audit. Defaults to the name of the script.

- report:

  Path of the HTML report. By default, a temporary file in an
  interactive session, and no report otherwise. A file that already
  exists is replaced only if it is empty or an earlier report.

- open:

  If `TRUE`, open the report in a browser.

- quiet:

  If `TRUE`, do not print the summary at the end.

- values:

  If `FALSE`, record no value from the data: no cells, minimums,
  maximums, means, totals, quartiles, categories, examples or texts of
  messages. Names, types, counts and shares remain, and checks that need
  more are skipped. Column names are always recorded, including those
  that `pivot_wider()` makes out of values, and so are file paths. A
  `baseline` made with values can bring values in.

- keys:

  Named list of the columns that should identify the rows of a table,
  such as `list(orders = "order_id", lines = c("order_id", "line"))`.
  The key is checked for repeated and missing values each time a table
  of that name is assigned.

- baseline:

  An earlier audit of the same pipeline, or the path of a saved one, to
  compare this run with.

- messages:

  If `TRUE`, report while the code runs: one line for each join and each
  filter, and one for any other step with a finding of high or medium
  severity. By default, `TRUE` at the console and `FALSE` in a script.

- ...:

  Limits that rarely need changing: `sample_above` (above this many
  rows, quartiles, distinct values and the checks of text use a sample;
  200,000 by default), `max_stmt_nodes` (steps recorded for one
  statement; 150 by default) and `max_levels` (categories are compared
  in columns with up to this many different values; 30 by default).

## Value

`audit_on()` returns `NULL`, invisibly. `audit_off()` returns the
`pipeline_audit` object, invisibly.
[`audit_last()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_last.md)
retrieves it later.

## Details

In a script, `audit_off()` is optional: the audit also ends with the
sourced file or the `Rscript` session. At the console, call it to
finish. With `Rscript`, a report is only written if `report` says where.

A script that stops with an error, or quits with a status other than 0,
leaves an audit marked as failed. To see such errors under `Rscript`,
`audit_on()` registers a handler for the session (see
[`globalCallingHandlers()`](https://rdrr.io/r/base/conditions.html)).
`audit_off()` removes it, unless it is called from inside another
function, as in `try(audit_off())`. The handler then stays, and does
nothing.

## See also

Other pipeline audit:
[`audit_last()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_last.md),
[`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)

## Examples

``` r
script <- tempfile(fileext = ".R")
writeLines(c(
  "tidyaudit::audit_on(open = FALSE)",
  "orders <- data.frame(id = 1:4, amount = c(10, NA, 30, 40))",
  "large <- dplyr::filter(orders, amount > 15)",
  "tidyaudit::audit_off()"
), script)
source(script)
#> 
#> ── Pipeline audit: "file188d7da19f0f.R" ────────────────────────────────────────
#> 3 statements · 2 tables · 2 steps
#> Ran in 40 ms (audit overhead 33 ms)
#> 
#> Findings: 0 high · 1 medium · 1 info
#> ! file188d7da19f0f.R:3 filter dropped 1 row because the condition was NA
#> (amount > 15)
#> ℹ file188d7da19f0f.R:3 filter dropped 50.0% of rows (amount > 15): 4 to 2
```
