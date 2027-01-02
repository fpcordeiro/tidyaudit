# Audit a Data Pipeline

Runs R scripts as they are and records what happens to every data frame:
each dplyr and tidyr verb, each join, each file read or written. The
result is an HTML report with a diagram of the pipeline and a list of
findings, such as joins that add or lose rows, keys that do not match,
rows dropped because of `NA`, and values lost when a column changes
type.

The scripts need no changes. To audit part of a script, or a chunk of a
report, wrap it: `audit_pipeline({ ... })`.

## Usage

``` r
audit_pipeline(
  scripts,
  name = NULL,
  report = NULL,
  open = interactive(),
  env = NULL,
  chdir = FALSE,
  echo = FALSE,
  quiet = FALSE,
  values = TRUE,
  keys = NULL,
  baseline = NULL,
  messages = FALSE,
  ...
)

# S3 method for class 'pipeline_audit'
print(x, n = 12L, ...)
```

## Arguments

- scripts:

  Paths of the `.R` scripts, in the order to run them. Or a block of
  code, `audit_pipeline({ ... })`, which runs in the calling
  environment.

- name:

  Name of the audit. Defaults to the name of the script.

- report:

  Path of the HTML report. By default, a temporary file in an
  interactive session, and no report otherwise. A file that already
  exists is replaced only if it is empty or an earlier report.

- open:

  If `TRUE`, open the report in a browser.

- env:

  Environment to run the scripts in. Defaults to a new child of the
  global environment. Use
  [`globalenv()`](https://rdrr.io/r/base/environment.html) for scripts
  that count on their objects being there, for example to call
  [`parallel::clusterExport()`](https://rdrr.io/r/parallel/clusterApply.html).

- chdir:

  If `TRUE`, run each script from its own folder, like
  `source(chdir = TRUE)`.

- echo:

  If `TRUE`, print each statement and its value.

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
  severity.

- ...:

  Limits that rarely need changing: `sample_above` (above this many
  rows, quartiles, distinct values and the checks of text use a sample;
  200,000 by default), `max_stmt_nodes` (steps recorded for one
  statement; 150 by default) and `max_levels` (categories are compared
  in columns with up to this many different values; 30 by default).

- x:

  A `pipeline_audit` object.

- n:

  Maximum number of findings to list.

## Value

A `pipeline_audit` object, invisibly. Print it for a summary, or pass it
to
[`audit_export()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_export.md)
to write the report again. `flags` holds the findings. `coverage` and
`unchecked` say what could not be examined, so an audit without findings
does not prove that nothing is wrong.

If a script stops with an error, the error is raised as usual and
[`audit_last()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_last.md)
returns the audit up to that point, with `failed` set to `TRUE` and
`error` saying where it stopped.

## Details

During the audit, stand-ins for the tracked functions sit at the top of
the search path and record each call. The functions themselves do not
change, and neither do the results. Your code runs once. Only
expressions without side effects are evaluated again, mostly
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html)
conditions, to count the rows dropped because of `NA`.

Changes made in other ways (`df$x <- ...`, other packages) are noticed
at the end of each statement and shown as untracked steps.

Several scripts run one after another in the same environment.

## Columns that are not in memory

[`vroom::vroom()`](https://vroom.tidyverse.org/reference/vroom.html),
`readr::read_csv(lazy = TRUE)` and arrow can return columns that are
only read when they are used. The audit leaves them alone: it records
their type and lists the checks it could not make. To have them
examined, read the data into memory: `altrep = FALSE` in vroom,
`lazy = FALSE` in readr (the default),
`options(arrow.use_altrep = FALSE)` for arrow. The file names that `id`
adds in readr and vroom are not examined even then.

## Comparing with an earlier run

Save an audit with [`saveRDS()`](https://rdrr.io/r/base/readRDS.html)
and pass it as `baseline` the next time. Tables are compared by name:
columns, types, row counts, missing values (changes of 5 percentage
points or more), the means of numeric columns (changes of 25% or more)
and the categories of text and factor columns (up to 30 different
values). Findings are compared step by step and marked as new, as not
checked before, or as no longer there. If an error kept one of the two
runs from getting through all of its code, something listed as new, gone
or changed may only be something it did not get to.

## See also

[`vignette("checks", package = "tidyaudit")`](https://fpcordeiro.github.io/tidyaudit/articles/checks.md)
lists every check.

Other pipeline audit:
[`audit_last()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_last.md),
[`audit_on()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_on.md)

## Examples

``` r
script <- tempfile(fileext = ".R")
writeLines(c(
  "orders <- data.frame(id = 1:5, customer = c('a', 'b', 'b', 'c', NA),",
  "                     amount = c(10, 20, NA, 40, 50))",
  "customers <- data.frame(customer = c('a', 'b', 'b'), region = 1:3)",
  "large <- dplyr::filter(orders, amount > 15)",
  "joined <- dplyr::left_join(large, customers, by = 'customer')"
), script)
audit <- audit_pipeline(script, open = FALSE)
#> 
#> ── Pipeline audit: "file1b8e352120ff.R" ────────────────────────────────────────
#> 4 statements · 4 tables · 4 steps
#> Ran in 44 ms (audit overhead 35 ms)
#> 
#> Findings: 1 high · 2 medium · 0 info
#> ✖ file1b8e352120ff.R:5 left_join added 1 row through repeated matches on
#> `customer` (3 in, 4 out)
#> ! file1b8e352120ff.R:4 filter dropped 1 row because the condition was NA
#> (amount > 15)
#> ! file1b8e352120ff.R:5 left_join: 2 of 3 rows (66.7%) found no match

# A block of code, with the column that should identify each row
audit_pipeline({
  items <- data.frame(sku = c("a", "b", "b"), qty = 1:3)
  stock <- dplyr::count(items, sku, wt = qty)
}, keys = list(items = "sku"), open = FALSE)
#> 
#> ── Pipeline audit: "code block" ────────────────────────────────────────────────
#> 2 statements · 2 tables · 2 steps
#> Ran in 16 ms (audit overhead 10 ms)
#> 
#> Findings: 1 high · 0 medium · 0 info
#> ✖ `sku` does not identify the rows of `items`
```
