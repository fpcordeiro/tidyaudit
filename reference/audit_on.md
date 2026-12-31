# Audit a Script From the Inside

**Experimental prototype.**

Put `tidyaudit::audit_on()` at the top of a script and, optionally,
`tidyaudit::audit_off()` at the bottom. Everything in between is
recorded exactly as
[`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)
would record it, however the script is run: with
[`source()`](https://rdrr.io/r/base/source.html) (including an editor's
Source button), with `Rscript`, or line by line at the console.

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

  Optional name for the audit. Defaults to the script name(s).

- report:

  Path of the HTML report to write. With `NULL` (the default) the report
  goes to a temporary file in interactive sessions and is not written
  otherwise. A relative path is taken from the working directory at the
  time of the call, whatever the scripts do to it afterwards. The report
  is never written over one of the scripts that ran or over a file the
  pipeline read or wrote, under whatever name the path leads there. A
  file that is already at that path is replaced only if it is empty or
  is the report of an earlier audit.

- open:

  Logical. Open the report in a browser when it is written.

- quiet:

  Logical. If `TRUE`, do not print the summary when finished.

- values:

  Logical. If `TRUE` (the default) the audit records values from the
  data: the smallest and largest value, the quartiles and the total of
  each column, the most frequent categories of text columns, examples of
  unmatched join keys, and what warnings and errors say. Set to `FALSE`
  for an audit that records no value from the data: no cell, no minimum,
  maximum, mean, total or quartile, no category, no example and no
  message text. What remains are names, types, and counts and shares of
  rows. Findings that would quote a value are then stated without it,
  and the checks that compare totals or means are skipped. Column names
  are always recorded, including names that a step such as
  `pivot_wider()` makes out of values, and so are the paths of the files
  read and written. Data handed to a reader in the call itself, as in
  `read_csv(I(text))`, is never recorded as a path, with or without
  `values`. Findings taken over from a `baseline` are worded as that
  audit recorded them, so a baseline made with values can bring values
  into the comparison.

- keys:

  Optional named list giving the columns that should identify the rows
  of a table, by the name the table has in the script, e.g.
  `list(orders = "order_id", lines = c("order_id", "line"))`. Each time
  a table of that name is assigned, the key is checked for repeated and
  missing values.

- baseline:

  Optional audit of an earlier run of the same pipeline: the object
  returned then, or the path of one saved with
  [`saveRDS()`](https://rdrr.io/r/base/readRDS.html). Tables are
  compared by name with that run, and changes in columns, types, row
  counts, categories and missing values are flagged. Findings are
  compared step by step: one is marked as new if the earlier run made
  the same check at the same step and found nothing, or had no such
  step, and as not checked before if the earlier run could not make the
  check. A finding of the earlier run that this one lacks is listed in
  the same way: as one that no longer appears, or as one that could not
  be looked for. If one of the two runs stopped with an error, or went
  on without the rest of a sourced script that did, a step it never got
  to counts as one it could not check, and a table is compared in the
  last state that both runs have. If both have an error, it is the same
  finding only if it stopped the same statement in both. How far a run
  got is known by the statements the two have in common; where an edit
  leaves that open, as it can within the statement that stopped, the
  step counts as not checked. Steps given up inside other code that
  handles an error, such as a block in
  [`tryCatch()`](https://rdrr.io/r/base/conditions.html), are not on
  record as given up, and count as steps the run did not have. So does a
  line typed at the console that stopped with an error. A step is known
  by the table it makes and by its call, in a loop over files also by
  the file, and in any other loop by its order. If the script was edited
  in between, it is known by what is still the same of these: a file
  read with another function is the same step, and a table that was only
  given another name is the same table, if the audit knows the file it
  was read from or the call that made it. Two files are the same if they
  are in the same place, or in the same place as seen from the directory
  the run began in. What one of the runs does not know, because it was
  not in memory (see the details of
  [`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)),
  is not taken for a difference: a finding that depends on it is marked
  as not checked before, or listed as one that could not be looked for.
  The same goes for a problem that was found only further up, if a step
  in between may have made it anew, and for rows that a step left out
  before the earlier run had looked at them. A finding in the other rows
  is still marked as new if both runs left out rows by the same rule.
  The audit knows that when the step has the same call, with nothing in
  it but columns that were read and made in the same way, values that
  the script gives once, and common functions that take one row at a
  time, such as `amount > 100` or `!is.na(id)`.

- messages:

  Logical. If `TRUE`, the audit reports as the code runs: after each
  statement it prints one line for every join and every filter, and one
  for anything else that raised a finding of high or medium severity.
  Steps with nothing to report stay silent. The lines come from the same
  rules as the report. For `audit_on()`, the default `NULL` means `TRUE`
  when statements are typed at the console of an interactive session and
  `FALSE` when a script is run.

- ...:

  Advanced options overriding the profiling defaults, e.g.
  `sample_above = 1e6` or `max_stmt_nodes = 500`.

## Value

`audit_on()` returns `NULL` invisibly. `audit_off()` returns the
`pipeline_audit` object invisibly;
[`audit_last()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_last.md)
retrieves it later.

## Details

Without an explicit `audit_off()`, the audit finishes when the sourced
file ends or when the `Rscript` session exits. At the console, call
`audit_off()` to finish. A script that stops with an error leaves an
audit as well, marked as failed. So does one that ends the session
itself, with [`quit()`](https://rdrr.io/r/base/quit.html) or through its
own `options(error = )`: that audit is marked as failed when an error
went unhandled or the exit status is not 0. (A status that a reader had
deferred is not read to find out: `coverage` then says that the outcome
is not known.) The same holds when the script calls `audit_off()` on its
way out, from its error option or from `.Last()`.

To see errors that nothing handles, `audit_on()` written as a statement
of its own in a script run with `Rscript` registers a handler for the
session (see
[`globalCallingHandlers()`](https://rdrr.io/r/base/conditions.html)).
`audit_off()` written as a statement of its own removes it again. Ended
any other way, the audit leaves the handler in place, where it does
nothing, until the session closes. Any other handlers are left as they
were.

Under `Rscript` there is no browser to open, so pass `report` to say
where the HTML file should go.

Typed at the console, `audit_on()` also reports as you work: each join
and each filter you run prints one line saying what it did to the rows,
and anything else that raises a finding says so. Use `messages = FALSE`
to keep the console quiet, and `open = FALSE` if no report should open
when the audit ends.

## See also

Other pipeline audit:
[`audit_last()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_last.md),
[`print.pipeline_audit()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)

## Examples

``` r
if (FALSE) { # \dontrun{
tidyaudit::audit_on(report = "orders-audit.html")

orders <- readr::read_csv("orders.csv")
clean  <- dplyr::filter(orders, amount > 0)

tidyaudit::audit_off()
} # }
```
