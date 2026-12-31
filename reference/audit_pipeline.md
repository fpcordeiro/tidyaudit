# Audit a Data Pipeline Without Changing It

**Experimental prototype.**

Runs one or more R scripts exactly as written and records what happens
to every data frame along the way: each dplyr/tidyr verb, each join,
each file read or written. The result is a pipeline graph with summary
statistics at every step and automatic findings: joins that repeat or
lose rows, keys that only differ by case or whitespace, rows silently
dropped by `NA` conditions, values lost in type conversion, duplicated
rows, placeholder values, changes since an earlier run, and more.

No taps, wrappers or other edits to the scripts are needed. To audit
part of a script, or a chunk of a report, wrap it instead:
`audit_pipeline({ ... })`.

## Usage

``` r
# S3 method for class 'pipeline_audit'
print(x, n = 12L, ...)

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
```

## Arguments

- x:

  A `pipeline_audit` object.

- n:

  Maximum number of flags to list.

- ...:

  Advanced options overriding the profiling defaults, e.g.
  `sample_above = 1e6` or `max_stmt_nodes = 500`.

- scripts:

  Character vector of paths to `.R` scripts, run in order. Alternatively
  a braced block of code, `audit_pipeline({ ... })`, which is audited in
  place: its assignments land in the calling environment.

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

- env:

  Environment in which to evaluate the scripts. Defaults to a new child
  of the global environment.

- chdir:

  Logical. If `TRUE`, each script runs with its own directory as the
  working directory, like `source(chdir = TRUE)`.

- echo:

  Logical. If `TRUE`, print each statement and its visible value.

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
  not in memory (see the details of `audit_pipeline()`), is not taken
  for a difference: a finding that depends on it is marked as not
  checked before, or listed as one that could not be looked for. The
  same goes for a problem that was found only further up, if a step in
  between may have made it anew, and for rows that a step left out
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
  rules as the report. For
  [`audit_on()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_on.md),
  the default `NULL` means `TRUE` when statements are typed at the
  console of an interactive session and `FALSE` when a script is run.

## Value

A `pipeline_audit` object, invisibly. Print it for a summary, or pass it
to
[`audit_export()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_export.md)
to write the HTML report again. Its `flags` say what deserves a look;
its `coverage` says what could not be checked, so an audit without flags
is not proof that nothing is wrong. A value that was not taken because
the data was not in memory is held as a marker of class `pl_unexamined`
that says why, and that is an error to reckon with: it is never `0`,
`NA` or `NULL`. When the run stops with an error, the error surfaces as
usual and the audit of everything up to that point is kept:
[`audit_last()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_last.md)
returns it, with `failed` set to `TRUE` and `error` saying where it
stopped.

## Details

While the scripts run, tidyaudit places instrumented stand-ins for the
tracked functions at the top of the search path. Calls written in your
scripts
([`filter()`](https://dplyr.tidyverse.org/reference/filter.html),
[`dplyr::left_join()`](https://dplyr.tidyverse.org/reference/mutate-joins.html),
`read_csv()`, ...) pass through them; the functions themselves, and any
package that calls them internally, are untouched. Results are identical
to an unaudited run.

Nothing in the scripts is evaluated a second time, with one exception
that cannot run code of yours. To count the rows a
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html) dropped
because its condition was `NA`, the condition is evaluated once more
when everything it calls is a function of base R, dplyr, stringr or
lubridate without side effects, and everything it reads is an ordinary
column or variable. A condition that calls anything else, or that
injects anything but a variable that already holds a value (`!!f()`), is
left alone, and the audit's `coverage` lists it as not checked. The
tables your code produces are inspected much as printing them would
inspect them.

One kind of data is not inspected: values that are not in memory.
`readr::read_csv(lazy = TRUE)` and
[`vroom::vroom()`](https://vroom.tidyverse.org/reference/vroom.html)
return columns that are parsed when your code first reads them, and warn
then, once, about values that do not parse. arrow converts its columns
in the same way. The audit reads a column only once it is in memory, so
that it neither does work your script may never do nor raises a reader's
warning in the script's place. Of a column that is not in memory it
records the type and nothing else. Whatever needs such a column (the
missing cells and the repeated rows of its table, a declared key, a
join's match rates, the cells a step changed, the comparison with an
earlier run) is reported as not examined, never as a number, as none or
as fine. A step is recorded as it was when it ran: a column that comes
into memory later is examined in the steps that follow, and the earlier
ones are left as they were. The same goes for anything else a step is
given: the keys of a join or an option handed over as a vector that is
not in memory, or a variable a condition names, are not read, and what
the step did is reported as not checked as far as it depends on them.
The path of a file is known all the same if its reader makes text of it
that is in memory, as those of readr and vroom do. A table whose names
or other attributes are not in memory is not followed at all. The
audit's `coverage` lists what was not examined, and `unchecked` holds
one record for each check that was not made. To have everything
examined, read into memory: `lazy = FALSE` (readr's default),
`altrep = FALSE` (vroom), `options(arrow.use_altrep = FALSE)` (arrow).
The column of file names that readr and vroom add for `id` is not in
memory even then, in the table they return; it is in most tables made
from that one.

Data frames are followed by object identity, so pipes, nested calls,
helper functions and loops are all traced. Changes made outside the
tracked functions (`df$x <- ...`, base R, other packages) are picked up
at the end of each top-level statement and shown as untracked steps.

Scripts are evaluated in order in one shared environment, like running
them one after another in a fresh session. A file written by one script
and read by a later one links the two in the graph.

## See also

Other pipeline audit:
[`audit_last()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_last.md),
[`audit_on()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_on.md)

## Examples

``` r
script <- tempfile(fileext = ".R")
writeLines(c(
  "orders <- data.frame(id = 1:6, cust = c('a', 'b', 'b', 'c', NA, 'A '),",
  "                     amount = c(10, 20, NA, 40, 50, 60))",
  "custs  <- data.frame(cust = c('a', 'b', 'b'), region = c('N', 'S', 'S'))",
  "big    <- dplyr::filter(orders, amount > 15)",
  "joined <- dplyr::left_join(big, custs, by = 'cust')"
), script)
audit <- audit_pipeline(script, open = FALSE)
#> 
#> ── Pipeline audit: "file18aa2191d98b.R" ────────────────────────────────────────
#> 4 statements · 4 tables · 4 steps
#> Ran in 70 ms (audit overhead 60 ms)
#> 
#> Flags: 2 high · 4 medium · 1 info
#> ✖ file18aa2191d98b.R:5 left_join: 1 unmatched key (1 row) would match after
#> trimming spaces and ignoring case
#> ✖ file18aa2191d98b.R:5 left_join added 1 row through repeated matches on `cust`
#> (4 in, 5 out)
#> ! file18aa2191d98b.R:1 `cust` has 1 value written more than one way
#> ! file18aa2191d98b.R:3 `custs` has 1 row that repeats another row exactly
#> (33.3%)
#> ! file18aa2191d98b.R:4 filter dropped 1 row because the condition was NA
#> (amount > 15)
#> ! file18aa2191d98b.R:5 left_join: 3 of 4 rows (75.0%) found no match
#> ℹ file18aa2191d98b.R:4 `cust` has 1 value with leading or trailing spaces
audit
#> 
#> ── Pipeline audit: "file18aa2191d98b.R" ────────────────────────────────────────
#> 4 statements · 4 tables · 4 steps
#> Ran in 70 ms (audit overhead 60 ms)
#> 
#> Flags: 2 high · 4 medium · 1 info
#> ✖ file18aa2191d98b.R:5 left_join: 1 unmatched key (1 row) would match after
#> trimming spaces and ignoring case
#> ✖ file18aa2191d98b.R:5 left_join added 1 row through repeated matches on `cust`
#> (4 in, 5 out)
#> ! file18aa2191d98b.R:1 `cust` has 1 value written more than one way
#> ! file18aa2191d98b.R:3 `custs` has 1 row that repeats another row exactly
#> (33.3%)
#> ! file18aa2191d98b.R:4 filter dropped 1 row because the condition was NA
#> (amount > 15)
#> ! file18aa2191d98b.R:5 left_join: 3 of 4 rows (75.0%) found no match
#> ℹ file18aa2191d98b.R:4 `cust` has 1 value with leading or trailing spaces

# The same for a block of code, with a declared key:
audit_pipeline({
  items <- data.frame(sku = c("a", "b", "b"), qty = 1:3)
  stock <- dplyr::count(items, sku, wt = qty)
}, keys = list(items = "sku"), open = FALSE)
#> 
#> ── Pipeline audit: "code block" ────────────────────────────────────────────────
#> 2 statements · 2 tables · 2 steps
#> Ran in 14 ms (audit overhead 9 ms)
#> 
#> Flags: 1 high · 0 medium · 0 info
#> ✖ `sku` does not identify the rows of `items`
```
