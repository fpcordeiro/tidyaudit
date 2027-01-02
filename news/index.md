# Changelog

## tidyaudit 0.3.0

#### Pipeline audit

tidyaudit can now audit a whole pipeline, without changes to your
scripts.

- [`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)
  runs your scripts as usual and records what happens to every data
  frame. It reports problems such as joins that add rows, rows dropped
  because of missing values, and values lost when a column changes type.
  The full report is an HTML file with a diagram of the pipeline.
- [`audit_on()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_on.md)
  starts the same audit from inside a script or at the console, and
  [`audit_off()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_on.md)
  ends it.
  [`audit_last()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_last.md)
  returns the last audit.
- `baseline` compares a run with an earlier one. `keys` says which
  columns should identify the rows of a table. `values = FALSE` keeps
  the values of your data out of the report.
- [`vignette("checks")`](https://fpcordeiro.github.io/tidyaudit/articles/checks.md)
  lists every check, and what the audit cannot see.
- jsonlite, which writes the report, is now installed along with
  tidyaudit.

#### Deprecated

- The audit trail:
  [`audit_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_trail.md),
  the `*_tap()` functions,
  [`audit_diff()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_diff.md),
  [`audit_report()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_report.md),
  [`trail_to_list()`](https://fpcordeiro.github.io/tidyaudit/reference/trail_to_list.md),
  [`trail_to_df()`](https://fpcordeiro.github.io/tidyaudit/reference/trail_to_df.md),
  [`write_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/write_trail.md)
  and
  [`read_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/read_trail.md).
  They still work and warn once per session. Please use
  [`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)
  instead.
  [`audit_export()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_export.md)
  stays, and also writes the report of a pipeline audit.

#### Changes to other functions

- [`compare_tables()`](https://fpcordeiro.github.io/tidyaudit/reference/compare_tables.md)
  can save its report as a text file (`file`, `append`), print more or
  fewer rows (`show_n`), and stop before a comparison gets too large
  (`max_pairs`).
- [`compare_tables()`](https://fpcordeiro.github.io/tidyaudit/reference/compare_tables.md)
  now also warns when keys are missing, or repeated in only one of the
  tables. With `on_non_unique = "stop"` it stops instead. It always
  stops when a key column has different types in the two tables, such as
  text and numbers.
- [`audit_transform()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_transform.md)
  stops when the result has another type than the input, as with
  [`as.numeric()`](https://rdrr.io/r/base/numeric.html) on text.
- [`validate_join()`](https://fpcordeiro.github.io/tidyaudit/reference/validate_join.md)
  has an argument `na_matches`, as the joins of dplyr do.
- [`filter_keep()`](https://fpcordeiro.github.io/tidyaudit/reference/filter_keep.md)
  and
  [`filter_drop()`](https://fpcordeiro.github.io/tidyaudit/reference/filter_drop.md)
  have `.by` and `.preserve`, as
  [`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html)
  does.
- Two-way
  [`tab()`](https://fpcordeiro.github.io/tidyaudit/reference/tab.md) now
  warns about more than 50 columns even with a `.cutoff`, which limits
  only the rows.
- Checks of keys and joins are many times faster on tables with many
  different keys.

#### Bug fixes

- Two-way
  [`tab()`](https://fpcordeiro.github.io/tidyaudit/reference/tab.md)
  could leave out rows in which one of the two variables was missing.
- [`compare_tables()`](https://fpcordeiro.github.io/tidyaudit/reference/compare_tables.md)
  compared the wrong columns when a table had names that end in `.x` or
  `.y`. It reported differences between equal times in different time
  zones, and missed very large differences between integers.
- Checks of keys and joins gave wrong results for grouped tables, and
  for keys named `n`.
- `.stat` in
  [`filter_keep()`](https://fpcordeiro.github.io/tidyaudit/reference/filter_keep.md)
  and
  [`filter_drop()`](https://fpcordeiro.github.io/tidyaudit/reference/filter_drop.md)
  is now computed on the rows as they were before the filter.
- [`validate_var_relationship()`](https://fpcordeiro.github.io/tidyaudit/reference/validate_var_relationship.md)
  accepts ordered factors.
- [`summarize_column()`](https://fpcordeiro.github.io/tidyaudit/reference/summarize_column.md)
  and
  [`get_summary_table()`](https://fpcordeiro.github.io/tidyaudit/reference/get_summary_table.md)
  handle list columns, matrix columns and empty tables.
- Several fixes to the audit trail and the files it writes.

## tidyaudit 0.2.1

CRAN release: 2026-05-08

#### Bug fixes

- [`audit_transform()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_transform.md)
  for factor inputs no longer errors under R-devel (r89994+). The
  internal frequency-table builder previously routed counts through
  [`as.data.frame.table()`](https://rdrr.io/r/base/table.html), which
  now rejects `NA` in row names and failed for any factor (since the
  `useNA = "always"` bucket carries an `NA` name). The table is now
  constructed directly. No user-visible output change.

## tidyaudit 0.2.0

CRAN release: 2026-03-24

#### New features

- [`audit_export()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_export.md)
  — self-contained HTML trail visualization (interactive pipeline flow
  diagram, light/dark theme, clickable nodes/edges). No server, no Shiny
  required.
- Serialization functions:
  [`trail_to_list()`](https://fpcordeiro.github.io/tidyaudit/reference/trail_to_list.md),
  [`trail_to_df()`](https://fpcordeiro.github.io/tidyaudit/reference/trail_to_df.md),
  [`write_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/write_trail.md),
  [`read_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/read_trail.md)
  for machine-readable trail export (RDS and JSON formats).
- [`tab()`](https://fpcordeiro.github.io/tidyaudit/reference/tab.md) /
  [`tab_tap()`](https://fpcordeiro.github.io/tidyaudit/reference/tab_tap.md)
  — frequency tables and crosstabulations within pipelines. One-way and
  two-way tables with `.sort`, `.cutoff`, `.wt`, `.na`, `.display`
  options.
- Snapshot controls: `.numeric_summary`, `.cols_include` /
  `.cols_exclude` parameters on all taps to limit snapshot scope on wide
  datasets.
- [`print.audit_trail()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_trail.md)
  improvements: tabular “Changes” block with
  `From`/`To`/`Rows`/`Cols`/`NAs` columns and `+N`/`-N`/`=` deltas;
  inline custom diagnostic annotations (`.fns` results) below each
  snapshot row with `show_custom` parameter.

#### Breaking changes

- [`audit_tap()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_tap.md):
  parameter `label` renamed to `.label` for API consistency with other
  taps (no deprecation — early-stage project).
- Join taps: `.stat` now accepts bare column names (NSE via
  [`enquo()`](https://rlang.r-lib.org/reference/enquo.html)/[`as_label()`](https://rlang.r-lib.org/reference/as_label.html)),
  matching filter tap behavior. Quoted strings still work.
- Internal snapshot field `col_info` renamed to `schema` (internal only,
  no user-facing API change).

#### Improvements

- [`audit_transform()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_transform.md)
  is now generic across all vector types (numeric, Date/POSIXct, factor,
  logical, character) with type-appropriate diagnostics.
- [`audit_report()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_report.md):
  removed unimplemented `format = "rmd"` option (deferred to a future
  version).

## tidyaudit 0.1.0

CRAN release: 2026-02-27

- Initial CRAN submission.
