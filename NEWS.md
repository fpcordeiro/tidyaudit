# tidyaudit 0.3.0

### Pipeline audit

tidyaudit can now audit a whole pipeline, without changes to your scripts.

* `audit_pipeline()` runs your scripts as usual and records what happens to
  every data frame. It reports problems such as joins that add rows, rows
  dropped because of missing values, and values lost when a column changes type.
  The full report is an HTML file with a diagram of the pipeline.
* `audit_on()` starts the same audit from inside a script or at the console, and
  `audit_off()` ends it. `audit_last()` returns the last audit.
* `baseline` compares a run with an earlier one. `keys` says which columns
  should identify the rows of a table. `values = FALSE` keeps the values of your
  data out of the report.
* `vignette("checks")` lists every check, and what the audit cannot see.
* jsonlite, which writes the report, is now installed along with tidyaudit.

### Deprecated

* The audit trail: `audit_trail()`, the `*_tap()` functions, `audit_diff()`,
  `audit_report()`, `trail_to_list()`, `trail_to_df()`, `write_trail()` and
  `read_trail()`. They still work and warn once per session. Please use
  `audit_pipeline()` instead. `audit_export()` stays, and also writes the report
  of a pipeline audit.

### Changes to other functions

* `compare_tables()` can save its report as a text file (`file`, `append`),
  print more or fewer rows (`show_n`), and stop before a comparison gets too
  large (`max_pairs`).
* `compare_tables()` now also warns when keys are missing, or repeated in only
  one of the tables. With `on_non_unique = "stop"` it stops instead. It always
  stops when a key column has different types in the two tables, such as text and
  numbers.
* `audit_transform()` stops when the result has another type than the input, as
  with `as.numeric()` on text.
* `validate_join()` has an argument `na_matches`, as the joins of dplyr do.
* `filter_keep()` and `filter_drop()` have `.by` and `.preserve`, as
  `dplyr::filter()` does.
* Two-way `tab()` now warns about more than 50 columns even with a `.cutoff`,
  which limits only the rows.
* Checks of keys and joins are many times faster on tables with many different
  keys.

### Bug fixes

* Two-way `tab()` could leave out rows in which one of the two variables was
  missing.
* `compare_tables()` compared the wrong columns when a table had names that end
  in `.x` or `.y`. It reported differences between equal times in different time
  zones, and missed very large differences between integers.
* Checks of keys and joins gave wrong results for grouped tables, and for keys
  named `n`.
* `.stat` in `filter_keep()` and `filter_drop()` is now computed on the rows as
  they were before the filter.
* `validate_var_relationship()` accepts ordered factors.
* `summarize_column()` and `get_summary_table()` handle list columns, matrix
  columns and empty tables.
* Several fixes to the audit trail and the files it writes.

# tidyaudit 0.2.1

### Bug fixes

* `audit_transform()` for factor inputs no longer errors under R-devel
  (r89994+). The internal frequency-table builder previously routed counts
  through `as.data.frame.table()`, which now rejects `NA` in row names and
  failed for any factor (since the `useNA = "always"` bucket carries an
  `NA` name). The table is now constructed directly. No user-visible
  output change.

# tidyaudit 0.2.0

### New features

* `audit_export()` — self-contained HTML trail visualization (interactive
  pipeline flow diagram, light/dark theme, clickable nodes/edges). No server,
  no Shiny required.
* Serialization functions: `trail_to_list()`, `trail_to_df()`, `write_trail()`,
  `read_trail()` for machine-readable trail export (RDS and JSON formats).
* `tab()` / `tab_tap()` — frequency tables and crosstabulations within
  pipelines. One-way and two-way tables with `.sort`, `.cutoff`, `.wt`, `.na`,
  `.display` options.
* Snapshot controls: `.numeric_summary`, `.cols_include` / `.cols_exclude`
  parameters on all taps to limit snapshot scope on wide datasets.
* `print.audit_trail()` improvements: tabular "Changes" block with
  `From`/`To`/`Rows`/`Cols`/`NAs` columns and `+N`/`-N`/`=` deltas; inline
  custom diagnostic annotations (`.fns` results) below each snapshot row with
  `show_custom` parameter.

### Breaking changes

* `audit_tap()`: parameter `label` renamed to `.label` for API consistency with
  other taps (no deprecation — early-stage project).
* Join taps: `.stat` now accepts bare column names (NSE via
  `enquo()`/`as_label()`), matching filter tap behavior. Quoted strings still
  work.
* Internal snapshot field `col_info` renamed to `schema` (internal only, no
  user-facing API change).

### Improvements

* `audit_transform()` is now generic across all vector types (numeric,
  Date/POSIXct, factor, logical, character) with type-appropriate diagnostics.
* `audit_report()`: removed unimplemented `format = "rmd"` option (deferred to
  a future version).

# tidyaudit 0.1.0

* Initial CRAN submission.
