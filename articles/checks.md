# What the pipeline audit checks

The audit makes 73 checks: 63 on its own, 2 if you declare `keys`, and 8
if you compare the run with an earlier one.

Each finding has a level: high, medium or info. A finding is not always
a mistake. A problem in a column is reported once, where it first shows
up.

Some checks look only at new tables: those that are read from a file,
made with a function such as
[`data.frame()`](https://rdrr.io/r/base/data.frame.html), or brought in
by [`collect()`](https://dplyr.tidyverse.org/reference/compute.html).

The names below are the `code` of each finding in `audit$flags`. The
report describes the findings in words.

## Joins

| Check | Raised when | Level |
|:---|:---|:---|
| `join_row_growth` | A join adds rows because key values repeat in the other table | high; info if you declared the `relationship` |
| `join_many_to_many` | A join adds rows because key values repeat in both tables | high; info if you declared `"many-to-many"` |
| `join_recoverable` | Unmatched keys would match after trimming spaces and ignoring case | high |
| `join_no_match` | No key of one table is found in the other | high |
| `join_rows_lost` | Rows of the first table have no match and are dropped | high from 50% of its rows, medium from 5%, otherwise info; always info for [`semi_join()`](https://dplyr.tidyverse.org/reference/filter-joins.html) |
| `join_unmatched` | Rows of the first table have no match and are kept, with `NA` in the new columns | medium from 5% of its rows, otherwise info |
| `join_na_keys` | Both tables have missing keys, and the join matches `NA` with `NA` | medium |
| `join_float_key` | A key has fractional numbers, which can look the same and still not match | medium |
| `join_suffix` | Both tables have a column of the same name that is not a key, so the result has two | medium |
| `join_cartesian` | Every row is paired with every row, by [`cross_join()`](https://dplyr.tidyverse.org/reference/cross_join.html) or by a join without keys | medium |
| `join_implicit_by` | The call has no `by`, so the tables are joined on every column name they share | info |
| `join_key_type` | The key columns of the two tables have different types | info |

## Keys and duplicates

| Check | Raised when | Level |
|:---|:---|:---|
| `key_absent` | A table lacks a column that you declared as its key with `keys` | high |
| `key_invalid` | A key that you declared with `keys` has repeated or missing values | high |
| `near_unique` | A new table has a column named like an identifier, such as `customer_id` or `order_no`, that is almost unique: at least 90% of its values are different, but not all | medium |
| `duplicate_rows` | A new table has rows that are exact copies of other rows | medium |
| `distinct_arbitrary` | `distinct(.keep_all = TRUE)` drops rows that differ from the ones it keeps, and no [`arrange()`](https://dplyr.tidyverse.org/reference/arrange.html) came right before | medium |
| `pivot_list` | `pivot_wider()` makes list columns because some cells would hold more than one value | medium |
| `distinct` | [`distinct()`](https://dplyr.tidyverse.org/reference/distinct.html) removes repeated rows | info |

## Dropped rows

| Check | Raised when | Level |
|:---|:---|:---|
| `empty_result` | A step removes every row | high; info for [`anti_join()`](https://dplyr.tidyverse.org/reference/filter-joins.html) and [`setdiff()`](https://generics.r-lib.org/reference/setops.html) |
| `filter_most` | A filter drops half of the rows or more | info |
| `filter_none` | [`filter()`](https://dplyr.tidyverse.org/reference/filter.html) drops no rows | info |
| `still_grouped` | A table is still grouped when it gets its name, and [`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html) was not the last step | info |

## Missing values

| Check | Raised when | Level |
|:---|:---|:---|
| `filter_na` | [`filter()`](https://dplyr.tidyverse.org/reference/filter.html) drops rows because its condition is `NA` | medium |
| `drop_na` | `drop_na()` removes rows | medium from 5% of the rows, otherwise info |
| `na_introduced` | [`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) or a similar step sets values to `NA` | medium |
| `summary_na` | A summary is `NA` for some groups | medium |
| `all_missing` | A column of a new table has no values at all | medium |
| `na_words` | A text column spells out missing values, as in “N/A”, “unknown” or “-” | medium |
| `missing_rose` | A column has more missing values than before, after a step such as `complete()`, [`bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html) or `df$x <- ...` | info |
| `na_filled` | [`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html), `replace_na()` or `fill()` replaces missing values | info |
| `na_rm` | A summary skips missing values because of `na.rm = TRUE` | info |
| `na_group` | A grouping column has missing values, which become a group of their own | info |
| `bind_partial` | `bind_rows(a, b)` fills a column with `NA` because one of the tables lacks it | info |
| `empty_strings` | A text column has empty or blank values | info |

## Types and parsing

| Check | Raised when | Level |
|:---|:---|:---|
| `coercion_na` | [`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) or a similar step changes the type of a column, and some values become `NA` | high |
| `factor_codes` | [`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) or a similar step turns a factor into numbers, which are then the positions of its levels | high |
| `leading_zeros` | Values that start with zeros in a text file are read as numbers | high |
| `big_int` | Values with 16 digits or more in a text file are read as numbers, which can round them | high |
| `parse_problems` | readr or vroom could not read some cells as the type of their column | high |
| `inexact_number` | A column has whole numbers beyond 2^53, too large for R to store every one exactly | high |
| `text_number` | At least 90% of the values in a text column are numbers, but not all of them | medium |
| `text_date` | A new table has a text column where at least 90% of the values look like dates | info |
| `type_changed` | [`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) or a similar step changes the type of a column | info |
| `types_guessed` | readr or base R reads a file without `col_types` or `colClasses`, and guesses the types | info |
| `unnamed_columns` | A new table has a column without a name, or with one that readr made up, such as `...1` | info |
| `similar_names` | Two columns of a new table have the same name, apart from case and spaces at the ends | info |

## Values and categories

| Check | Raised when | Level |
|:---|:---|:---|
| `category_variants` | A text column has values that differ only by case or extra spaces, such as `"NY"` and `"ny "` | medium |
| `split_groups` | A summary or a count groups by such a column | medium |
| `sentinel` | A number looks like a code for a missing value: a maximum such as 999, far above the rest, or a few values such as -1 or -99 in a column that is otherwise positive | medium |
| `infinite` | A column has infinite values | medium |
| `nan` | A column has `NaN` values | medium |
| `future_date` | A column has dates in the future | medium |
| `ancient_date` | A column has dates before 1900 | medium |
| `padded` | A text column has values that start or end with spaces | info |
| `constant` | A column of a new table has the same value in every row | info |
| `negatives` | A column has a few negative values, at most 5%, and is otherwise positive | info |

## Files and outputs

| Check | Raised when | Level |
|:---|:---|:---|
| `raw_overwritten` | The pipeline writes to a file that it read before | high |
| `written_twice` | A file is written twice, and only the second version is left | medium |

## Reproducibility

| Check | Raised when | Level |
|:---|:---|:---|
| `unseeded_random` | [`sample()`](https://rdrr.io/r/base/sample.html), [`rnorm()`](https://rdrr.io/r/stats/Normal.html), [`runif()`](https://rdrr.io/r/stats/Uniform.html) or another common random function appears in the code before any [`set.seed()`](https://rdrr.io/r/base/Random.html) | medium |
| `setwd` | A script calls [`setwd()`](https://rdrr.io/r/base/getwd.html) | info |
| `absolute_paths` | A file is read or written by its absolute path | info |

## Run

| Check | Raised when | Level |
|:---|:---|:---|
| `error` | A script stops with an error, or ends the session with a status other than 0 | high |
| `error_caught` | A script stops with an error, but the run carries on, as with `try(source("a.R"))` | medium |
| `warning` | A statement gives a warning (with [`audit_on()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_on.md), only if the script is run with [`source()`](https://rdrr.io/r/base/source.html)) | info |

## Changes since the last run

These need the `baseline` argument. Tables are compared by name. The
report also lists the tables that only one of the two runs has, but they
are not findings.

| Check | Raised when | Level |
|:---|:---|:---|
| `schema_changed` | A table lost a column, or a column has another type | high |
| `columns_added` | A table has new columns | medium |
| `columns_reordered` | A table has the same columns in another order | info |
| `row_count_changed` | The number of rows changed by 20% or more | medium |
| `new_categories` | A text or factor column has values it did not have before | medium |
| `categories_gone` | A text or factor column no longer has some of its values | info |
| `missing_rate_changed` | The share of missing values in a column moved by 5 percentage points or more | medium if it rose, info if it fell |
| `values_shifted` | The mean of a numeric column moved by 25% or more | info |

Categories are compared in columns with up to 30 different values. Means
are not compared in columns where every value is different, such as
identifiers.

## What the audit cannot see

An audit without findings does not prove that nothing is wrong. Each
report lists the gaps it knows of. In general:

- **Other functions.** The audit follows most verbs of dplyr and tidyr,
  [`merge()`](https://rdrr.io/r/base/merge.html),
  [`subset()`](https://rdrr.io/r/base/subset.html),
  [`transform()`](https://rdrr.io/r/base/transform.html), and the
  functions that read and write data in base R, readr, readxl, writexl,
  haven, arrow, data.table and vroom. After anything else, such as
  `df$x <- ...`, [`rbind()`](https://rdrr.io/r/base/cbind.html) or
  [`aggregate()`](https://rdrr.io/r/stats/aggregate.html), it examines
  the result but does not know what the step did. For example,
  `df$x <- as.numeric(df$x)` does not raise `coercion_na`.
- **What your data should look like.** It only knows which columns
  identify a row if you declare them with `keys`, and only knows what
  changed if you give it an earlier run. If `keys` names a table that
  does not exist, it says nothing.
- **Some filters.** To count the rows that
  [`filter()`](https://dplyr.tidyverse.org/reference/filter.html) drops
  because of `NA`, the audit evaluates the condition again. It does so
  only when the condition uses common functions, such as
  [`is.na()`](https://rdrr.io/r/base/NA.html) or `str_detect()`, and not
  for [`subset()`](https://rdrr.io/r/base/subset.html) and
  `filter(.by = )`.
- **Some joins.** A join on a range, such as `join_by(start <= date)`,
  has no match rates. Rows that only the second table has are counted in
  the report, but
  [`right_join()`](https://dplyr.tidyverse.org/reference/mutate-joins.html)
  and
  [`full_join()`](https://dplyr.tidyverse.org/reference/mutate-joins.html)
  raise no finding about them.
- **Large tables.** Above 200,000 rows, the checks of text, distinct
  values and quartiles use a sample of 100,000 rows. Row counts, missing
  values, ranges and totals are still exact. Some checks are not made on
  very large tables: `near_unique` above 200,000 rows,
  `category_variants` above 5,000 different values, `duplicate_rows`
  above 5 million cells, `join_recoverable` above 2 million keys, and
  `filter_na`, `na_introduced`, `na_filled` and `coercion_na` above 5
  million rows.
- **Some files.** `leading_zeros` and `big_int` look at the first 2,000
  rows of text files read by base R or readr, not by `fread()` or
  `vroom()`. And when `glue()`,
  [`Sys.Date()`](https://rdrr.io/r/base/Sys.time.html) or a function of
  yours makes the file name in
  [`write.csv()`](https://rdrr.io/r/utils/write.table.html) or
  [`write.table()`](https://rdrr.io/r/utils/write.table.html), the audit
  does not know which file was written.
- **Long loops.** When one statement takes more than 150 steps, only its
  result is examined.
- **Columns that are not in memory.** `vroom()`, `read_csv(lazy = TRUE)`
  and arrow can return columns that are only read when they are used.
  The audit does not read them for you. The help of
  [`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md)
  says how to have them examined.
- **Tables in a database.** They are examined once
  [`collect()`](https://dplyr.tidyverse.org/reference/compute.html) has
  brought them into R.
- **Values you asked it not to record.** With `values = FALSE`,
  categories and means are not compared with the earlier run.
