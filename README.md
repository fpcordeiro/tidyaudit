# tidyaudit

<!-- badges: start -->
[![CRAN status](https://www.r-pkg.org/badges/version/tidyaudit)](https://CRAN.R-project.org/package=tidyaudit)
[![CRAN downloads](https://cranlogs.r-pkg.org/badges/tidyaudit)](https://cran.r-project.org/package=tidyaudit)
[![R-CMD-check](https://github.com/fpcordeiro/tidyaudit/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/fpcordeiro/tidyaudit/actions/workflows/R-CMD-check.yaml)
[![Codecov test coverage](https://codecov.io/gh/fpcordeiro/tidyaudit/graph/badge.svg)](https://app.codecov.io/gh/fpcordeiro/tidyaudit)
<!-- badges: end -->

`tidyaudit` automatically audits data pipelines without any changes to the code.
Feed your existing scripts to `audit_pipeline()` and it follows every data frame from the input files you read to the output files you write. It creates an HTML report that shows each step and points out what deserves a closer look: joins that add or lose rows, keys that do not match, rows dropped because of missing values, values lost when a column changes type. It can also compare a run with an earlier one.

For interactive sessions at the console, `audit_on()` audits each line as you run it and prints what it finds.
The package also has a diagnostic toolkit for checking joins, keys, filters and missing values yourself.

```r
library(tidyaudit)
audit_pipeline(c("01_import.R", "02_enrich.R", "03_report.R"))
#> 3 scripts · 28 statements · 15 tables · 21 steps · 8 files read · 7 written
#> Ran in 563 ms (audit overhead 167 ms)
#>
#> Findings: 6 high · 16 medium · 12 info
#> ✖ 01_import.R:6 `zip` was read as a number and lost its leading zeros
#> ✖ 01_import.R:16 55 values of `amount` became NA when it changed from character
#> to numeric
#> ✖ 02_enrich.R:11 left_join added 108 rows through repeated matches on `state`
#> (600 in, 708 out)
#> ...
```

The full report opens in your browser. Its diagram has every step, and you can
select one to see what it did:

<img src="man/figures/README-report.png" alt="The diagram of a report with one join selected. A panel next to it says that the join added 108 rows and that 106 rows found no match." width="100%">

The report is one HTML file. To keep it or send it to others, save it with
`report = "audit.html"`. It quotes values from your data, unless you set
`values = FALSE`.

These three scripts come with the package. To try them:

```r
source(system.file("examples", "pipeline", "run_demo.R", package = "tidyaudit"))
```

## Installation

```r
install.packages("tidyaudit")

# The development version
pak::pak("fpcordeiro/tidyaudit")
```

The report needs the jsonlite package, and the example scripts need readr.

## Audit from inside a script

Put this line at the top of a script, and run the script as you always do:

```r
tidyaudit::audit_on()
```

With `Rscript`, write `audit_on(report = "audit.html")` to get the report.

`audit_on()` also works at the console, where it reports as you go:

```r
library(dplyr)
audit_on()
orders <- readr::read_csv("data/raw/orders.csv", show_col_types = FALSE)
#> ! orders: `customer_id` has 202 values written more than one way
#> ! orders: `amount` spells out missing values as text in 55 rows: "N/A" (55)
#> ...
paid <- filter(orders, status == "paid")
#> ! filter: dropped 701 of 4,000 rows (17.5%), 192 because the condition was NA
#>   (missing values in `status`).
audit_off()
```

## Compare with an earlier run

Save an audit and pass it to the next one:

```r
scripts <- c("01_import.R", "02_enrich.R", "03_report.R")
audit <- audit_pipeline(scripts)
saveRDS(audit, "last-run.rds")

# A month later, with new files
audit_pipeline(scripts, baseline = "last-run.rds")
```

The report then also shows what changed since the earlier run:

```
! 01_import.R:7 `orders_raw` went from 4,000 to 2,900 rows since the earlier
run (-27.5%)
! 01_import.R:7 `status` has 1 value not seen in the earlier run: "on hold"
```

## Interactive diagnostics toolkit

`tidyaudit` offers a suite of functions to assist with diagnostics in interactive sessions at the console:

- `validate_join()`: match rates, repeated keys and unmatched rows, before you
  join
- `validate_primary_keys()`: whether some columns identify each row
- `validate_var_relationship()`: whether two columns are one-to-one, one-to-many
  or many-to-many
- `compare_tables()`: what differs between two versions of a table
- `filter_keep()` and `filter_drop()`: filter, and see what was dropped
- `diagnose_nas()`, `summarize_column()` and `get_summary_table()`: missing
  values and summaries of columns
- `diagnose_strings()`: blanks, stray spaces and case variants in text
- `audit_transform()`: what a function changes in a column
- `tab()`: frequency tables and crosstabs

[dtaudit](https://github.com/fpcordeiro/dtaudit) has similar functions for
data.table.

## Learn more

- [Get started](https://fpcordeiro.github.io/tidyaudit/articles/tidyaudit.html)
  goes through one small example.
- [What the pipeline audit checks](https://fpcordeiro.github.io/tidyaudit/articles/checks.html)
  lists every check, and what the audit cannot see.
- [Guide to the diagnostic functions](https://fpcordeiro.github.io/tidyaudit/articles/diagnostics.html)
  shows how to check data by hand.

The audit trail of earlier versions (`audit_trail()` and the `*_tap()`
functions) is deprecated. It still works, but use `audit_pipeline()` instead.

## License

LGPL (>= 3)
