# Get started with tidyaudit

tidyaudit runs your scripts as they are and reports what happened to the
data along the way. This page follows one small example.

``` r

library(tidyaudit)
```

## The example

There are two files. `orders.csv` has six orders:

    order_id,customer_id,status,amount
    1,C1,paid,120.50
    2,C2,paid,80
    3,C2,cancelled,35
    4,C3,NA,60
    5,C4,paid,n/a
    6,C9,paid,45

`customers.csv` says where the customers live:

    customer_id,state,zip
    C1,MA,02139
    C2,NY,10001
    C2,NY,10003
    C3,CA,94110
    C4,MA,01002

The script `orders.R` joins them and adds up the revenue of each state:

``` r

library(dplyr)

orders <- read.csv("orders.csv")
customers <- read.csv("customers.csv")

sales <- orders |>
  filter(status != "cancelled") |>
  left_join(customers, by = "customer_id") |>
  mutate(amount = as.numeric(amount))

by_state <- sales |>
  group_by(state) |>
  summarise(revenue = sum(amount))

write.csv(by_state, "revenue.csv", row.names = FALSE)
```

It runs without an error. But one order is lost, one is counted twice,
and the amount of one has become `NA`.

## Audit it

``` r

audit <- audit_pipeline("orders.R")
#> 
#> ── Pipeline audit: "orders.R" ──────────────────────────────────────────────────
#> 6 statements · 4 tables · 7 steps · 2 files read · 1 written
#> Ran in 192 ms (audit overhead 99 ms)
#> 
#> Findings: 3 high · 4 medium · 4 info
#> ✖ orders.R:4 `zip` was read as a number and lost its leading zeros
#> ✖ orders.R:8 left_join added 1 row through repeated matches on `customer_id` (4
#> in, 5 out)
#> ✖ orders.R:9 1 value of `amount` became NA when it changed from character to
#> numeric
#> ! orders.R:3 `amount` spells out missing values as text in 1 row: "n/a" (1)
#> ! orders.R:7 filter dropped 1 row because the condition was NA (status !=
#> "cancelled")
#> ! orders.R:8 left_join: 1 of 4 rows (25.0%) found no match
#> ! orders.R:13 `revenue` is NA for 1 of 3 groups
#> ℹ orders.R:3 read.csv("orders.csv"): column types were guessed
#> ℹ orders.R:4 read.csv("customers.csv"): column types were guessed
#> ℹ orders.R:13 Grouping column `state` has a missing-value group
#> ℹ orders.R:6 1 warning: There was 1 warning in `mutate()`. ℹ In argument:
#> `amount = as.numeric(amount)`. Caused by warning: ! NAs introduced by c…
```

The script runs as usual and writes the same `revenue.csv`. The summary
then lists what deserves a look, with the file and the line of each
step. `✖` marks a high finding, `!` a medium one, and `ℹ` is for
information. A finding is not always a mistake.

Three of the findings explain what went wrong. The filter on line 7
dropped order 4, because its status is missing. The join on line 8
doubled order 2, because customer C2 is listed twice. On line 9 the
amount “n/a” became `NA`, and with it the revenue of a whole state.

## The report

In an interactive session the full report opens in your browser (this
needs the jsonlite package). It has the evidence for each finding, a
diagram of the pipeline, every table with its columns, and a list of
things that could not be checked.

![The diagram of the pipeline, from orders.csv and customers.csv to
revenue.csv. Each step has its number of rows and a mark for its
findings.](report.png)

The diagram of the pipeline, from orders.csv and customers.csv to
revenue.csv. Each step has its number of rows and a mark for its
findings.

The report is a single HTML file. To keep it, say where it should go:

``` r

audit_pipeline("orders.R", report = "orders-audit.html")
```

## Say what identifies a row

The audit does not know that each customer should be listed once. Tell
it with `keys`, and it checks the column whenever `customers` is
assigned:

``` r

audit <- audit_pipeline("orders.R", keys = list(customers = "customer_id"), quiet = TRUE)
print(audit, n = 2)
#> 
#> ── Pipeline audit: "orders.R" ──────────────────────────────────────────────────
#> 6 statements · 4 tables · 7 steps · 2 files read · 1 written
#> Ran in 126 ms (audit overhead 67 ms)
#> 
#> Findings: 4 high · 4 medium · 4 info
#> ✖ orders.R:4 `zip` was read as a number and lost its leading zeros
#> ✖ orders.R:4 `customer_id` does not identify the rows of `customers`
#> … and 10 more in the report.
```

## Follow the run

With `messages = TRUE` there is a line for each join and each filter
while the script runs, and for any other step with a high or medium
finding:

``` r

audit_pipeline("orders.R", messages = TRUE, quiet = TRUE)
#> ! orders.R:3 orders: `amount` spells out missing values as text in 1 row: "n/a"
#>   (1)
#> ✖ orders.R:4 customers: `zip` was read as a number and lost its leading zeros
#> ! orders.R:7 filter: dropped 2 of 6 rows (33.3%), 1 because the condition was
#>   NA (missing values in `status`).
#> ✖ orders.R:8 left_join: 4 rows in, 5 out. 1 row added because `customers`
#>   repeats 1 key value; 1 row (25.0%) found no match in `customers`.
#> ✖ orders.R:9 sales: 1 value of `amount` became NA when it changed from
#>   character to numeric
#> ! orders.R:13 by_state: `revenue` is NA for 1 of 3 groups
```

## Start from inside the script

Instead of calling
[`audit_pipeline()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_pipeline.md),
you can put one line at the top of a script:

``` r

tidyaudit::audit_on()
```

Then run the script the way you always do, with
[`source()`](https://rdrr.io/r/base/source.html), `Rscript` or the
Source button of your editor. The audit ends with the script. With
`Rscript`, write `audit_on(report = "orders-audit.html")` to get a
report.

At the console,
[`audit_on()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_on.md)
reports as you go, and
[`audit_off()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_on.md)
ends the audit.

To audit only a part of a script, wrap it in `audit_pipeline({ ... })`.

## Compare with an earlier run

Save an audit, and you can compare the next run with it:

``` r

saveRDS(audit, "last-run.rds")
```

Say a new `orders.csv` arrives a month later:

    order_id,customer_id,status,amount
    7,C1,paid,75
    8,C2,paid,30
    9,C4,returned,90

``` r

audit <- audit_pipeline("orders.R", baseline = "last-run.rds", quiet = TRUE)
print(audit, n = 5)
#> 
#> ── Pipeline audit: "orders.R" ──────────────────────────────────────────────────
#> 6 statements · 4 tables · 7 steps · 2 files read · 1 written
#> Ran in 82 ms (audit overhead 65 ms)
#> 
#> Findings: 3 high · 2 medium · 12 info
#> ✖ orders.R:4 `zip` was read as a number and lost its leading zeros
#> ✖ orders.R:8 left_join added 1 row through repeated matches on `customer_id` (3
#> in, 4 out)
#> ✖ orders.R:3 `orders` changed type: `amount` character to integer
#> ! orders.R:3 `orders` went from 6 to 3 rows since the earlier run (-50.0%)
#> ! orders.R:3 `status` has 1 value not seen in the earlier run: "returned"
#> … and 12 more in the report.
```

The new file has a status that the script does not expect, so the
returned order is counted as revenue.

## Good to know

- The report quotes values from your data. Use `values = FALSE` to leave
  them out.
- If a script stops with an error,
  [`audit_last()`](https://fpcordeiro.github.io/tidyaudit/reference/audit_last.md)
  returns the audit up to that point.
- [What the pipeline audit
  checks](https://fpcordeiro.github.io/tidyaudit/articles/checks.md)
  lists every check, and what the audit cannot see.
- The [guide to the diagnostic
  functions](https://fpcordeiro.github.io/tidyaudit/articles/diagnostics.md)
  shows how to check joins, keys, filters and columns yourself.
