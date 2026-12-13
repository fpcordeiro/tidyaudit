# -- One-way tabulation -------------------------------------------------------

test_that("one-way tab returns correct structure", {
  result <- tab(mtcars, cyl)

  expect_s3_class(result, "tidyaudit_tab")
  expect_equal(result$type, "oneway")
  expect_equal(result$var_name, "cyl")
  expect_equal(result$n_obs, 32L)
  expect_equal(result$n_missing, 0L)
  expect_false(result$weighted)
  expect_null(result$wt_name)

  tbl <- result$table
  expect_true("Total" %in% tbl$Value)
  expect_equal(tbl$Freq[tbl$Value == "Total"], 32)
  expect_equal(tbl$Percent[tbl$Value == "Total"], 100.0)
})

test_that("one-way tab frequencies are correct", {
  result <- tab(mtcars, cyl)
  tbl <- result$table[result$table$Value != "Total", ]

  expect_equal(tbl$Freq[tbl$Value == "4"], 11)
  expect_equal(tbl$Freq[tbl$Value == "6"], 7)
  expect_equal(tbl$Freq[tbl$Value == "8"], 14)
})

test_that("one-way tab cumulative percentage does not exceed 100", {
  result <- tab(mtcars, cyl)
  tbl <- result$table[result$table$Value != "Total", ]
  expect_true(all(tbl$Cum_Percent <= 100.0))
})

test_that("one-way tab prints without error", {
  result <- tab(mtcars, cyl)
  output <- capture.output(print(result), type = "message")
  expect_true(any(grepl("Tabulation: cyl", output)))
  expect_true(any(grepl("Total", output)))
})

# -- Sorting ------------------------------------------------------------------

test_that(".sort = 'freq_desc' sorts by descending frequency", {
  result <- tab(mtcars, cyl, .sort = "freq_desc")
  tbl <- result$table[result$table$Value != "Total", ]
  expect_equal(tbl$Value[1], "8")
  expect_equal(tbl$Value[2], "4")
  expect_equal(tbl$Value[3], "6")
})

test_that(".sort = 'freq_asc' sorts by ascending frequency", {
  result <- tab(mtcars, cyl, .sort = "freq_asc")
  tbl <- result$table[result$table$Value != "Total", ]
  expect_equal(tbl$Value[1], "6")
})

test_that(".sort = 'value_desc' reverses alphabetical order", {
  result <- tab(mtcars, cyl, .sort = "value_desc")
  tbl <- result$table[result$table$Value != "Total", ]
  expect_equal(tbl$Value[1], "8")
  expect_equal(tbl$Value[3], "4")
})

# -- Cutoff -------------------------------------------------------------------

test_that(".cutoff top-N groups remaining into (Other)", {
  result <- tab(mtcars, cyl, .sort = "freq_desc", .cutoff = 2)
  tbl <- result$table

  expect_true("(Other)" %in% tbl$Value)
  expect_equal(result$n_other, 1L)
  data_rows <- tbl[!tbl$Value %in% c("Total", "(Other)"), ]
  expect_equal(nrow(data_rows), 2L)
})

test_that(".cutoff proportional threshold works", {
  result <- tab(mtcars, cyl, .cutoff = 0.5)
  tbl <- result$table
  # cyl=8 has 43.8% — need at least 50%, so top 2 by freq (8=14, 4=11) kept
  expect_true("(Other)" %in% tbl$Value)
  data_rows <- tbl[!tbl$Value %in% c("Total", "(Other)"), ]
  expect_equal(nrow(data_rows), 2L)
  # The kept values should cumulatively reach >= 50%
  expect_gte(sum(data_rows$Freq) / 32, 0.5)
})

test_that(".cutoff = 0 errors", {
  expect_error(tab(mtcars, cyl, .cutoff = 0), "positive")
})

test_that(".cutoff = -1 errors", {
  expect_error(tab(mtcars, cyl, .cutoff = -1), "positive")
})

# -- Weighted -----------------------------------------------------------------

test_that("weighted tabulation uses .wt sums", {
  result <- tab(mtcars, cyl, .wt = mpg)

  expect_true(result$weighted)
  expect_equal(result$wt_name, "mpg")

  tbl <- result$table
  total <- tbl$Freq[tbl$Value == "Total"]
  expect_equal(total, sum(mtcars$mpg), tolerance = 0.1)
})

test_that("weighted tabulation prints weight name in header", {
  result <- tab(mtcars, cyl, .wt = mpg)
  output <- capture.output(print(result), type = "message")
  expect_true(any(grepl("weighted by mpg", output)))
})

# -- NA handling --------------------------------------------------------------

test_that(".na = 'include' shows NA as category", {
  df <- data.frame(x = c("a", "b", NA, "a"), stringsAsFactors = FALSE)
  result <- tab(df, x, .na = "include")

  expect_equal(result$n_missing, 1L)
  expect_true("<NA>" %in% result$table$Value)
})

test_that(".na = 'exclude' drops NAs", {
  df <- data.frame(x = c("a", "b", NA, "a"), stringsAsFactors = FALSE)
  result <- tab(df, x, .na = "exclude")

  expect_false("<NA>" %in% result$table$Value)
  total <- result$table$Freq[result$table$Value == "Total"]
  expect_equal(total, 3)
})

test_that(".na = 'only' shows only NA rows", {
  df <- data.frame(x = c("a", "b", NA, "a"), stringsAsFactors = FALSE)
  result <- tab(df, x, .na = "only")
  tbl <- result$table[result$table$Value != "Total", ]
  expect_equal(nrow(tbl), 1L)
  expect_equal(tbl$Value, "<NA>")
})

# -- Two-way crosstabulation --------------------------------------------------

test_that("two-way tab returns correct structure", {
  result <- tab(mtcars, cyl, gear)

  expect_s3_class(result, "tidyaudit_tab")
  expect_equal(result$type, "twoway")
  expect_equal(result$var1_name, "cyl")
  expect_equal(result$var2_name, "gear")
  expect_equal(result$display, "count")
  expect_equal(result$grand_total, 32)
})

test_that("two-way tab matrix has correct dimensions", {
  result <- tab(mtcars, cyl, gear)
  mat <- result$matrix

  # 3 cyl values + Total row = 4 rows
  expect_equal(nrow(mat), 4L)
  # cyl + 3 gear values + Total = 5 columns
  expect_equal(ncol(mat), 5L)
  expect_true("Total" %in% names(mat))
  expect_true("Total" %in% mat[[1L]])
})

test_that("two-way tab prints without error", {
  result <- tab(mtcars, cyl, gear)
  output <- capture.output(print(result), type = "message")
  expect_true(any(grepl("Crosstabulation", output)))
})

test_that(".display = 'row_pct' shows percentages", {
  result <- tab(mtcars, cyl, gear, .display = "row_pct")
  mat <- result$matrix
  # First data row, second column (first gear value) should contain %
  cell <- mat[1, 2]
  expect_true(grepl("%", cell))
})

test_that(".display = 'col_pct' works", {
  result <- tab(mtcars, cyl, gear, .display = "col_pct")
  mat <- result$matrix
  cell <- mat[1, 2]
  expect_true(grepl("%", cell))
})

test_that(".display = 'total_pct' works", {
  result <- tab(mtcars, cyl, gear, .display = "total_pct")
  mat <- result$matrix
  cell <- mat[1, 2]
  expect_true(grepl("%", cell))
})

test_that("two-way weighted works", {
  result <- tab(mtcars, cyl, gear, .wt = mpg)
  expect_true(result$weighted)
  expect_equal(result$grand_total, sum(mtcars$mpg), tolerance = 0.1)
})

test_that("weighted crosstabs retain per-cell precision and unpadded counts", {
  old <- options(digits = 7, scipen = 0, OutDec = ".")
  on.exit(options(old), add = TRUE)
  d <- data.frame(r = c("A", "A", "B", "C", "C"),
                  s = c("X", "Y", "Y", "X", "Y"),
                  w = c(1234.5, 0.125, 1e-8, 0.25, 12.345678))
  expected <- data.frame(
    r = c("A", "B", "C", "Total"),
    X = c("1,234.5", "0", "0.25", "1,234.75"),
    Y = c("0.125", "0.00000001", "12.34568", "12.47068"),
    Total = c("1,234.625", "0.00000001", "12.59568", "1,247.221"),
    stringsAsFactors = FALSE
  )
  expect_identical(tab(d, r, s, .wt = w)$matrix, expected)
})

test_that("crosstab percentages handle zero margins and keep count totals", {
  d <- data.frame(r = c("A", "B", "B", "C"), s = c("X", "X", "Y", "Z"),
                  w = c(1, 1, 2, 0))
  cells <- list(
    row_pct = c("100.0%", "33.3%", "0.0%", "66.7%"),
    col_pct = c("50.0%", "50.0%", "0.0%", "100.0%"),
    total_pct = c("25.0%", "25.0%", "0.0%", "50.0%")
  )
  for (display in names(cells)) {
    mat <- tab(d, r, s, .wt = w, .display = display)$matrix
    expect_identical(c(mat$X[1:2], mat$Y[1:2]), cells[[display]])
    expect_identical(c(mat$X[3], mat$Y[3], mat$Z[1:3]), rep("0.0%", 5L))
    expect_identical(c(mat$X[4], mat$Y[4], mat$Z[4]), c("2", "2", "0"))
    expect_identical(mat$Total, c("1", "3", "0", "4"))
    empty <- tab(d[0, ], r, s, .wt = w, .display = display)$matrix
    expect_identical(empty, data.frame(r = "Total", Total = "0"))
  }
})

test_that("scientific notation cannot change weighted cell assignments", {
  old <- options(scipen = -9)
  on.exit(options(old), add = TRUE)
  d <- data.frame(r = c("A", "B"), s = c("Y", "X"), w = c(7.5, 3))
  result <- tab(d, r, s, .wt = w)
  expect_equal(result$grand_total, sum(d$w))
  expect_equal(unname(result$counts), matrix(c(0, 3, 7.5, 0), nrow = 2))
})

# -- as.data.frame ------------------------------------------------------------

test_that("as.data.frame one-way returns data without Total", {
  result <- tab(mtcars, cyl)
  df <- as.data.frame(result)

  expect_false("Total" %in% df$Value)
  expect_equal(nrow(df), 3L)
  expect_true("Freq" %in% names(df))
})

test_that("as.data.frame two-way returns numeric counts without Total", {
  result <- tab(mtcars, cyl, gear)
  df <- as.data.frame(result)

  expect_false("Total" %in% df[[1L]])
  expect_false("Total" %in% names(df))
  expect_equal(nrow(df), 3L)
  # Values should be numeric, not formatted strings
  expect_true(is.numeric(df[[2L]]))
})

# -- Edge cases ---------------------------------------------------------------

test_that("tab errors on 0 variables", {
  expect_error(tab(mtcars), "At least one variable")
})

test_that("tab errors on 3+ variables", {
  expect_error(tab(mtcars, cyl, gear, am), "at most 2")
})

test_that("tab errors on non-existent column", {
  expect_error(tab(mtcars, nonexistent), "not found")
})

test_that("tab errors on non-data.frame", {
  expect_error(tab(1:10, x), "data.frame")
})

test_that("tab works with factor variables", {
  df <- data.frame(
    x = factor(c("b", "a", "c", "a", "b"), levels = c("c", "b", "a"))
  )
  result <- tab(df, x, .sort = "value_asc")
  tbl <- result$table[result$table$Value != "Total", ]
  # Factor level order: c, b, a
  expect_equal(tbl$Value[1], "c")
  expect_equal(tbl$Value[2], "b")
  expect_equal(tbl$Value[3], "a")
})

test_that("tab with all NAs and .na = 'exclude' produces empty table", {
  df <- data.frame(x = c(NA, NA, NA))
  result <- tab(df, x, .na = "exclude")
  tbl <- result$table[result$table$Value != "Total", ]
  expect_equal(nrow(tbl), 0L)
})

test_that("high-cardinality warning fires", {
  df <- data.frame(x = as.character(seq_len(60)), stringsAsFactors = FALSE)
  expect_warning(tab(df, x), "unique values")
})

test_that("wide crosstabs report the cell count even after a row cutoff", {
  d <- data.frame(r = 1:51, s = 1:51)
  expect_warning(result <- tab(d, r, s, .cutoff = 1), "102 cells")
  expect_identical(dim(result$counts), c(2L, 51L))
  expect_no_warning(tab(d[1:50, ], r, s, .cutoff = 1))
  d$s <- "X"
  expect_warning(tab(d, r, s), "51 cells")
  expect_no_warning(tab(d, r, s, .cutoff = 1))
})

test_that("n_missing counts rows where any variable is NA", {
  df <- data.frame(
    x = c("a", NA,  "b", "a", NA),
    y = c(NA,  "p", "q", "p", NA),
    stringsAsFactors = FALSE
  )
  # Rows with any NA: 1 (y=NA), 2 (x=NA), 5 (both NA) = 3 rows
  result <- tab(df, x, y)
  expect_equal(result$n_missing, 3L)
})

test_that("numeric values sort correctly with .na = 'include'", {
  df <- data.frame(x = c(2, 10, 100, 2, NA, 10))
  result <- tab(df, x, .sort = "value_asc", .na = "include")
  tbl <- result$table[result$table$Value != "Total", ]
  # <NA> should be last; numeric values should sort as 2, 10, 100 (not "10", "100", "2")
  non_na <- tbl$Value[tbl$Value != "<NA>"]
  expect_equal(non_na, c("2", "10", "100"))
})

test_that("piping works: df |> tab(var)", {
  result <- mtcars |> tab(cyl)
  expect_s3_class(result, "tidyaudit_tab")
  expect_equal(result$table$Freq[result$table$Value == "Total"], 32)
})

test_that("two-way tab includes categories seen only alongside missing values", {
  d <- data.frame(a = c("A", "B", NA, NA), b = c("X", NA, "Y", NA),
                  w = c(3, 4, 5, 6))
  result <- tab(d, a, b)
  expect_equal(result$grand_total, 4)
  expect_equal(result$counts["B", "<NA>"], 1)
  expect_equal(result$counts["<NA>", "Y"], 1)
  expect_equal(result$counts["<NA>", "<NA>"], 1)

  weighted <- tab(d, a, b, .wt = w)
  expected <- matrix(c(3, 0, 0, 0, 0, 5, 0, 4, 6), 3,
                     dimnames = list(c("A", "B", "<NA>"), c("X", "Y", "<NA>")))
  expect_equal(weighted$counts, expected)
  expect_equal(weighted$row_totals, rowSums(expected))
  expect_equal(weighted$col_totals, colSums(expected))
  expect_equal(weighted$grand_total, 18)
  expect_equal(unname(as.matrix(as.data.frame(weighted)[-1])), unname(expected))

  missing <- tab(d, a, b, .wt = w, .na = "only")
  expect_equal(missing$counts, expected[-1, -1])
  expect_equal(missing$grand_total, 15)
  expect_equal(tab(d, a, b, .na = "exclude")$grand_total, 1)
  expect_equal(tab(d[2, ], a, b, .na = "only")$counts["B", "<NA>"], 1)
})

test_that("two-way cutoff ranks and collapses rows with missing column values", {
  d <- data.frame(a = c("A", "A", "B", "C", NA), b = c("X", NA, NA, NA, "X"),
                  w = c(1, 2, 5, 1, 10))
  plain <- tab(d, a, b, .cutoff = 1)
  expect_equal(plain$counts["A", "<NA>"], 1)
  expect_equal(plain$counts["(Other)", "<NA>"], 2)
  expect_equal(plain$counts["<NA>", "X"], 1)
  for (cut in list(1, 0.5)) {
    weighted <- tab(d, a, b, .wt = w, .cutoff = cut)
    expect_equal(weighted$counts["B", "<NA>"], 5)
    expect_equal(weighted$counts["(Other)", "<NA>"], 3)
    expect_equal(weighted$counts["(Other)", "X"], 1)
    expect_equal(weighted$grand_total, 19)
    only <- tab(d, a, b, .wt = w, .cutoff = cut, .na = "only")
    expect_equal(only$grand_total, 18)
    expect_equal(only$counts["(Other)", "<NA>"], 3)
  }
})

test_that("empty crosstabs have zero totals and a stable extraction schema", {
  d <- data.frame(a = "A", b = "B", w = 1)
  for (result in list(tab(d[0, ], a, b), tab(d, a, b, .na = "only"),
                      tab(d, a, b, .wt = w, .na = "only", .cutoff = 1))) {
    expect_equal(result$grand_total, 0)
    expect_identical(dim(result$counts), c(0L, 0L))
    expect_identical(as.data.frame(result), data.frame(a = character()))
    expect_no_error(capture.output(print(result), type = "message"))
  }
})

test_that("factor level ordering survives cross-tabulation with NAs and weights", {
  d <- data.frame(a = factor(c("A", "B", NA), levels = c("B", "A")),
                  b = factor(c("X", NA, "Y"), levels = c("Y", "X")),
                  w = c(2, 3, 4))
  r <- tab(d, a, b, .wt = w)
  expect_equal(rownames(r$counts), c("B", "A", "<NA>"))
  expect_equal(colnames(r$counts), c("Y", "X", "<NA>"))
  expect_equal(r$grand_total, 9)
  expect_equal(tab(d, a, b, .sort = "value_desc")$counts["<NA>", "Y"], 1)
})

test_that("literal categories remain distinct from generated rows", {
  d <- data.frame(a = c("Total", "<NA>", NA, "", "(Other)"))
  r <- tab(d, a)
  extracted <- as.data.frame(r)
  expect_true(all(c("Total", "<NA>", "", "(Other)") %in% extracted$Value))
  expect_equal(nrow(extracted), 5)
  expect_identical(anyDuplicated(r$table$Value), 0L)
  expect_equal(r$label_map$rows$kind[r$label_map$rows$value %in% "<NA>"], "value")
  expect_equal(sum(r$label_map$rows$kind == "missing"), 1L)

  d <- data.frame(a = c("(Other)", "(Other)", "B"), b = "X")
  expect_equal(as.data.frame(tab(d, a, .cutoff = 1))$Freq, c(2, 1))
  r <- tab(d, a, b, .cutoff = 1)
  expect_identical(anyDuplicated(rownames(r$counts)), 0L)
  expect_equal(unname(r$row_totals), c(2, 1))
  expect_equal(r$label_map$rows$kind, c("value", "other", "total"))
  printed <- capture.output(print(r), type = "message")
  expect_true(any(grepl("(Other).1 collapses", printed, fixed = TRUE)))
})

test_that("label maps retain exact values that format identically", {
  d <- data.frame(x = c(1, 1 + 1e-15))
  tabulated <- tab(d, x)
  map <- tabulated$label_map$rows
  expect_identical(map$value[map$kind == "value"], d$x)
  expect_identical(as.data.frame(tabulated)$Freq, c(1, 1))
})

test_that("two-way column names cannot replace labels, margins or other cells", {
  d <- data.frame(r = c("A", "B", "C", "D", "E", "F", "G"),
                  s = c("r", "Total", "<NA>", NA, "", "r.1", "Total.1"))
  r <- tab(d, r, s)
  df <- as.data.frame(r)
  expect_equal(df$r, d$r)
  expect_equal(ncol(df), 8L)
  expect_equal(ncol(r$matrix), 9L)
  expect_identical(names(df), names(r$matrix)[-9])
  expect_identical(anyDuplicated(names(r$matrix)), 0L)
  expect_true(all(nzchar(names(df))))
  expect_equal(unname(rowSums(df[-1])), rep(1, 7))
  map <- r$label_map$columns
  expect_equal(df[[map$label[map$kind == "missing"]]][4], 1)
  expect_equal(df[[map$label[map$value %in% ""]]][5], 1)
  expect_equal(df[[map$label[map$value %in% "Total"]]][2], 1)
  expect_equal(df[[map$label[map$value %in% "<NA>"]]][3], 1)
  printed <- capture.output(print(r), type = "message")
  expect_true(any(grepl("<NA>.1 marks missing", printed, fixed = TRUE)))
  expect_true(any(grepl("Total.2 marks the total", printed, fixed = TRUE)))
})
