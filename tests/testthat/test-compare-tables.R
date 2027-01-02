test_that("compare_tables detects identical tables", {
  x <- data.frame(id = 1:3, value = c(10, 20, 30))
  result <- compare_tables(x, x)

  expect_s3_class(result, "compare_tbl")
  expect_equal(result$nrow_x, 3L)
  expect_equal(result$nrow_y, 3L)
  expect_equal(length(result$only_x), 0L)
  expect_equal(length(result$only_y), 0L)
})

test_that("compare_tables detects column differences", {
  x <- data.frame(id = 1:3, value = 1:3, extra_x = 4:6)
  y <- data.frame(id = 1:3, value = 1:3, extra_y = 7:9)
  result <- compare_tables(x, y)

  expect_equal(result$only_x, "extra_x")
  expect_equal(result$only_y, "extra_y")
  expect_true("id" %in% result$common_columns)
  expect_true("value" %in% result$common_columns)
})

test_that("compare_tables detects row count differences", {
  x <- data.frame(id = 1:5, value = 1:5)
  y <- data.frame(id = 1:3, value = 1:3)
  result <- compare_tables(x, y)

  expect_equal(result$nrow_x, 5L)
  expect_equal(result$nrow_y, 3L)
})

test_that("compare_tables detects type mismatches", {
  x <- data.frame(id = 1:3, mixed = c(1L, 2L, 3L))
  y <- data.frame(id = 1:3, mixed = c("a", "b", "c"), stringsAsFactors = FALSE)
  result <- compare_tables(x, y)

  expect_false(is.null(result$type_mismatches))
  expect_equal(nrow(result$type_mismatches), 1L)
  expect_equal(result$type_mismatches$column, "mixed")
})

test_that("compare_tables auto-detects keys", {
  x <- data.frame(id = c(1L, 2L, 3L), name = c("a", "b", "c"),
                   value = c(10.0, 20.0, 30.0), stringsAsFactors = FALSE)
  y <- data.frame(id = c(1L, 2L, 3L), name = c("a", "b", "c"),
                   value = c(10.1, 20.0, 30.5), stringsAsFactors = FALSE)
  result <- compare_tables(x, y)

  expect_false(is.null(result$key_summary))
  expect_true(result$key_summary$auto)
  expect_true("id" %in% result$key_summary$keys)
  expect_true("name" %in% result$key_summary$keys)
})

test_that("compare_tables works with explicit key_cols", {
  x <- data.frame(id = 1:3, value = c(10.0, 20.0, 30.0))
  y <- data.frame(id = 1:3, value = c(10.1, 20.0, 30.5))
  result <- compare_tables(x, y, key_cols = "id")

  expect_false(is.null(result$key_summary))
  expect_false(result$key_summary$auto)
  expect_equal(result$key_summary$keys, "id")
})

test_that("compare_tables computes numeric discrepancies with keys", {
  x <- data.frame(id = 1:3, value = c(10.0, 20.0, 30.0))
  y <- data.frame(id = 1:3, value = c(10.5, 20.0, 30.5))
  result <- compare_tables(x, y, key_cols = "id")

  expect_false(is.null(result$numeric_summary))
  expect_equal(result$comparison_method, "keys")
  expect_equal(result$rows_matched, 3L)
  expect_equal(result$numeric_summary$column, "value")
})

test_that("compare_tables computes numeric discrepancies by row index", {
  x <- data.frame(value = c(10.0, 20.0, 30.0))
  y <- data.frame(value = c(10.5, 20.0, 30.5))
  result <- compare_tables(x, y)

  expect_equal(result$comparison_method, "row_index")
  expect_false(is.null(result$numeric_summary))
})

test_that("compare_tables errors with no common columns", {
  x <- data.frame(a = 1:3)
  y <- data.frame(b = 1:3)
  expect_error(compare_tables(x, y), "No matching column names")
})

test_that("compare_tables errors with invalid key_cols", {
  x <- data.frame(id = 1:3)
  y <- data.frame(id = 1:3)
  expect_error(compare_tables(x, y, key_cols = "nonexistent"), "not present")
})

test_that("compare_tables key overlap summary is correct", {
  x <- data.frame(id = c(1L, 2L, 3L), value = c(10, 20, 30))
  y <- data.frame(id = c(2L, 3L, 4L), value = c(40, 50, 60))
  result <- compare_tables(x, y, key_cols = "id")

  expect_equal(result$key_summary$matches, 2L)
  expect_equal(result$key_summary$only_x, 1L)
  expect_equal(result$key_summary$only_y, 1L)
})

test_that("print.compare_tbl produces output", {
  x <- data.frame(id = 1:3, value = c(10.0, 20.0, 30.0))
  y <- data.frame(id = 1:3, value = c(10.1, 20.0, 30.5))
  result <- compare_tables(x, y, key_cols = "id")

  output <- capture.output(print(result), type = "message")
  combined <- paste(output, collapse = "\n")
  expect_true(grepl("Table Comparison", combined))
})

test_that("compare_tables works with tibbles", {
  skip_if_not_installed("dplyr")
  x <- dplyr::tibble(id = 1:3, value = c(10.0, 20.0, 30.0))
  y <- dplyr::tibble(id = 1:3, value = c(10.1, 20.0, 30.5))
  result <- compare_tables(x, y, key_cols = "id")

  expect_s3_class(result, "compare_tbl")
  expect_false(is.null(result$numeric_summary))
})

test_that("compare_tables handles no numeric columns", {
  x <- data.frame(id = c("a", "b", "c"), stringsAsFactors = FALSE)
  y <- data.frame(id = c("a", "b", "d"), stringsAsFactors = FALSE)
  result <- compare_tables(x, y)

  expect_true(is.na(result$comparison_method))
  expect_null(result$numeric_summary)
})

test_that("compare_tables warns when key columns are non-unique", {
  x <- data.frame(id = c(1L, 1L, 2L), value = c(10.0, 20.0, 30.0))
  y <- data.frame(id = c(1L, 2L), value = c(10.1, 30.5))

  expect_warning(
    compare_tables(x, y, key_cols = "id"),
    "primary key"
  )
})

# --- tol, top_n, discrepancies, match_summary tests ---

test_that("tol = 0 is backward compatible", {
  x <- data.frame(id = 1:3, value = c(10.0, 20.0, 30.0))
  y <- data.frame(id = 1:3, value = c(10.5, 20.0, 30.5))
  result <- compare_tables(x, y, key_cols = "id")

  expect_equal(result$tol, .Machine$double.eps)
  expect_equal(result$top_n, Inf)
  expect_false(is.null(result$match_summary))
  expect_false(is.null(result$discrepancies))
  expect_equal(result$numeric_summary$n_over_tol, 2L)
})

test_that("tol filters discrepancies correctly", {
  x <- data.frame(id = 1:4, value = c(10.0, 20.0, 30.0, 40.0))
  y <- data.frame(id = 1:4, value = c(10.1, 20.0, 30.5, 40.2))
  result <- compare_tables(x, y, key_cols = "id", tol = 0.15)

  # Only id=3 (diff=0.5) and id=4 (diff=0.2) exceed tol=0.15
  expect_equal(nrow(result$discrepancies), 2L)
  expect_true(all(result$discrepancies$abs_diff > 0.15))
  expect_equal(result$numeric_summary$n_over_tol, 2L)
})

test_that("tol classifies matched rows correctly", {
  x <- data.frame(id = 1:4, value = c(10.0, 20.0, 30.0, 40.0))
  y <- data.frame(id = 1:4, value = c(10.1, 20.0, 30.5, 40.0))
  result <- compare_tables(x, y, key_cols = "id", tol = 0.15)

  ms <- result$match_summary
  # id=1 (diff=0.1 <= 0.15): no disc; id=2,4 (diff=0): no disc; id=3 (diff=0.5): disc
  expect_equal(ms$matched_no_disc, 3L)
  expect_equal(ms$matched_with_disc, 1L)
  expect_equal(ms$pct_no_disc, 0.75)
  expect_equal(ms$pct_with_disc, 0.25)
})

test_that("top_n truncates discrepancies per column", {
  x <- data.frame(id = 1:5, value = c(10, 20, 30, 40, 50))
  y <- data.frame(id = 1:5, value = c(11, 22, 33, 44, 55))
  result <- compare_tables(x, y, key_cols = "id", top_n = 2)

  # All 5 rows differ, but only top 2 per column stored
  expect_equal(nrow(result$discrepancies), 2L)
  # Should be the largest diffs (id=5: diff=5, id=4: diff=4)
  expect_equal(result$discrepancies$abs_diff[1], 5)
  expect_equal(result$discrepancies$abs_diff[2], 4)
})

test_that("top_n = Inf returns all discrepancies", {
  x <- data.frame(id = 1:5, value = c(10, 20, 30, 40, 50))
  y <- data.frame(id = 1:5, value = c(11, 22, 33, 44, 55))
  result <- compare_tables(x, y, key_cols = "id", top_n = Inf)

  expect_equal(nrow(result$discrepancies), 5L)
})

test_that("max_pairs checks actual matches before expanding duplicate keys", {
  keys <- c("n", ".row_x", ".row_y")
  x <- data.frame(n = c(NA, NA, 2L, 3L, 3L), .row_x = 1L, .row_y = 2L, a = 0)
  y <- data.frame(n = c(NA, NA, NA, 2L, 4L), .row_x = 1L, .row_y = 2L, a = 1)
  # Six pairs for the missing key and one for 2. The two 3s are unmatched.
  full <- suppressWarnings(compare_tables(x, y, keys, top_n = 1L))
  capped <- suppressWarnings(compare_tables(x, y, keys, top_n = 1L, max_pairs = 7))
  expect_identical(capped, full)
  expect_equal(capped$rows_matched, 7L)
  expect_equal(capped$total_discrepancies, 7L)
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path), add = TRUE)
  writeLines("previous report", path)
  expect_error(suppressWarnings(compare_tables(
    x, y, keys, top_n = 1L, max_pairs = 6L, file = path
  )), "max_pairs.*7 > 6")
  expect_identical(readLines(path), "previous report")
  expect_error(compare_tables(x, y, keys, on_non_unique = "stop", max_pairs = 0),
               "primary key")
})

test_that("max_pairs detects expansion above the integer limit before joining", {
  x <- data.frame(id = rep(1L, 50000L), value = 1)
  expect_error(suppressWarnings(compare_tables(
    x, x, "id", max_pairs = 10000L
  )), "max_pairs.*2,500,000,000 > 10,000")
})

test_that("max_pairs accepts zero and checks keyed and positional value comparisons", {
  x <- data.frame(id = 1:3, value = 1)
  y <- data.frame(id = 2:3, value = 0)
  for (key in list("id", character())) {
    expect_identical(compare_tables(x, y, key, max_pairs = 2L),
                     compare_tables(x, y, key))
    expect_error(compare_tables(x, y, key, max_pairs = 1L), "max_pairs")
    empty <- compare_tables(x, y[0, ], key, max_pairs = 0)
    expect_equal(empty$total_discrepancies, 0)
  }
  only_keys <- compare_tables(x["id"], y["id"], "id", max_pairs = 0)
  expect_equal(only_keys$key_summary$matches, 2L)
  for (limit in list(-1, -Inf, 0.5, NA_real_, NaN, NULL, "5", TRUE, 1:2, matrix(1))) {
    expect_error(compare_tables(x, y, "id", max_pairs = limit), "max_pairs")
  }
})

test_that("per-column limits retain stable ties, missing transitions and full counts", {
  x <- data.frame(id = 11:18, a = c(NA, rep(0, 7)), b = 1:8,
                  status = rep("old", 8), absent = NA_real_)
  y <- transform(x, a = c(1, 4, 7, NA, 7, Inf, 7, 0), b = -b, status = "new")
  for (keys in list("id", character())) {
    if (length(keys)) y <- y[8:1, ]
    full <- compare_tables(x, y, keys)
    offset <- if (length(keys)) 10L else 0L
    expect_equal(full$discrepancies[[1]][1:7], offset + c(6, 3, 5, 7, 2, 1, 4))
    for (limit in c(1L, 3L, 6L)) {
      result <- compare_tables(x, y, keys, top_n = limit)
      expect_identical(result$numeric_summary, full$numeric_summary)
      expect_identical(result$categorical_summary, full$categorical_summary)
      expect_identical(result$match_summary, full$match_summary)
      expect_equal(result$total_discrepancies, 23L)
      for (nm in c("a", "b")) {
        first <- function(d) head(d[d$column == nm, ], limit)
        actual <- first(result$discrepancies)
        expected <- first(full$discrepancies)
        row.names(actual) <- row.names(expected) <- NULL
        expect_identical(actual, expected)
      }
      expect_identical(result$categorical_discrepancies,
                       head(full$categorical_discrepancies, limit))
    }
    if (length(keys)) y <- y[8:1, ]
  }
})

test_that("top_n caps retained details even when changes span different rows", {
  x <- data.frame(id = 1:6, a = 0, b = NA_real_, note = "old")
  y <- transform(x, a = c(1, 2, 0, 0, 0, 0), b = c(NA, NA, 1, 1, NA, NA),
                 note = c(rep("old", 4), "new", "new"))
  r <- compare_tables(x, y, "id", top_n = 1L)
  expect_identical(r$discrepancies$id, c(2L, 3L))
  expect_identical(r$categorical_discrepancies$id, 5L)
  expect_identical(r$match_summary$matched_with_disc, 6L)
  expect_equal(r$total_discrepancies, 6L)
  expect_true(is.na(r$discrepancies$pct_diff[2L]))
})

test_that("ranking matrix changes preserves row keys across component boundaries", {
  x <- data.frame(id = 11:13, amount = I(matrix(0, 3, 2)))
  y <- x
  y$amount[,] <- c(5, 3, 2, 1, 0, 6)
  r <- compare_tables(x, y, "id", top_n = 2L)
  expect_identical(r$discrepancies$id, c(13L, 11L))
  expect_equal(r$discrepancies$abs_diff, c(6, 5))
  expect_identical(r$discrepancies$pct_diff, c(1, 1))
  expect_equal(r$total_discrepancies, 5L)
  expect_equal(r$match_summary$matched_with_disc, 3L)
})

test_that("discrepancies data.frame has correct structure with keys", {
  x <- data.frame(id = c("a", "b", "c"), date = c("2024-01-01", "2024-01-02", "2024-01-03"),
                   value = c(10.0, 20.0, 30.0), stringsAsFactors = FALSE)
  y <- data.frame(id = c("a", "b", "c"), date = c("2024-01-01", "2024-01-02", "2024-01-03"),
                   value = c(10.5, 20.0, 30.5), stringsAsFactors = FALSE)
  result <- compare_tables(x, y, key_cols = c("id", "date"))

  disc <- result$discrepancies
  expect_true("id" %in% names(disc))
  expect_true("date" %in% names(disc))
  expect_true("column" %in% names(disc))
  expect_true("value_x" %in% names(disc))
  expect_true("value_y" %in% names(disc))
  expect_true("abs_diff" %in% names(disc))
})

test_that("discrepancies use row_index in row-index mode", {
  x <- data.frame(value = c(10.0, 20.0, 30.0))
  y <- data.frame(value = c(10.5, 20.0, 30.5))
  result <- compare_tables(x, y)

  disc <- result$discrepancies
  expect_true("row_index" %in% names(disc))
  expect_false("id" %in% names(disc))
})

test_that("only_x_keys and only_y_keys data.frames are stored", {
  x <- data.frame(id = c(1L, 2L, 3L), value = c(10, 20, 30))
  y <- data.frame(id = c(2L, 3L, 4L), value = c(40, 50, 60))
  result <- compare_tables(x, y, key_cols = "id")

  expect_false(is.null(result$only_x_keys))
  expect_equal(nrow(result$only_x_keys), 1L)
  expect_equal(result$only_x_keys$id, 1L)

  expect_false(is.null(result$only_y_keys))
  expect_equal(nrow(result$only_y_keys), 1L)
  expect_equal(result$only_y_keys$id, 4L)
})

test_that("top_n truncates unmatched key data.frames", {
  x <- data.frame(id = 1:10, value = 1:10)
  y <- data.frame(id = 6:15, value = 6:15)
  result <- compare_tables(x, y, key_cols = "id", top_n = 3)

  # x has ids 1-5 unmatched, but top_n = 3
  expect_equal(nrow(result$only_x_keys), 3L)
  # y has ids 11-15 unmatched, but top_n = 3
  expect_equal(nrow(result$only_y_keys), 3L)
  # key_summary still has full counts
  expect_equal(result$key_summary$only_x, 5L)
  expect_equal(result$key_summary$only_y, 5L)
})

test_that("match_summary counts are correct with key overlap", {
  x <- data.frame(id = c(1L, 2L, 3L, 4L), value = c(10, 20, 30, 40))
  y <- data.frame(id = c(2L, 3L, 5L), value = c(25, 30, 50))
  result <- compare_tables(x, y, key_cols = "id")

  ms <- result$match_summary
  expect_equal(ms$only_x, 2L)    # ids 1, 4

  expect_equal(ms$only_y, 1L)    # id 5
  # ids 2,3 match; id=2 differs (20 vs 25), id=3 same (30 vs 30)
  expect_equal(ms$matched_no_disc, 1L)
  expect_equal(ms$matched_with_disc, 1L)
  expect_equal(ms$pct_no_disc, 0.5)
  expect_equal(ms$pct_with_disc, 0.5)
})

test_that("match_summary in row-index mode", {
  x <- data.frame(value = c(10.0, 20.0, 30.0, 40.0, 50.0))
  y <- data.frame(value = c(10.0, 20.0, 30.0))
  result <- compare_tables(x, y)

  ms <- result$match_summary
  expect_equal(ms$only_x, 2L)
  expect_equal(ms$only_y, 0L)
  expect_equal(ms$matched_no_disc, 3L)
  expect_equal(ms$matched_with_disc, 0L)
})

test_that("no discrepancies returns NULL discrepancies", {
  x <- data.frame(id = 1:3, value = c(10.0, 20.0, 30.0))
  y <- data.frame(id = 1:3, value = c(10.0, 20.0, 30.0))
  result <- compare_tables(x, y, key_cols = "id")

  expect_null(result$discrepancies)
  expect_equal(result$match_summary$matched_no_disc, 3L)
  expect_equal(result$match_summary$matched_with_disc, 0L)
})

test_that("match_summary works with no numeric columns", {
  x <- data.frame(id = c("a", "b", "c"), stringsAsFactors = FALSE)
  y <- data.frame(id = c("a", "b", "d"), stringsAsFactors = FALSE)
  result <- compare_tables(x, y)

  ms <- result$match_summary
  expect_equal(ms$only_x, 1L)
  expect_equal(ms$only_y, 1L)
  expect_equal(ms$matched_no_disc, 2L)
  expect_equal(ms$matched_with_disc, 0L)
})

test_that("print.compare_tbl shows new sections", {
  x <- data.frame(id = c(1L, 2L, 3L, 4L), value = c(10.0, 20.0, 30.0, 40.0))
  y <- data.frame(id = c(2L, 3L, 5L), value = c(25.0, 30.0, 50.0))
  result <- compare_tables(x, y, key_cols = "id", tol = 0.5)

  output <- capture.output(print(result), type = "message")
  combined <- paste(output, collapse = "\n")
  expect_true(grepl("Row matching", combined))
  expect_true(grepl("tol = 0.5", combined))
  expect_true(grepl("Unmatched keys", combined))
  expect_true(grepl("Top discrepancies", combined))
  expect_true(grepl(">tol", combined))
})

test_that("print.compare_tbl respects show_n", {
  x <- data.frame(id = 1:10, value = as.numeric(1:10))
  y <- data.frame(id = 1:10, value = as.numeric(1:10) + 1)
  result <- compare_tables(x, y, key_cols = "id")

  output <- capture.output(print(result, show_n = 2), type = "message")
  combined <- paste(output, collapse = "\n")
  expect_true(grepl("and 8 more", combined))
})

test_that("tol validation rejects invalid values", {
  x <- data.frame(id = 1:3, value = 1:3)
  y <- data.frame(id = 1:3, value = 1:3)
  expect_error(compare_tables(x, y, tol = -1), "non-negative")
  expect_error(compare_tables(x, y, tol = "abc"), "non-negative")
  expect_error(compare_tables(x, y, tol = c(0, 1)), "non-negative")
})

test_that("top_n validation rejects invalid values", {
  x <- data.frame(id = 1:3, value = 1:3)
  y <- data.frame(id = 1:3, value = 1:3)
  expect_error(compare_tables(x, y, top_n = 0), "positive")
  expect_error(compare_tables(x, y, top_n = -1), "positive")
  expect_error(compare_tables(x, y, top_n = "abc"), "positive")
})

test_that("NA-vs-value is treated as discrepancy with abs_diff = NA (keys mode)", {
  x <- data.frame(id = 1:3, value = c(10.0, NA, 30.0))
  y <- data.frame(id = 1:3, value = c(10.0, 20.0, 30.0))
  result <- compare_tables(x, y, key_cols = "id")

  # id=2: NA vs 20.0 should be a discrepancy

  expect_false(is.null(result$discrepancies))
  expect_equal(nrow(result$discrepancies), 1L)
  expect_equal(result$discrepancies$id, 2L)
  expect_true(is.na(result$discrepancies$abs_diff))
  expect_true(is.na(result$discrepancies$value_x))
  expect_equal(result$discrepancies$value_y, 20.0)

  # match_summary: 2 no-disc (id=1,3), 1 with-disc (id=2)
  expect_equal(result$match_summary$matched_no_disc, 2L)
  expect_equal(result$match_summary$matched_with_disc, 1L)
})

test_that("NA-vs-value is treated as discrepancy with abs_diff = NA (row-index mode)", {
  x <- data.frame(value = c(10.0, NA, 30.0))
  y <- data.frame(value = c(10.0, 20.0, 30.0))
  result <- compare_tables(x, y)

  expect_false(is.null(result$discrepancies))
  expect_equal(nrow(result$discrepancies), 1L)
  expect_equal(result$discrepancies$row_index, 2L)
  expect_true(is.na(result$discrepancies$abs_diff))
  expect_equal(result$match_summary$matched_with_disc, 1L)
})

test_that("both-NA is NOT treated as discrepancy", {
  x <- data.frame(id = 1:3, value = c(10.0, NA, 30.0))
  y <- data.frame(id = 1:3, value = c(10.0, NA, 30.0))
  result <- compare_tables(x, y, key_cols = "id")

  expect_null(result$discrepancies)
  expect_equal(result$match_summary$matched_no_disc, 3L)
  expect_equal(result$match_summary$matched_with_disc, 0L)
})

test_that("n_over_tol includes NA-vs-value pairs", {
  x <- data.frame(id = 1:4, value = c(10.0, NA, 30.0, 40.0))
  y <- data.frame(id = 1:4, value = c(10.5, 20.0, 30.0, 40.0))
  result <- compare_tables(x, y, key_cols = "id")

  # id=1 (diff=0.5 > eps): over tol; id=2 (NA vs 20): NA mismatch
  # n_over_tol should count both
  expect_equal(result$numeric_summary$n_over_tol, 2L)
})

test_that("NA discrepancies are sorted to the end", {
  x <- data.frame(id = 1:4, value = c(10.0, NA, 30.0, 40.0))
  y <- data.frame(id = 1:4, value = c(15.0, 20.0, 30.0, 42.0))
  result <- compare_tables(x, y, key_cols = "id")

  disc <- result$discrepancies
  # id=1 (diff=5), id=4 (diff=2) should come before id=2 (NA), id=3 matches
  expect_equal(nrow(disc), 3L)
  expect_false(is.na(disc$abs_diff[1]))  # largest finite diff first
  expect_false(is.na(disc$abs_diff[2]))  # second finite diff
  expect_true(is.na(disc$abs_diff[3]))   # NA at end
})

test_that("multiple numeric columns produce correct discrepancies", {
  x <- data.frame(id = 1:3, val_a = c(10.0, 20.0, 30.0), val_b = c(1.0, 2.0, 3.0))
  y <- data.frame(id = 1:3, val_a = c(10.5, 20.0, 30.5), val_b = c(1.0, 2.5, 3.0))
  result <- compare_tables(x, y, key_cols = "id")

  disc <- result$discrepancies
  # val_a: id=1 (0.5), id=3 (0.5); val_b: id=2 (0.5)
  expect_equal(nrow(disc), 3L)
  expect_true("val_a" %in% disc$column)
  expect_true("val_b" %in% disc$column)
  expect_equal(sum(disc$column == "val_a"), 2L)
  expect_equal(sum(disc$column == "val_b"), 1L)
})

test_that("top_n applies per-column with multiple numeric columns", {
  x <- data.frame(id = 1:5, val_a = as.numeric(1:5), val_b = as.numeric(1:5))
  y <- data.frame(id = 1:5, val_a = as.numeric(1:5) + 1, val_b = as.numeric(1:5) + 1)
  result <- compare_tables(x, y, key_cols = "id", top_n = 2)

  disc <- result$discrepancies
  # top_n = 2 per column, 2 columns => up to 4 rows
  expect_equal(sum(disc$column == "val_a"), 2L)
  expect_equal(sum(disc$column == "val_b"), 2L)
})

test_that("tol works correctly in row-index mode", {
  x <- data.frame(value = c(10.0, 20.0, 30.0, 40.0))
  y <- data.frame(value = c(10.1, 20.0, 30.5, 40.2))
  result <- compare_tables(x, y, tol = 0.15)

  # Only row 3 (diff=0.5) and row 4 (diff=0.2) exceed tol=0.15
  expect_equal(nrow(result$discrepancies), 2L)
  expect_true(all(result$discrepancies$abs_diff > 0.15))
  expect_equal(result$match_summary$matched_no_disc, 2L)
  expect_equal(result$match_summary$matched_with_disc, 2L)
  expect_equal(result$numeric_summary$n_over_tol, 2L)
})

test_that("only_x_keys and only_y_keys in row-index mode", {
  x <- data.frame(value = c(10.0, 20.0, 30.0, 40.0, 50.0))
  y <- data.frame(value = c(10.0, 20.0, 30.0))
  result <- compare_tables(x, y)

  expect_false(is.null(result$only_x_keys))
  expect_equal(nrow(result$only_x_keys), 2L)
  expect_equal(result$only_x_keys$row_index, c(4L, 5L))
  expect_null(result$only_y_keys)
})

test_that("print with no discrepancies omits Top discrepancies section", {
  x <- data.frame(id = 1:3, value = c(10.0, 20.0, 30.0))
  y <- data.frame(id = 1:3, value = c(10.0, 20.0, 30.0))
  result <- compare_tables(x, y, key_cols = "id")

  output <- capture.output(print(result), type = "message")
  combined <- paste(output, collapse = "\n")
  expect_false(grepl("Top discrepancies", combined))
  expect_true(grepl("Row matching", combined))
})

test_that("print section numbering is sequential even without match_summary", {
  x <- data.frame(value = c(10.0, 20.0, 30.0))
  y <- data.frame(value = c(10.0, 20.0, 30.0))
  result <- compare_tables(x, y)

  # No match_summary (all identical, row-index mode has match_summary)
  # but let's test a case with no match_summary: identical tables with no keys
  # Actually row-index mode now always has match_summary when num_cols > 0.
  # Test the no-numeric-no-key case:
  x2 <- data.frame(a = c(1L, 2L, 3L))
  y2 <- data.frame(a = c(1L, 2L, 3L))
  result2 <- compare_tables(x2, y2)

  output <- capture.output(print(result2), type = "message")
  combined <- paste(output, collapse = "\n")
  # Should have sections 1, 2, 3, 4 (row matching), 5 (numeric) — or skip 4 if no match_summary
  # With keys auto-detected (integer col "a"), match_summary exists
  expect_true(grepl("1\\. Row counts", combined))
  expect_true(grepl("2\\. Column names", combined))
  expect_true(grepl("3\\. Key columns", combined))
})

test_that("print.compare_tbl suppresses tol label at default eps", {
  x <- data.frame(id = 1:3, value = c(10.0, 20.0, 30.0))
  y <- data.frame(id = 1:3, value = c(10.5, 20.0, 30.5))
  result <- compare_tables(x, y, key_cols = "id")

  output <- capture.output(print(result), type = "message")
  combined <- paste(output, collapse = "\n")
  # Default eps should NOT show tol label
  expect_false(grepl("tol =", combined))
})

test_that("print.compare_tbl shows top_n cap in remaining message", {
  x <- data.frame(id = 1:10, value = 1:10)
  y <- data.frame(id = 6:15, value = 6:15)
  result <- compare_tables(x, y, key_cols = "id", top_n = 3)

  output <- capture.output(print(result, show_n = 2), type = "message")
  combined <- paste(output, collapse = "\n")
  # top_n = 3 < total unmatched (5), so should mention "stored"
  expect_true(grepl("3 stored", combined))
})

test_that("print.compare_tbl validates show_n", {
  x <- data.frame(id = 1:3, value = 1:3)
  y <- data.frame(id = 1:3, value = 1:3)
  result <- compare_tables(x, y, key_cols = "id")
  expect_error(print(result, show_n = -1), "non-negative")
  expect_error(print(result, show_n = "abc"), "non-negative")
})

test_that("zero-row tables are handled gracefully", {
  x <- data.frame(id = integer(0), value = numeric(0))
  y <- data.frame(id = integer(0), value = numeric(0))
  result <- compare_tables(x, y, key_cols = "id")

  expect_equal(result$nrow_x, 0L)
  expect_equal(result$nrow_y, 0L)
  expect_equal(result$key_summary$matches, 0L)
  expect_null(result$discrepancies)
  expect_null(result$numeric_summary)
})

test_that("print handles NA values in discrepancies display", {
  x <- data.frame(id = 1:3, value = c(10.0, NA, 30.0))
  y <- data.frame(id = 1:3, value = c(15.0, 20.0, 30.0))
  result <- compare_tables(x, y, key_cols = "id")

  output <- capture.output(print(result), type = "message")
  combined <- paste(output, collapse = "\n")
  expect_true(grepl("NA", combined))
  expect_true(grepl("Top discrepancies", combined))
})

# -- compare_cols / exclude_cols ----------------------------------------------

test_that("compare_cols selects only specified columns", {
  x <- data.frame(id = 1:3, a = c(1, 2, 3), b = c(4, 5, 6))
  y <- data.frame(id = 1:3, a = c(1, 2, 4), b = c(4, 5, 7))
  r <- compare_tables(x, y, key_cols = "id", compare_cols = "a")
  expect_equal(r$discrepancies$column, "a")
})

test_that("exclude_cols removes specified columns from comparison", {
  x <- data.frame(id = 1:3, a = c(1, 2, 3), b = c(4, 5, 6))
  y <- data.frame(id = 1:3, a = c(1, 2, 4), b = c(4, 5, 7))
  r <- compare_tables(x, y, key_cols = "id", exclude_cols = "a")
  expect_equal(r$discrepancies$column, "b")
})

test_that("compare_cols and exclude_cols are mutually exclusive", {
  x <- data.frame(id = 1:3, a = 1:3)
  y <- data.frame(id = 1:3, a = 1:3)
  expect_error(
    compare_tables(x, y, compare_cols = "a", exclude_cols = "a"),
    "cannot both be specified"
  )
})

test_that("compare_cols errors on unknown column names", {
  x <- data.frame(id = 1:3, a = 1:3)
  y <- data.frame(id = 1:3, a = 1:3)
  expect_error(
    compare_tables(x, y, key_cols = "id", compare_cols = "nonexistent"),
    "Not found"
  )
})

test_that("exclude_cols warns on nonexistent columns", {
  x <- data.frame(id = 1:3, a = 1:3)
  y <- data.frame(id = 1:3, a = 1:3)
  expect_warning(
    compare_tables(x, y, key_cols = "id", exclude_cols = "nonexistent"),
    "not found among common non-key columns"
  )
})

test_that("compare_cols silently excludes key columns", {
  x <- data.frame(id = 1:3, a = c(1, 2, 3))
  y <- data.frame(id = 1:3, a = c(1, 2, 4))
  # "id" is a key so asking for it in compare_cols is a non-key column error
  expect_error(
    compare_tables(x, y, key_cols = "id", compare_cols = c("id", "a")),
    "Not found"
  )
})

# -- Categorical discrepancy detection ---------------------------------------

test_that("character column discrepancies detected in keys mode", {
  x <- data.frame(id = 1:4, cat = c("a", "b", "c", "d"), stringsAsFactors = FALSE)
  y <- data.frame(id = 1:4, cat = c("a", "x", "c", "z"), stringsAsFactors = FALSE)
  r <- compare_tables(x, y, key_cols = "id")

  expect_false(is.null(r$categorical_summary))
  expect_equal(r$categorical_summary$column, "cat")
  expect_equal(r$categorical_summary$n_compared, 4L)
  expect_equal(r$categorical_summary$n_mismatched, 2L)
  expect_equal(r$categorical_summary$pct_mismatched, 0.5)
  expect_equal(r$categorical_summary$n_na_mismatch, 0L)

  expect_false(is.null(r$categorical_discrepancies))
  expect_equal(nrow(r$categorical_discrepancies), 2L)
  expect_true(all(c("id", "column", "value_x", "value_y") %in% names(r$categorical_discrepancies)))
})

test_that("character column discrepancies detected in row-index mode", {
  x <- data.frame(val = c(1, 2), cat = c("a", "b"), stringsAsFactors = FALSE)
  y <- data.frame(val = c(1, 3), cat = c("a", "x"), stringsAsFactors = FALSE)
  r <- compare_tables(x, y, key_cols = character(0))

  expect_false(is.null(r$categorical_discrepancies))
  expect_equal(nrow(r$categorical_discrepancies), 1L)
  expect_equal(r$categorical_discrepancies$row_index, 2L)
  expect_equal(r$categorical_discrepancies$value_x, "b")
  expect_equal(r$categorical_discrepancies$value_y, "x")
})

test_that("factor columns compared as character values", {
  x <- data.frame(id = 1:3, cat = factor(c("a", "b", "c")))
  y <- data.frame(id = 1:3, cat = factor(c("a", "x", "c")))
  r <- compare_tables(x, y, key_cols = "id")

  expect_false(is.null(r$categorical_discrepancies))
  expect_equal(nrow(r$categorical_discrepancies), 1L)
  expect_equal(r$categorical_discrepancies$value_x, "b")
  expect_equal(r$categorical_discrepancies$value_y, "x")
})

test_that("logical column discrepancies detected", {
  x <- data.frame(id = 1:3, flag = c(TRUE, FALSE, TRUE))
  y <- data.frame(id = 1:3, flag = c(TRUE, TRUE, TRUE))
  r <- compare_tables(x, y, key_cols = "id")

  expect_equal(r$categorical_summary$n_mismatched, 1L)
  expect_equal(nrow(r$categorical_discrepancies), 1L)
})

test_that("Date column discrepancies detected", {
  x <- data.frame(id = 1:3, dt = as.Date(c("2024-01-01", "2024-02-01", "2024-03-01")))
  y <- data.frame(id = 1:3, dt = as.Date(c("2024-01-01", "2024-02-15", "2024-03-01")))
  r <- compare_tables(x, y, key_cols = "id")

  expect_equal(r$categorical_summary$n_mismatched, 1L)
  expect_equal(nrow(r$categorical_discrepancies), 1L)
})

test_that("NA-vs-value is categorical discrepancy; both-NA is not", {
  x <- data.frame(id = 1:4, cat = c("a", NA, "c", NA), stringsAsFactors = FALSE)
  y <- data.frame(id = 1:4, cat = c("a", "b", NA, NA), stringsAsFactors = FALSE)
  r <- compare_tables(x, y, key_cols = "id")

  expect_equal(r$categorical_summary$n_mismatched, 2L)
  expect_equal(r$categorical_summary$n_na_mismatch, 2L)
  expect_equal(nrow(r$categorical_discrepancies), 2L)
})

test_that("top_n applies per-column for categorical discrepancies", {
  x <- data.frame(id = 1:5,
                   a = c("a", "b", "c", "d", "e"),
                   b = c("x", "y", "z", "w", "v"),
                   stringsAsFactors = FALSE)
  y <- data.frame(id = 1:5,
                   a = c("A", "B", "C", "D", "E"),
                   b = c("X", "Y", "Z", "W", "V"),
                   stringsAsFactors = FALSE)
  r <- compare_tables(x, y, key_cols = "id", top_n = 2)

  # 2 per column = 4 total stored
  expect_equal(nrow(r$categorical_discrepancies), 4L)
  expect_equal(sum(r$categorical_discrepancies$column == "a"), 2L)
  expect_equal(sum(r$categorical_discrepancies$column == "b"), 2L)
})

test_that("match_summary counts rows with either numeric or categorical discrepancies", {
  x <- data.frame(id = 1:4, val = c(1, 2, 3, 4),
                   cat = c("a", "b", "c", "d"), stringsAsFactors = FALSE)
  y <- data.frame(id = 1:4, val = c(1, 2.5, 3, 4),
                   cat = c("a", "b", "x", "d"), stringsAsFactors = FALSE)
  r <- compare_tables(x, y, key_cols = "id")

  # Row 2: numeric disc only, Row 3: categorical disc only
  expect_equal(r$match_summary$matched_with_disc, 2L)
  expect_equal(r$match_summary$matched_no_disc, 2L)
})

test_that("type-mismatched columns excluded from categorical comparison", {
  x <- data.frame(id = 1:3, cat = c("a", "b", "c"), stringsAsFactors = FALSE)
  y <- data.frame(id = 1:3, cat = c(1L, 2L, 3L))
  r <- compare_tables(x, y, key_cols = "id")

  expect_null(r$categorical_summary)
  expect_null(r$categorical_discrepancies)
  expect_false(is.null(r$type_mismatches))
})

# -- pct_diff -----------------------------------------------------------------

test_that("pct_diff column present in numeric discrepancies", {
  x <- data.frame(id = 1:3, value = c(10, 20, 30))
  y <- data.frame(id = 1:3, value = c(10, 25, 30))
  r <- compare_tables(x, y, key_cols = "id")

  expect_true("pct_diff" %in% names(r$discrepancies))
  # 5/25 = 0.2
  expect_equal(r$discrepancies$pct_diff, 0.2)
})

test_that("pct_diff handles both-zero case", {
  x <- data.frame(id = 1:2, value = c(0, 10))
  y <- data.frame(id = 1:2, value = c(0, 15))
  r <- compare_tables(x, y, key_cols = "id")

  # Only row 2 has a discrepancy (both-zero diff = 0, not > tol)
  expect_equal(nrow(r$discrepancies), 1L)
  # 5/15 = 0.333...
  expect_equal(r$discrepancies$pct_diff, 5 / 15, tolerance = 1e-10)
})

test_that("pct_diff handles one-zero case", {
  x <- data.frame(id = 1L, value = 0)
  y <- data.frame(id = 1L, value = 5)
  r <- compare_tables(x, y, key_cols = "id")

  # 5/max(0,5) = 1.0
  expect_equal(r$discrepancies$pct_diff, 1.0)
})

test_that("pct_diff is NA when value is NA", {
  x <- data.frame(id = 1L, value = NA_real_)
  y <- data.frame(id = 1L, value = 5)
  r <- compare_tables(x, y, key_cols = "id")

  expect_true(is.na(r$discrepancies$pct_diff))
})

# -- total_discrepancies ------------------------------------------------------

test_that("total_discrepancies counts numeric discrepancies only", {
  x <- data.frame(id = 1:3, value = c(10, 20, 30))
  y <- data.frame(id = 1:3, value = c(10, 25, 35))
  r <- compare_tables(x, y, key_cols = "id")

  expect_equal(r$total_discrepancies, 2L)
})

test_that("total_discrepancies counts both numeric and categorical", {
  x <- data.frame(id = 1:3, val = c(1, 2, 3),
                   cat = c("a", "b", "c"), stringsAsFactors = FALSE)
  y <- data.frame(id = 1:3, val = c(1, 2.5, 3),
                   cat = c("a", "x", "c"), stringsAsFactors = FALSE)
  r <- compare_tables(x, y, key_cols = "id")

  # 1 numeric + 1 categorical = 2

  expect_equal(r$total_discrepancies, 2L)
})

test_that("total_discrepancies is not limited by top_n", {
  x <- data.frame(id = 1:5, val = c(1, 2, 3, 4, 5))
  y <- data.frame(id = 1:5, val = c(2, 3, 4, 5, 6))
  r <- compare_tables(x, y, key_cols = "id", top_n = 2)

  # All 5 rows differ but only 2 stored
  expect_equal(nrow(r$discrepancies), 2L)
  expect_equal(r$total_discrepancies, 5L)
})

# -- as.data.frame.compare_tbl -----------------------------------------------

test_that("as.data.frame returns correct columns for mixed discrepancies", {
  x <- data.frame(id = 1:3, val = c(1, 2, 3),
                   cat = c("a", "b", "c"), stringsAsFactors = FALSE)
  y <- data.frame(id = 1:3, val = c(1, 2.5, 3),
                   cat = c("a", "x", "c"), stringsAsFactors = FALSE)
  r <- compare_tables(x, y, key_cols = "id")
  df <- as.data.frame(r)

  expect_s3_class(df, "data.frame")
  expect_true(all(c("id", "column", "type", "value_x", "value_y",
                     "abs_diff", "pct_diff") %in% names(df)))
  expect_equal(nrow(df), 2L)
  expect_equal(sum(df$type == "numeric"), 1L)
  expect_equal(sum(df$type == "categorical"), 1L)
})

test_that("as.data.frame works with numeric-only discrepancies", {
  x <- data.frame(id = 1:3, val = c(1, 2, 3))
  y <- data.frame(id = 1:3, val = c(1, 2.5, 3))
  r <- compare_tables(x, y, key_cols = "id")
  df <- as.data.frame(r)

  expect_equal(nrow(df), 1L)
  expect_equal(df$type, "numeric")
})

test_that("as.data.frame works with categorical-only discrepancies", {
  x <- data.frame(id = 1:3, cat = c("a", "b", "c"), stringsAsFactors = FALSE)
  y <- data.frame(id = 1:3, cat = c("a", "x", "c"), stringsAsFactors = FALSE)
  r <- compare_tables(x, y, key_cols = "id")
  df <- as.data.frame(r)

  expect_equal(nrow(df), 1L)
  expect_equal(df$type, "categorical")
  expect_true(is.na(df$abs_diff))
  expect_true(is.na(df$pct_diff))
})

test_that("as.data.frame returns 0-row data.frame with no discrepancies", {
  x <- data.frame(id = 1:3, val = c(1, 2, 3))
  y <- data.frame(id = 1:3, val = c(1, 2, 3))
  r <- compare_tables(x, y, key_cols = "id")
  df <- as.data.frame(r)

  expect_equal(nrow(df), 0L)
  expect_true("column" %in% names(df))
  expect_true("type" %in% names(df))
})

test_that("as.data.frame converts numeric values to character", {
  x <- data.frame(id = 1:2, val = c(1, 2))
  y <- data.frame(id = 1:2, val = c(1, 3))
  r <- compare_tables(x, y, key_cols = "id")
  df <- as.data.frame(r)

  expect_type(df$value_x, "character")
  expect_type(df$value_y, "character")
})

# -- Print method updates ----------------------------------------------------

test_that("print shows categorical discrepancies section", {
  x <- data.frame(id = 1:3, cat = c("a", "b", "c"), stringsAsFactors = FALSE)
  y <- data.frame(id = 1:3, cat = c("a", "x", "c"), stringsAsFactors = FALSE)
  r <- compare_tables(x, y, key_cols = "id")

  output <- capture.output(print(r), type = "message")
  combined <- paste(output, collapse = "\n")
  expect_true(grepl("Categorical discrepancies", combined))
  expect_true(grepl("Mismatched", combined))
})

test_that("print shows pct_diff column in numeric discrepancies", {
  x <- data.frame(id = 1:3, value = c(10, 20, 30))
  y <- data.frame(id = 1:3, value = c(10, 25, 30))
  r <- compare_tables(x, y, key_cols = "id")

  output <- capture.output(print(r), type = "message")
  combined <- paste(output, collapse = "\n")
  expect_true(grepl("pct_diff", combined))
})

test_that("print shows total cell discrepancies line", {
  x <- data.frame(id = 1:3, val = c(1, 2, 3),
                   cat = c("a", "b", "c"), stringsAsFactors = FALSE)
  y <- data.frame(id = 1:3, val = c(1, 2.5, 3),
                   cat = c("a", "x", "c"), stringsAsFactors = FALSE)
  r <- compare_tables(x, y, key_cols = "id")

  output <- capture.output(print(r), type = "message")
  combined <- paste(output, collapse = "\n")
  expect_true(grepl("Total cell discrepancies", combined))
  expect_true(grepl("numeric", combined))
  expect_true(grepl("categorical", combined))
})

test_that("print handles show_n for categorical discrepancies", {
  x <- data.frame(id = 1:5, cat = c("a", "b", "c", "d", "e"), stringsAsFactors = FALSE)
  y <- data.frame(id = 1:5, cat = c("A", "B", "C", "D", "E"), stringsAsFactors = FALSE)
  r <- compare_tables(x, y, key_cols = "id")

  output <- capture.output(print(r, show_n = 2L), type = "message")
  combined <- paste(output, collapse = "\n")
  expect_true(grepl("and 3 more", combined))
})

# --- key validation: type-equality and primary-key checks ---

test_that("compare_tables aborts when user key_cols have mismatched classes", {
  x <- data.frame(id = 1:3, v = 1:3)
  y <- data.frame(id = c("1", "2", "3"), v = 1:3, stringsAsFactors = FALSE)

  expect_error(
    compare_tables(x, y, key_cols = "id"),
    "Key column id has different classes"
  )
  # Every pair of types but integer and double, whichever table has which.
  others <- list(factor(1:3), as.Date("2027-01-01") + 0:2, c(TRUE, FALSE, NA))
  for (id in others) {
    z <- data.frame(id = id, v = 1:3)
    expect_error(compare_tables(x, z, key_cols = "id"), "different classes")
    expect_error(compare_tables(z, x, key_cols = "id"), "different classes")
  }
})

test_that("compare_tables names every key with mismatched classes, and no other", {
  x <- data.frame(id = 1:2, day = c("a", "b"), code = 1:2, v = 1:2)
  y <- data.frame(id = c(1, 2), day = 1:2, code = c("a", "b"), v = 1:2)

  expect_error(
    compare_tables(x, y, key_cols = c("id", "day", "code")),
    "Key columns day and code have different classes"
  )
})

test_that("compare_tables matches integer and double keys by value", {
  x <- data.frame(id = c(1:4, 4L, NA), v = c(10, 20, 30, 40, 41, 50))
  y <- data.frame(id = c(5.5, 4, 3, 2, NA), v = c(55, 40, 31, 20, 50))
  x_double <- transform(x, id = as.double(id))
  # The same comparison, but for the names of the tables and the types.
  same <- function(a, b) {
    a[c("name_x", "name_y", "type_mismatches")] <- NULL
    b[c("name_x", "name_y", "type_mismatches")] <- NULL
    expect_identical(a, b)
  }

  suppressWarnings({
    mixed <- compare_tables(x, y, key_cols = "id")
    plain <- compare_tables(x_double, y, key_cols = "id")
    mixed_back <- compare_tables(y, x, key_cols = "id")
    plain_back <- compare_tables(y, x_double, key_cols = "id")
  })
  same(mixed, plain)
  same(mixed_back, plain_back)
  expect_equal(mixed$key_summary$matches, 4L)
  expect_equal(mixed$only_x_keys$id, 1)
  expect_equal(mixed$only_y_keys$id, 5.5)
  # The difference in type is still reported.
  expect_equal(mixed$type_mismatches$column, "id")
  expect_null(plain$type_mismatches)
})

test_that("compare_tables key_summary reports PK status (positive case)", {
  x <- data.frame(id = 1:3, v = c(1.0, 2.0, 3.0))
  y <- data.frame(id = 1:3, v = c(1.0, 2.0, 3.5))
  r <- compare_tables(x, y, key_cols = "id")

  expect_true(r$key_summary$is_pk_x)
  expect_true(r$key_summary$is_pk_y)
  expect_equal(r$key_summary$n_dup_combos_x, 0L)
  expect_equal(r$key_summary$n_dup_combos_y, 0L)
  expect_false(r$key_summary$has_na_keys_x)
  expect_false(r$key_summary$has_na_keys_y)
})

test_that("compare_tables key_summary reports PK status (duplicates and NAs)", {
  x <- data.frame(id = c(1L, 1L, 2L), v = c(10.0, 20.0, 30.0))
  y <- data.frame(id = c(1L, NA, 3L), v = c(10.0, 20.0, 30.0))

  suppressWarnings(r <- compare_tables(x, y, key_cols = "id"))

  expect_false(r$key_summary$is_pk_x)
  expect_false(r$key_summary$is_pk_y)
  expect_equal(r$key_summary$n_dup_combos_x, 1L)
  expect_true(r$key_summary$has_na_keys_y)
})

test_that("compare_tables on_non_unique='stop' aborts on duplicate keys", {
  x <- data.frame(id = c(1L, 1L, 2L), v = c(10.0, 20.0, 30.0))
  y <- data.frame(id = c(1L, 2L), v = c(10.0, 30.0))

  expect_error(
    compare_tables(x, y, key_cols = "id", on_non_unique = "stop"),
    "primary key"
  )
})

test_that("compare_tables on_non_unique='stop' aborts on NA in key column", {
  x <- data.frame(id = c(1L, 2L, NA), v = c(10.0, 20.0, 30.0))
  y <- data.frame(id = c(1L, 2L, 3L), v = c(10.0, 20.0, 30.0))

  expect_error(
    compare_tables(x, y, key_cols = "id", on_non_unique = "stop"),
    "primary key"
  )
})

test_that("compare_tables on_non_unique invalid value errors", {
  x <- data.frame(id = 1:3, v = 1:3)
  y <- data.frame(id = 1:3, v = 1:3)

  expect_error(compare_tables(x, y, key_cols = "id", on_non_unique = "bogus"))
})

test_that("print.compare_tbl shows PK status lines", {
  x <- data.frame(id = c(1L, 1L, 2L), v = c(10.0, 20.0, 30.0))
  y <- data.frame(id = c(1L, 2L), v = c(10.0, 30.0))

  suppressWarnings(r <- compare_tables(x, y, key_cols = "id"))
  output <- capture.output(print(r), type = "message")
  combined <- paste(output, collapse = "\n")
  expect_true(grepl("Primary key in", combined))
  expect_true(grepl("duplicate combo", combined))
})

test_that("print.compare_tbl handles all-NA categorical column without warning", {
  x <- data.frame(id = 1:3, note = NA_character_, stringsAsFactors = FALSE)
  y <- data.frame(id = 1:3, note = NA_character_, stringsAsFactors = FALSE)
  r <- compare_tables(x, y, key_cols = "id")

  expect_no_warning(capture.output(print(r), type = "message"))
})

test_that("comparison aligns suffixed columns by row identity", {
  x <- data.frame(id = 1:3, amount = 11:13, amount.x = 41:43,
                  amount.y = 21:23, tag = letters[1:3], tag.x = letters[4:6])
  y <- x[c(3, 1, 2), ]
  expect_equal(compare_tables(x, y, "id")$total_discrepancies, 0L)
  y$amount[1] <- 2L
  y$tag.x[2] <- "new"
  r <- compare_tables(x, y, "id")
  expect_equal(r$total_discrepancies, 2L)
  expect_equal(r$discrepancies$column, "amount")
  expect_equal(r$discrepancies$id, 3L)
  expect_equal(r$categorical_discrepancies$column, "tag.x")
  expect_equal(r$categorical_discrepancies$id, 1L)
  expect_equal(compare_tables(x, x, "amount.x")$total_discrepancies, 0L)
})

test_that("discrepancies retain keys that collide with result and index names", {
  x <- data.frame(type = "A", type.1 = "B", column = "C", .row_x = 1L,
                  .row_y = 2L, abs_diff = 3L, value_x = "D", value_y = "E",
                  pct_diff = 4L, num = 10, tag = "old")
  keys <- names(x)[1:9]
  y <- transform(x, num = 12, tag = "new")
  result <- compare_tables(x, y, keys)
  out <- as.data.frame(result)
  expect_identical(anyDuplicated(names(out)), 0L)
  expect_identical(out$type, c("numeric", "categorical"))
  expect_identical(out$column, c("num", "tag"))
  expect_identical(out$value_x, c("10", "old"))
  expect_equal(out$abs_diff, c(2, NA))
  expect_identical(out$type.2, c("A", "A"))
  expect_identical(out$type.1, c("B", "B"))
  for (i in seq_along(keys)) expect_identical(out[[i]], rep(x[[i]], 2L))
  expect_identical(names(as.data.frame(compare_tables(x, x, keys))), names(out))
})

test_that("duplicate input names are rejected before comparison", {
  x <- data.frame(id = 1:2, a = 1:2, a = 3:4, check.names = FALSE)
  expect_error(compare_tables(x, x, "id"), "unique")
  expect_error(compare_tables(x[1:2], x, "id"), "unique")
})

test_that("comparison counts repeated keys globally, even when the key is n", {
  x <- data.frame(n = c(1L, 1L, 2L), g = letters[1:3], a = 1:3)
  y <- x[c(1, 3), ]
  gx <- dplyr::group_by(x, g)
  expect_warning(r <- compare_tables(gx, y, "n"), "1 duplicate key combination")
  expect_equal(r$key_summary$n_dup_combos_x, 1L)
  expect_false(r$key_summary$is_pk_x)
  expect_equal(r$rows_matched, 3L)
  expect_equal(r$total_discrepancies, 2L)
  expect_error(compare_tables(y, gx, "n", on_non_unique = "stop"), "primary key")
})

test_that("empty tidy discrepancies preserve the key schema and classes", {
  x <- data.frame(id = factor(c("one", "two")), date = as.Date("2026-01-01") + 1:2,
                  amount = 1:2)
  for (d in list(x, x[0, ], x[1:2])) {
    out <- as.data.frame(compare_tables(d, d, c("id", "date")))
    expect_identical(out[1:2], x[0, 1:2])
  }
  out <- as.data.frame(compare_tables(x, x, character()))
  expect_identical(out$row_index, integer())
})

test_that("alignment slices matrix values by row and retains the changed key", {
  x <- data.frame(id = 11:12, m = I(matrix(1:4, nrow = 2)))
  y <- x
  y$m[2, 2] <- 20L
  positional <- compare_tables(x, y, character())
  expect_identical(positional$discrepancies$row_index, 2L)
  keyed <- compare_tables(x, y[2:1, ], "id")
  expect_identical(keyed$discrepancies$id, 12L)
  expect_equal(keyed$discrepancies$abs_diff, 16)
  expect_identical(keyed$match_summary$matched_with_disc, 1L)
})

test_that("unsupported column shapes cannot be flattened into unrelated rows", {
  x <- data.frame(id = 1:2, m = I(matrix(1:4, 2)))
  y <- data.frame(id = 1:2, m = I(matrix(1:6, 2)))
  expect_error(compare_tables(x, y, "id"), "equal width")
  expect_error(compare_tables(x, x, "m"), "without dimensions")
  expect_equal(compare_tables(x, x)$key_summary$keys, "id")
  for (shape in list(array(1:8, c(2, 2, 2)), data.frame(a = 1:2))) {
    x$m <- shape
    expect_error(compare_tables(x, x, "id"), "exclude_cols")
    expect_error(compare_tables(x, x, character()), "exclude_cols")
    expect_no_error(compare_tables(x, x, "id", exclude_cols = "m"))
  }
})

test_that("large integer changes are counted in both comparison modes", {
  x <- data.frame(id = 1L, v = -2000000000L)
  y <- data.frame(id = 1L, v = 2000000000L)
  for (keys in list("id", character())) {
    expect_no_warning(r <- compare_tables(x, y, keys))
    expect_equal(r$total_discrepancies, 1L)
    expect_equal(r$match_summary$matched_with_disc, 1L)
    expect_equal(r$discrepancies$abs_diff, 4e9)
    expect_equal(r$discrepancies$pct_diff, 2)
    expect_identical(r$discrepancies$value_x, x$v)
  }
  a <- data.frame(v = c(Inf, -Inf, Inf, NA, 2))
  b <- data.frame(v = c(Inf, -Inf, -Inf, 1, NA))
  expect_equal(compare_tables(a, b)$total_discrepancies, 3L)
})

test_that("POSIXct differences use instants, independent of displayed time zones", {
  t <- as.POSIXct("2025-03-14 08:00:00", tz = "UTC")
  x <- data.frame(id = 1:5, when = t + c(0, 0, 0, NA, NA))
  y <- data.frame(id = 1:5, when = t + c(0, 14400, 0.0000005, NA, 1))
  attr(y$when, "tzone") <- "America/New_York"
  for (keys in list("id", character())) {
    expect_no_warning(r <- compare_tables(x, y, keys))
    expect_equal(r$total_discrepancies, 3L)
    expect_equal(r$categorical_summary$n_na_mismatch, 1L)
    d <- r$categorical_discrepancies
    expect_equal(d[[1]], c(2L, 3L, 5L))
    expect_true(all(d$value_x[1:2] != d$value_y[1:2]))
    expect_true(is.na(d$value_x[3]))
  }
})

test_that("NaN timestamps remain missing and cannot poison discrepancy counts", {
  x <- data.frame(id = 1:3, when = as.POSIXct(c(NaN, NA, 1e30), origin = "1970-01-01", tz = "UTC"))
  y <- data.frame(id = 1:3, when = as.POSIXct(c(1, NaN, 0), origin = "1970-01-01", tz = "UTC"))
  r <- compare_tables(x, y, "id")
  expect_equal(r$total_discrepancies, 2L)
  expect_identical(r$categorical_discrepancies$id, c(1L, 3L))
  expect_identical(r$categorical_summary$n_na_mismatch, 1L)
  expect_no_error(capture.output(print(r), type = "message"))
})

test_that("printed keys distinguish literal markers and repeated local times", {
  when <- as.POSIXct("2025-11-02 05:30:00", tz = "UTC") + c(0, 3600, 7200)
  attr(when, "tzone") <- "America/New_York"
  x <- data.frame(k = c(NA, "<NA>", "new\nline"), when = when, v = 1:3)
  y <- x[0, ]
  expect_warning(r <- compare_tables(x, y, c("k", "when")), "NA in key")
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path), add = TRUE)
  print(r, file = path)
  out <- readLines(path, encoding = "UTF-8")
  expect_true(any(grepl("^ +<NA> +2025-11-02 05:30:00", out)))
  expect_true(any(grepl('^ +"<NA>" +2025-11-02 06:30:00', out)))
  expect_true(any(grepl('"new\\nline"', out, fixed = TRUE)))
})

test_that("unmatched keys use labels, dates and an aligned missing marker", {
  a <- data.frame(k = c(NA_character_, "NA", "x"), site = factor(c("east", "west", NA)),
                  day = as.Date("2024-03-01") + 0:2, v = 1:3)
  b <- a[0, ]
  for (reverse in c(FALSE, TRUE)) {
    x <- if (reverse) b else a
    y <- if (reverse) a else b
    expect_warning(r <- compare_tables(x, y, c("k", "site", "day")), "NA in key")
    original <- serialize(r, NULL)
    expect_no_warning(out <- capture.output(print(r), type = "message"))
    i <- grep(if (reverse) "Unmatched keys in y" else "Unmatched keys in x", out)
    expect_length(i, 1L)
    expect_match(out[i + 3L], "<NA>  east  2024-03-01")
    expect_match(out[i + 4L], "NA    west  2024-03-02")
    expect_match(out[i + 5L], "x     <NA>  2024-03-03")
    expect_identical(serialize(r, NULL), original)
  }
})

test_that("matched discrepancies print factor and date keys and all-NA columns", {
  x <- data.frame(f = factor(c("alpha", NA)), day = as.Date("2024-05-10") + 0:1,
                  key = NA_integer_, a = 1:2, b = letters[1:2])
  y <- transform(x, a = a + 1L, b = toupper(b))
  expect_warning(r <- compare_tables(x, y, c("f", "day", "key")), "NA in key")
  out <- capture.output(print(r), type = "message")
  expect_equal(sum(grepl("alpha  2024-05-10  <NA>", out)), 2L)
  expect_equal(sum(grepl("<NA>   2024-05-11  <NA>", out)), 2L)
})

test_that("comparison reports write all sections as plain UTF-8 and append on request", {
  x <- data.frame(id = 1:8, score = 1:8, tag = letters[1:8], changed = 1:8)
  y <- data.frame(id = 2:9, score = 21:28, tag = c(rep("caf\u00e9", 7), "z"),
                  changed = letters[1:8])
  r <- compare_tables(x, y, "id")
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path), add = TRUE)
  old <- options(cli.num_colors = 256L)
  on.exit(options(old), add = TRUE)
  expect_silent(result <- withVisible(print(r, file = path, show_n = Inf)))
  expect_false(result$visible)
  expect_identical(result$value, r)
  report <- readLines(path, encoding = "UTF-8")
  expect_false(any(grepl("\033", report, fixed = TRUE)))
  expect_true(any(grepl("changed +integer +character", report)))
  expect_equal(sum(grepl("Unmatched keys in", report)), 2L)
  expect_equal(sum(grepl("caf\u00e9", report)), 7L)
  expect_true(any(grepl("pct_diff", report)))
  console <- capture.output(print(r, show_n = Inf), type = "message")
  expect_equal(report, cli::ansi_strip(console))
  print(r, file = path, append = TRUE, show_n = Inf)
  expect_equal(readLines(path, encoding = "UTF-8"), c(report, report))
  print(r, file = path, show_n = 2L)
  short <- readLines(path, encoding = "UTF-8")
  expect_equal(sum(grepl("caf\u00e9", short)), 2L)
  expect_equal(sum(grepl("and 5 more", short)), 2L)
})

test_that("show_n respects stored limits and validates file arguments before writing", {
  x <- data.frame(id = 1:8, value = 1:8)
  r <- compare_tables(x, transform(x, value = value + 1L), "id", top_n = 3L)
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path), add = TRUE)
  for (bad in list("", NA_character_, c("a", "b"), FALSE, tempdir())) {
    expect_error(print(r, file = bad), "file")
  }
  expect_error(print(r, file = path, append = NA), "append")
  for (bad in c(1.5, -Inf, NaN)) {
    expect_error(print(r, file = path, show_n = bad), "show_n")
  }
  expect_false(file.exists(path))
  print(r, file = path, show_n = Inf)
  rows <- readLines(path, encoding = "UTF-8")
  expect_equal(sum(grepl("^[ ]+[0-9]+ +value ", rows)), 3L)
  expect_true(any(grepl("and 5 more (3 stored)", rows, fixed = TRUE)))
  expect_no_error(print(r, file = path, show_n = 0L))
})

test_that("printed storage limits account for each changed column", {
  x <- data.frame(id = 1:4, a = 1:4, b = 1:4, f = "old", g = "old")
  y <- transform(x, a = -a, b = -b, f = "new", g = "new")
  r <- compare_tables(x, y, "id", top_n = 2L)
  out <- capture.output(print(r, show_n = Inf), type = "message")
  expect_equal(sum(grepl("and 4 more (4 stored)", out, fixed = TRUE)), 2L)
})

test_that("a bare comparison prints once and writes the same report once", {
  x <- data.frame(id = 1:8, site = factor(c(NA, rep("east", 7))),
                  amount = 1:8, status = "old")
  y <- data.frame(id = 2:9, site = factor(c(rep("east", 7), NA)),
                  amount = 21:28, status = "caf\u00e9")
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path), add = TRUE)
  old <- options(cli.num_colors = 256L)
  on.exit(options(old), add = TRUE)
  # capture.output auto-prints visible values, like a top-level console call.
  expect_warning(console <- capture.output(
    compare_tables(x, y, c("id", "site"), file = path, append = TRUE, show_n = 2L),
    type = "message"
  ), "NA in key")
  report <- readLines(path, encoding = "UTF-8")
  expect_identical(report, cli::ansi_strip(console))
  expect_false(any(grepl("\033", report, fixed = TRUE)))
  expect_equal(sum(grepl("<NA>", report, fixed = TRUE)), 2L)
  expect_equal(sum(grepl("Table Comparison", report)), 1L)
  expect_equal(sum(grepl("caf\u00e9", report)), 2L)
  expect_equal(sum(grepl("and 5 more", report)), 2L)
})

test_that("assigning a comparison writes silently and reprinting leaves the file alone", {
  x <- data.frame(id = 1:8, status = "old")
  y <- data.frame(id = 1:8, status = "new")
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path), add = TRUE)
  writeLines("previous report", path)
  expect_silent(result <- compare_tables(x, y, "id", file = path, show_n = 2L))
  expect_s3_class(result, "compare_tbl")
  expect_equal(nrow(as.data.frame(result)), 8L)
  report <- readLines(path, encoding = "UTF-8")
  expect_false("previous report" %in% report)
  expect_equal(sum(grepl("new", report)), 2L)
  expect_silent(again <- compare_tables(x, y, "id", file = path,
                                        append = TRUE, show_n = 2L))
  expect_identical(result, again)
  expect_identical(cli::ansi_strip(capture.output(print(result), type = "message")),
                   report)
  all_rows <- capture.output(print(result, show_n = Inf), type = "message")
  expect_equal(sum(grepl("new", all_rows)), 8L)
  expect_identical(readLines(path, encoding = "UTF-8"), c(report, report))
})

test_that("show_n controls automatic printing independently of storage", {
  x <- data.frame(id = 1:9, status = "old")
  y <- data.frame(id = 1:9, status = "new")
  for (n in c(0, 1, Inf)) {
    out <- capture.output(
      compare_tables(x, y, "id", top_n = 4L, show_n = n), type = "message"
    )
    expect_equal(sum(grepl("new", out)), min(n, 4L))
  }
  result <- compare_tables(x, y, "id")
  expect_equal(sum(grepl("new", capture.output(print(result), type = "message"))), 5L)
})

test_that("invalid report options and failed comparisons leave an existing file intact", {
  x <- data.frame(id = 1:2)
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path), add = TRUE)
  writeLines("original", path)
  expect_error(compare_tables(x, x, file = ""), "file")
  expect_error(compare_tables(x, x, file = tempdir()), "file")
  missing_dir <- tempfile(pattern = "missing-dir")
  expect_error(compare_tables(x, x, file = file.path(missing_dir, "report.txt")),
               "missing-dir")
  expect_false(dir.exists(missing_dir))
  expect_error(compare_tables(x, x, file = path, append = NA), "append")
  expect_error(compare_tables(x, x, file = path, show_n = -1L), "show_n")
  expect_error(compare_tables(x, x, show_n = 0.5), "show_n")
  expect_error(compare_tables(x, x, "absent", file = path), "key_cols")
  expect_identical(readLines(path), "original")
})
