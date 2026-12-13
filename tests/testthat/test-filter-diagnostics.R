test_that("filter_keep keeps matching rows", {
  df <- data.frame(id = 1:6, value = c(10, 20, 30, 40, 50, 60))
  result <- filter_keep(df, value > 30, .quiet = TRUE)

  expect_equal(nrow(result), 3L)
  expect_true(all(result$value > 30))
})

test_that("filter_keep prints diagnostics", {
  df <- data.frame(id = 1:10, value = 1:10)

  output <- capture.output(
    result <- filter_keep(df, value > 5),
    type = "message"
  )
  combined <- paste(output, collapse = "\n")
  expect_true(grepl("filter_keep", combined))
  expect_true(grepl("Dropped", combined))
  expect_true(grepl("5", combined))  # 5 rows dropped
})

test_that("filter_keep suppresses output with .quiet", {
  df <- data.frame(id = 1:10, value = 1:10)

  output <- capture.output(
    result <- filter_keep(df, value > 5, .quiet = TRUE),
    type = "message"
  )
  expect_equal(length(output), 0L)
})

test_that("filter_keep tracks .stat", {
  df <- data.frame(id = 1:4, sales = c(100, 200, 300, 400), keep = c(TRUE, FALSE, TRUE, FALSE))

  output <- capture.output(
    result <- filter_keep(df, keep == TRUE, .stat = sales),
    type = "message"
  )
  combined <- paste(output, collapse = "\n")
  expect_true(grepl("sales", combined))
  expect_equal(nrow(result), 2L)
})

test_that("filter_keep warns at threshold", {
  df <- data.frame(id = 1:100, value = 1:100)

  expect_warning(
    filter_keep(df, value > 90, .quiet = TRUE, .warn_threshold = 0.5),
    "exceeds threshold"
  )
})

test_that("filter_keep does not warn below threshold", {
  df <- data.frame(id = 1:100, value = 1:100)

  expect_no_warning(
    filter_keep(df, value > 10, .quiet = TRUE, .warn_threshold = 0.95)
  )
})

test_that("filter_keep works with multiple conditions", {
  df <- data.frame(id = 1:10, x = 1:10, y = 10:1)
  result <- filter_keep(df, x > 3, y > 3, .quiet = TRUE)

  expect_true(all(result$x > 3 & result$y > 3))
})

test_that("filter_drop drops matching rows", {
  df <- data.frame(id = 1:6, bad = c(FALSE, TRUE, FALSE, TRUE, FALSE, TRUE))
  result <- filter_drop(df, bad == TRUE, .quiet = TRUE)

  expect_equal(nrow(result), 3L)
  expect_true(all(!result$bad))
})

test_that("filter_drop prints diagnostics", {
  df <- data.frame(id = 1:10, value = 1:10)

  output <- capture.output(
    result <- filter_drop(df, value > 8),
    type = "message"
  )
  combined <- paste(output, collapse = "\n")
  expect_true(grepl("filter_drop", combined))
  expect_true(grepl("Dropped", combined))
})

test_that("filter_drop tracks .stat", {
  df <- data.frame(id = 1:4, sales = c(100, 200, 300, 400),
                   bad = c(TRUE, FALSE, TRUE, FALSE))

  output <- capture.output(
    result <- filter_drop(df, bad == TRUE, .stat = sales),
    type = "message"
  )
  combined <- paste(output, collapse = "\n")
  expect_true(grepl("sales", combined))
  # Dropped rows 1 and 3 (sales = 100 + 300 = 400)
  expect_equal(nrow(result), 2L)
})

test_that("filter_drop warns at threshold", {
  df <- data.frame(id = 1:10, value = 1:10)

  expect_warning(
    filter_drop(df, value < 9, .quiet = TRUE, .warn_threshold = 0.5),
    "exceeds threshold"
  )
})

test_that("filter_keep preserves tibble class", {
  skip_if_not_installed("dplyr")
  df <- dplyr::tibble(id = 1:5, value = 1:5)
  result <- filter_keep(df, value > 2, .quiet = TRUE)

  expect_s3_class(result, "tbl_df")
})

test_that("filter_drop preserves tibble class", {
  skip_if_not_installed("dplyr")
  df <- dplyr::tibble(id = 1:5, value = 1:5)
  result <- filter_drop(df, value < 3, .quiet = TRUE)

  expect_s3_class(result, "tbl_df")
})

test_that("filter_keep handles zero-row result", {
  df <- data.frame(id = 1:5, value = 1:5)
  result <- filter_keep(df, value > 100, .quiet = TRUE)

  expect_equal(nrow(result), 0L)
  expect_equal(ncol(result), ncol(df))
})

test_that("filter_drop with all rows matching drops everything", {
  df <- data.frame(id = 1:5, value = 1:5)
  result <- filter_drop(df, value > 0, .quiet = TRUE)

  expect_equal(nrow(result), 0L)
})

test_that("filter_drop works with multiple predicates", {
  df <- data.frame(a = 1:6, b = 6:1)
  # Drop rows where a > 2 AND b < 5 (rows 3,4,5,6)
  result <- filter_drop(df, a > 2, b < 5, .quiet = TRUE)

  expect_equal(nrow(result), 2L)
  # Kept rows should NOT satisfy both conditions
  expect_true(all(!(result$a > 2 & result$b < 5)))
})

test_that("filter_drop with no predicates returns all rows", {
  df <- data.frame(id = 1:5, value = 1:5)
  result <- filter_drop(df, .quiet = TRUE)

  expect_equal(nrow(result), 5L)
})

test_that("filter diagnostics accept dplyr grouping controls", {
  d <- data.frame(g = c("b", "a", "b", "a"), x = 1:4)
  expect_identical(
    filter_keep(d, x > mean(x), .by = g, .quiet = TRUE),
    dplyr::filter(d, x > mean(x), .by = g)
  )
  expect_identical(
    filter_drop(d, x > mean(x), .by = g, .quiet = TRUE),
    dplyr::filter_out(d, x > mean(x), .by = g)
  )

  grouped <- dplyr::group_by(d, g)
  expect_identical(
    filter_keep(grouped, g == "a", .preserve = TRUE, .quiet = TRUE),
    dplyr::filter(grouped, g == "a", .preserve = TRUE)
  )
  expect_identical(
    filter_drop(grouped, g == "a", .preserve = TRUE, .quiet = TRUE),
    dplyr::filter_out(grouped, g == "a", .preserve = TRUE)
  )
})

test_that("filter_drop with multiple predicates and .stat", {
  df <- data.frame(a = 1:6, b = 6:1, sales = c(10, 20, 30, 40, 50, 60))
  output <- capture.output(
    result <- filter_drop(df, a > 3, b < 4, .stat = sales),
    type = "message"
  )
  combined <- paste(output, collapse = "\n")
  expect_true(grepl("sales", combined))
  # Rows matching a > 3 & b < 4 are rows 4,5,6
  expect_equal(nrow(result), 3L)
})

# ---------------------------------------------------------------------------
# .warn_threshold input validation (Fix 1)
# ---------------------------------------------------------------------------

test_that("filter_keep rejects NA_real_ .warn_threshold", {
  df <- data.frame(x = 1:5)
  expect_error(
    filter_keep(df, x > 2, .warn_threshold = NA_real_),
    "warn_threshold"
  )
})

test_that("filter_keep rejects length-2 .warn_threshold", {
  df <- data.frame(x = 1:5)
  expect_error(
    filter_keep(df, x > 2, .warn_threshold = c(0.1, 0.2)),
    "warn_threshold"
  )
})

test_that("filter_keep rejects character .warn_threshold", {
  df <- data.frame(x = 1:5)
  expect_error(
    filter_keep(df, x > 2, .warn_threshold = "0.5"),
    "warn_threshold"
  )
})

test_that("filter_drop rejects NA_real_ .warn_threshold", {
  df <- data.frame(x = 1:5)
  expect_error(
    filter_drop(df, x > 2, .warn_threshold = NA_real_),
    "warn_threshold"
  )
})

test_that("filter_drop rejects out-of-range .warn_threshold", {
  df <- data.frame(x = 1:5)
  expect_error(
    filter_drop(df, x > 2, .warn_threshold = 1.5),
    "warn_threshold"
  )
  expect_error(
    filter_drop(df, x > 2, .warn_threshold = -0.1),
    "warn_threshold"
  )
})

# ---------------------------------------------------------------------------
# NA% display for zero-row inputs (Fix 4)
# ---------------------------------------------------------------------------

test_that("filter_keep shows N/A instead of NA% for empty input", {
  empty <- data.frame(x = integer(0))
  output <- capture.output(
    filter_keep(empty, x > 2),
    type = "message"
  )
  combined <- paste(output, collapse = "\n")
  expect_false(grepl("NA%", combined))
  expect_true(grepl("N/A", combined))
})

test_that("filter_drop shows N/A instead of NA% for empty input", {
  empty <- data.frame(x = integer(0))
  output <- capture.output(
    filter_drop(empty, x > 2),
    type = "message"
  )
  combined <- paste(output, collapse = "\n")
  expect_false(grepl("NA%", combined))
  expect_true(grepl("N/A", combined))
})

test_that("filters total the dropped input contributions once", {
  d <- data.frame(cost = c(10, 20, 55))
  calls <- 0L
  running <- function(x) {
    calls <<- calls + 1L
    cumsum(x)
  }
  for (fun in list(filter_keep, filter_drop)) {
    condition <- if (identical(fun, filter_keep)) d$cost > 10 else d$cost == 10
    output <- capture.output(
      out <- fun(d, condition, .stat = running(cost)), type = "message"
    )
    expect_identical(out, dplyr::filter(d, cost > 10))
    expect_true(any(grepl("Dropped 10 of 125 for running(cost)", output, fixed = TRUE)))
  }
  expect_equal(calls, 2L)
  expect_warning(
    filter_keep(d, cost > 10, .quiet = TRUE, .stat = running(cost),
                .warn_threshold = 0.2),
    "exceeds threshold"
  )
  expect_equal(calls, 3L)
})

test_that("filter stat percentages distinguish zero from tiny nonzero totals", {
  d <- data.frame(id = 1:2, amount = c(1e-18, 1e-18))
  output <- capture.output(out <- filter_keep(d, id == 1, .stat = amount),
                           type = "message")
  expect_true(any(grepl("for amount (50.00%)", output, fixed = TRUE)))
  for (values in list(c(1, -1), c(NA_real_, NA_real_))) {
    d$amount <- values
    output <- capture.output(out <- filter_drop(d, id == 1, .stat = amount),
                             type = "message")
    expect_true(any(grepl("for amount (N/A)", output, fixed = TRUE)))
  }
})

test_that("filter stats require a numeric vector of the right size", {
  d <- data.frame(g = c(1, 1, 2), cost = c("a", "b", "c"))
  for (fun in list(filter_keep, filter_drop)) {
    expect_error(fun(d, TRUE, .stat = cost, .quiet = TRUE), "numeric vector")
    expect_error(fun(d, TRUE, .stat = matrix(g), .quiet = TRUE), "numeric vector")
    expect_error(fun(d, TRUE, .stat = 1:2, .quiet = TRUE), "size 3 or 1")
    expect_error(fun(d, TRUE, .by = g, .stat = 1:2, .quiet = TRUE), "size 1")
  }
})

test_that("filter stats reject methods that bypass the row selection", {
  rlang::local_bindings(
    filter.tidyaudit_test_custom = function(.data, ...) {
      class(.data) <- "data.frame"
      dplyr::filter(.data, ...)
    },
    .env = globalenv()
  )
  d <- structure(data.frame(x = 1:3), class = c("tidyaudit_test_custom", "data.frame"))
  expect_equal(filter_keep(d, x > 1, .quiet = TRUE)$x, 2:3)
  expect_error(filter_keep(d, x > 1, .stat = x, .quiet = TRUE), "does not support")
  expect_identical(filter_drop(d, .stat = x, .quiet = TRUE), d)
})

test_that("grouped filter messages and quiet thresholds retain their precision", {
  d <- data.frame(g = c("b", "a", "b", "a"), x = 1:4)
  for (fun in list(filter_keep, filter_drop)) {
    keep <- identical(fun, filter_keep)
    out <- capture.output(
      result <- fun(d, x > mean(x), x > 0, .by = g, .stat = cumsum(x)),
      type = "message"
    )
    expect_identical(result$x, if (keep) 3:4 else 1:2)
    expect_identical(cli::ansi_strip(out), c(
      if (keep) "filter_keep(d, x > mean(x), x > 0)" else
        "filter_drop(d, x > mean(x), x > 0)",
      "Dropped 2 of 4 rows (50.00%).",
      if (keep) "Dropped 3 of 13 for cumsum(x) (23.08%)." else
        "Dropped 10 of 13 for cumsum(x) (76.92%)."
    ))
    expect_silent(fun(d, x > 2, .quiet = TRUE, .warn_threshold = 0.5))
    expect_warning(
      fun(d, x > 2, .quiet = TRUE, .warn_threshold = 0.25),
      "Dropped 50.0% of rows exceeds threshold (25.0%).", fixed = TRUE
    )
  }
})
