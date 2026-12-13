test_that("validate_join detects one-to-one relationship", {
  x <- data.frame(id = 1:3, val = c("a", "b", "c"), stringsAsFactors = FALSE)
  y <- data.frame(id = 2:4, score = c(10, 20, 30))
  result <- validate_join(x, y, by = "id")

  expect_s3_class(result, "validate_join")
  expect_equal(result$relation, "one-to-one")
  expect_equal(result$counts$x_rows, 3L)
  expect_equal(result$counts$y_rows, 3L)
  expect_equal(result$counts$n_key_overlap, 2L)
  expect_equal(result$counts$n_only_x, 1L)
  expect_equal(result$counts$n_only_y, 1L)
})

test_that("validate_join detects many-to-one relationship", {
  x <- data.frame(id = c(1L, 2L, 3L, 3L), val = c("a", "b", "c", "d"),
                   stringsAsFactors = FALSE)
  y <- data.frame(id = c(2L, 3L, 4L), score = c(10, 20, 30))
  result <- validate_join(x, y, by = "id")

  expect_equal(result$relation, "many-to-one")
  expect_true(result$duplicates$x_has_dups)
  expect_false(result$duplicates$y_has_dups)
})

test_that("validate_join detects no matches", {
  x <- data.frame(id = 1:3)
  y <- data.frame(id = 4:6)
  result <- validate_join(x, y, by = "id")

  expect_equal(result$relation, "no matches")
  expect_equal(result$counts$n_key_overlap, 0L)
})

test_that("validate_join works with named by vector", {
  x <- data.frame(key_x = c(1L, 2L, 3L), val = c("a", "b", "c"),
                   stringsAsFactors = FALSE)
  y <- data.frame(key_y = c(2L, 3L, 4L), score = c(10, 20, 30))
  result <- validate_join(x, y, by = c("key_x" = "key_y"))

  expect_equal(result$by_x, "key_x")
  expect_equal(result$by_y, "key_y")
  expect_equal(result$counts$n_key_overlap, 2L)
})

test_that("validate_join tracks stat column (same name)", {
  x <- data.frame(id = 1:4, revenue = c(100, 200, 300, 400))
  y <- data.frame(id = 2:5, revenue = c(10, 20, 30, 40))
  result <- validate_join(x, y, by = "id", stat = "revenue")

  expect_false(is.null(result$stat))
  expect_equal(result$stat$stat_col_x, "revenue")
  expect_equal(result$stat$stat_col_y, "revenue")
  expect_equal(result$stat$x$total, 1000)
  expect_equal(result$stat$y$total, 100)
})

test_that("validate_join tracks stat with stat_x and stat_y", {
  x <- data.frame(id = 1:3, sales = c(100, 200, 300))
  y <- data.frame(id = 2:4, cost = c(10, 20, 30))
  result <- validate_join(x, y, by = "id", stat_x = "sales", stat_y = "cost")

  expect_equal(result$stat$stat_col_x, "sales")
  expect_equal(result$stat$stat_col_y, "cost")
  expect_false(is.null(result$stat$x))
  expect_false(is.null(result$stat$y))
})

test_that("validate_join errors on missing key columns", {
  x <- data.frame(id = 1:3)
  y <- data.frame(id = 1:3)

  expect_error(validate_join(x, y, by = "nonexistent"), "missing key")
})

test_that("validate_join errors without by argument", {
  x <- data.frame(id = 1:3)
  y <- data.frame(id = 1:3)

  expect_error(validate_join(x, y), "must be provided")
})

test_that("validate_join errors on non-numeric stat", {
  x <- data.frame(id = 1:3, name = c("a", "b", "c"), stringsAsFactors = FALSE)
  y <- data.frame(id = 1:3)

  expect_error(validate_join(x, y, by = "id", stat = "name"), "not numeric")
})

test_that("validate_join has correct match rates", {
  x <- data.frame(id = 1:10, val = 1:10)
  y <- data.frame(id = 6:15, val = 6:15)
  result <- validate_join(x, y, by = "id")

  expect_equal(result$counts$match_rate_x, 50)
  expect_equal(result$counts$match_rate_y, 50)
})

test_that("validate_join summary_table is a data.frame", {
  x <- data.frame(id = 1:3)
  y <- data.frame(id = 2:4)
  result <- validate_join(x, y, by = "id")

  expect_true(is.data.frame(result$summary_table))
  expect_true("Item" %in% names(result$summary_table))
  expect_true("Value" %in% names(result$summary_table))
})

test_that("print.validate_join produces output", {
  x <- data.frame(id = 1:3)
  y <- data.frame(id = 2:4)
  result <- validate_join(x, y, by = "id")

  output <- capture.output(print(result), type = "message")
  combined <- paste(output, collapse = "\n")
  expect_true(grepl("Join Validation", combined))
})

test_that("summary.validate_join returns summary_table", {
  x <- data.frame(id = 1:3)
  y <- data.frame(id = 2:4)
  result <- validate_join(x, y, by = "id")

  st <- capture.output(s <- summary(result), type = "message")
  expect_true(is.data.frame(s))
})

test_that("validate_join works with composite keys", {
  x <- data.frame(a = c(1L, 1L, 2L), b = c("x", "y", "x"),
                   stringsAsFactors = FALSE)
  y <- data.frame(a = c(1L, 2L), b = c("x", "x"),
                   stringsAsFactors = FALSE)
  result <- validate_join(x, y, by = c("a", "b"))

  expect_equal(result$counts$n_key_overlap, 2L)
  expect_equal(result$counts$n_only_x, 1L)
})

test_that("validate_join works with tibbles", {
  skip_if_not_installed("dplyr")
  x <- dplyr::tibble(id = 1:3, val = c(10, 20, 30))
  y <- dplyr::tibble(id = 2:4, val = c(40, 50, 60))
  result <- validate_join(x, y, by = "id")

  expect_s3_class(result, "validate_join")
  expect_equal(result$relation, "one-to-one")
})

test_that("validate_join stat_x only tracks x side", {
  x <- data.frame(id = 1:3, sales = c(100, 200, 300))
  y <- data.frame(id = 2:4, cost = c(10, 20, 30))
  result <- validate_join(x, y, by = "id", stat_x = "sales")

  expect_false(is.null(result$stat))
  expect_false(is.null(result$stat$x))
  expect_null(result$stat$y)
  expect_equal(result$stat$stat_col_x, "sales")
})

test_that("validate_join stat_y only tracks y side", {
  x <- data.frame(id = 1:3, sales = c(100, 200, 300))
  y <- data.frame(id = 2:4, cost = c(10, 20, 30))
  result <- validate_join(x, y, by = "id", stat_y = "cost")

  expect_false(is.null(result$stat))
  expect_null(result$stat$x)
  expect_false(is.null(result$stat$y))
  expect_equal(result$stat$stat_col_y, "cost")
})

test_that("validate_join stat_x/stat_y override stat", {
  x <- data.frame(id = 1:3, sales = c(100, 200, 300), revenue = c(1, 2, 3))
  y <- data.frame(id = 2:4, cost = c(10, 20, 30), revenue = c(4, 5, 6))
  # stat_x/stat_y should take precedence over stat
  result <- validate_join(x, y, by = "id", stat = "revenue",
                          stat_x = "sales", stat_y = "cost")

  expect_equal(result$stat$stat_col_x, "sales")
  expect_equal(result$stat$stat_col_y, "cost")
})

test_that("validate_join counts keys across groups on both sides", {
  x <- data.frame(g = c("a", "b", "c"), id = c(1L, 1L, 2L), amount = 1:3)
  y <- data.frame(g = c("d", "e"), id = c(1L, 3L), amount = 5:6)
  result <- validate_join(dplyr::group_by(x, g), dplyr::rowwise(y), "id",
                          stat = "amount")
  plain <- validate_join(x, y, "id", stat = "amount")
  expect_identical(result$counts, plain$counts)
  expect_equal(result$relation, "many-to-one")
  expect_identical(result$stat, plain$stat)
  expect_equal(result$duplicates$x_dupe_keys$N, 2L)
  expect_equal(result$keys_only_in_y$id, 3L)
})

test_that("validate_join preserves count-like keys and their values", {
  x <- data.frame(N = c(7L, 7L, 8L), N.x = 5L, N.y = 6L)
  y <- data.frame(NN = c(7L, 9L), N.x = 5L, N.y = 6L)
  result <- validate_join(x, y, c(N = "NN", "N.x", "N.y"))
  expect_equal(result$counts$n_matched_pairs, 2)
  expect_equal(result$counts$n_key_overlap, 1L)
  expect_equal(result$duplicates$x_dupe_keys, data.frame(
    N = 7L, N.x = 5L, N.y = 6L, NNN = 2L
  ))
  expect_equal(result$keys_only_in_x$N, 8L)
  expect_equal(result$keys_only_in_y$N, 9L)
  expect_equal(result$keys_only_in_x$NNN.x, 1L)
  expect_equal(result$keys_only_in_y$NNN.y, 1L)
  for (key in c("N", "N.x", "N.y")) {
    single <- x[1L, key, drop = FALSE]
    expect_equal(validate_join(single, single, key)$counts$n_matched_pairs, 1)
  }
})

test_that("long input expressions retain one label per table", {
  result <- validate_join(
    data.frame(id = 1:2, label = c("example one", "example two"), other = 1:2),
    data.frame(id = 1:3, label = c("example one", "example two", "example three")),
    by = "id"
  )
  expect_length(result$x_name, 1L)
  expect_length(result$y_name, 1L)
  expect_equal(nrow(result$summary_table), 13L)
})

test_that("NA policies agree with dplyr on composite keys, NaN and stats", {
  x <- data.frame(id = c(1, 2, NA, NaN, 5), grp = c("a", NA, "b", "b", "c"),
                  sales = 1:5)
  y <- data.frame(code = c(1, 2, NA, NaN, 6), grp = c("a", NA, "b", "b", "d"),
                  cost = 6:10)
  by <- c(id = "code", "grp")
  for (policy in c("na", "never")) {
    result <- validate_join(x, y, by, stat_x = "sales", stat_y = "cost",
                            na_matches = policy)
    expect_identical(result$na_matches, policy)
    paired <- dplyr::inner_join(x, y, by = by, na_matches = policy)
    only_x <- dplyr::anti_join(x, y, by = by, na_matches = policy)
    only_y <- dplyr::anti_join(y, x, by = c(code = "id", "grp"), na_matches = policy)
    expect_equal(result$counts$n_matched_pairs, nrow(paired))
    expect_equal(result$counts$n_only_x, nrow(only_x))
    expect_equal(result$counts$n_only_y, nrow(only_y))
    expect_equal(result$stat$x$matched, sum(paired$sales))
    expect_equal(result$stat$y$matched, sum(paired$cost))
    expect_equal(result$stat$x$only, sum(only_x$sales))
    expect_equal(result$stat$y$only, sum(only_y$cost))
  }
  expect_equal(validate_join(x, y, by)$counts$n_key_overlap, 4L)
  expect_error(validate_join(x, y, by, na_matches = "invalid"), "na_matches")
})

test_that("join stats sum matched and unmatched rows independently", {
  x <- data.frame(N = c(1L, 1L, 2L), amount = c(1e16, NA, 1))
  y <- data.frame(NN = c(1L, 1L, 3L), amount = c(1e16, 0, -1))
  result <- validate_join(x, y, by = c(N = "NN"), stat = "amount")
  expect_equal(result$counts$n_matched_pairs, 4)
  expect_equal(result$stat$x$matched, 1e16)
  expect_equal(result$stat$y$matched, 1e16)
  expect_equal(result$stat$x$only, 1)
  expect_equal(result$stat$y$only, -1)
  expect_equal(result$stat$x$n_na, 1)

  x <- data.frame(id = 1:3, amount = c(-2000000000L, 2000000000L, 2000000000L))
  y <- data.frame(id = 1L, amount = NA_real_)
  result <- validate_join(x, y, by = "id", stat = "amount")
  expect_equal(result$stat$x$only, 4e9)
  expect_equal(result$stat$x$rate, -100)
  expect_equal(result$stat$y$total, 0)
  expect_true(is.na(result$stat$y$rate))
})

test_that("join stat rates use exact zero and divide before scaling", {
  x <- data.frame(id = 1:2, amount = c(1e-20, 1e-20))
  y <- data.frame(id = 1L, amount = 1e307)
  result <- validate_join(x, y, "id", stat = "amount")
  expect_equal(result$stat$x$rate, 50)
  expect_equal(result$stat$y$rate, 100)

  x$amount <- c(1, -1)
  expect_true(is.na(validate_join(x, y, "id", stat_x = "amount")$stat$x$rate))
  x$amount <- matrix(1:4, 2L)
  expect_error(validate_join(x, y, "id", stat_x = "amount"), "dimensions")
})

test_that("side-specific names override shared stats before validation", {
  x <- data.frame(id = 1:3, sales = 1:3)
  y <- data.frame(id = 2:4, cost = 2:4)
  v <- validate_join(x, y, "id", stat = stop("forced"), stat_y = "cost")
  expect_identical(names(v$stat), c("stat_col_y", "y"))
  v <- validate_join(x, y, "id", stat_x = "sales", stat_y = "cost")
  expect_identical(names(v$stat), c("stat_col_x", "x", "stat_col_y", "y"))
  expect_identical(v$stat$x$only, 1)
  expect_identical(v$stat$y$only, 4)
  expect_error(validate_join(x, y, "id", stat = 1), "stat.*single column")
  expect_error(
    validate_join(x, y, "id", stat_x = 1, stat_y = stop("forced")),
    "stat_x.*single column"
  )
  expect_error(
    validate_join(x, y, "id", stat_x = "absent", stat_y = 1),
    "stat_y.*single column"
  )
  expect_error(validate_join(x, y, "id", stat = "sales"), "sales.*not found.*y")
})
