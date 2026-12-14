test_that("validate_primary_keys detects valid primary key", {
  df <- data.frame(id = 1:4, group = c("A", "A", "B", "B"),
                   stringsAsFactors = FALSE)
  result <- validate_primary_keys(df, "id")

  expect_s3_class(result, "validate_pk")
  expect_true(result$is_primary_key)
  expect_equal(result$n_rows, 4L)
  expect_equal(result$n_unique_keys, 4L)
  expect_equal(result$n_duplicate_keys, 0L)
})

test_that("validate_primary_keys detects non-primary key", {
  df <- data.frame(id = 1:4, group = c("A", "A", "B", "B"),
                   stringsAsFactors = FALSE)
  result <- validate_primary_keys(df, "group")

  expect_false(result$is_primary_key)
  expect_equal(result$n_unique_keys, 2L)
  expect_equal(result$n_duplicate_keys, 2L)
  expect_true(nrow(result$duplicate_keys) > 0L)
})

test_that("validate_primary_keys works with composite keys", {
  df <- data.frame(a = c(1L, 1L, 2L, 2L), b = c("x", "y", "x", "y"),
                   stringsAsFactors = FALSE)
  result <- validate_primary_keys(df, c("a", "b"))

  expect_true(result$is_primary_key)
  expect_equal(result$n_unique_keys, 4L)
})

test_that("validate_primary_keys warns about numeric double keys", {
  df <- data.frame(id = c(1.1, 2.2, 3.3))
  expect_warning(result <- validate_primary_keys(df, "id"), "numeric")
  expect_true(result$has_numeric_keys)
})

test_that("validate_primary_keys errors on missing columns", {
  df <- data.frame(id = 1:3)
  expect_error(validate_primary_keys(df, "nonexistent"), "not found")
})

test_that("validate_primary_keys errors on non-character keys", {
  df <- data.frame(id = 1:3)
  expect_error(validate_primary_keys(df, 1), "character vector")
})

test_that("print.validate_pk produces output for valid PK", {
  df <- data.frame(id = 1:3)
  result <- validate_primary_keys(df, "id")

  output <- capture.output(print(result), type = "message")
  combined <- paste(output, collapse = "\n")
  expect_true(grepl("Primary Key", combined))
  expect_true(grepl("YES", combined))
})

test_that("print.validate_pk shows duplicates for invalid PK", {
  df <- data.frame(id = c(1L, 1L, 2L))
  result <- validate_primary_keys(df, "id")

  output <- capture.output(print(result), type = "message")
  combined <- paste(output, collapse = "\n")
  expect_true(grepl("NO", combined))
})

test_that("validate_primary_keys works with tibbles", {
  skip_if_not_installed("dplyr")
  df <- dplyr::tibble(id = 1:5, val = letters[1:5])
  result <- validate_primary_keys(df, "id")
  expect_true(result$is_primary_key)
})

# validate_var_relationship tests

test_that("validate_var_relationship detects one-to-one", {
  df <- data.frame(a = c(1L, 2L, 3L), b = c("x", "y", "z"),
                   stringsAsFactors = FALSE)
  result <- validate_var_relationship(df, "a", "b")

  expect_s3_class(result, "validate_var_rel")
  expect_equal(result$relation, "one-to-one")
  expect_false(result$var1_has_dups)
  expect_false(result$var2_has_dups)
})

test_that("validate_var_relationship detects one-to-many", {
  # a=1 maps to {x, y}, a=2 maps to {z}: var1_has_dups = TRUE
  # b=x maps to {1}, b=y maps to {1}, b=z maps to {2}: var2_has_dups = FALSE
  df <- data.frame(a = c(1L, 1L, 2L), b = c("x", "y", "z"),
                   stringsAsFactors = FALSE)
  result <- validate_var_relationship(df, "a", "b")

  expect_equal(result$relation, "one-to-many")
  expect_true(result$var1_has_dups)
  expect_false(result$var2_has_dups)
})

test_that("validate_var_relationship detects many-to-one", {
  df <- data.frame(dept = c("Sales", "Sales", "Eng", "Eng"),
                   person = c(1L, 2L, 3L, 4L),
                   stringsAsFactors = FALSE)
  result <- validate_var_relationship(df, "person", "dept")

  expect_equal(result$relation, "many-to-one")
})

test_that("validate_var_relationship detects many-to-many", {
  df <- data.frame(a = c(1L, 1L, 2L, 2L), b = c("x", "y", "x", "y"),
                   stringsAsFactors = FALSE)
  result <- validate_var_relationship(df, "a", "b")

  expect_equal(result$relation, "many-to-many")
  expect_true(result$var1_has_dups)
  expect_true(result$var2_has_dups)
})

test_that("validate_var_relationship rejects numeric double columns", {
  df <- data.frame(a = c(1.1, 2.2), b = c("x", "y"), stringsAsFactors = FALSE)
  expect_error(validate_var_relationship(df, "a", "b"), "character, integer, or factor")
})

test_that("validate_var_relationship errors on missing variable", {
  df <- data.frame(a = 1:3)
  expect_error(validate_var_relationship(df, "a", "nonexistent"), "not found")
})

test_that("print.validate_var_rel produces output", {
  df <- data.frame(a = c(1L, 2L, 3L), b = c("x", "y", "z"),
                   stringsAsFactors = FALSE)
  result <- validate_var_relationship(df, "a", "b")

  output <- capture.output(print(result), type = "message")
  combined <- paste(output, collapse = "\n")
  expect_true(grepl("Variable Relationship", combined))
  expect_true(grepl("ONE-TO-ONE", combined))
})

test_that("validate_var_relationship works with factors", {
  df <- data.frame(a = factor(c("x", "y", "z")), b = c(1L, 2L, 3L))
  result <- validate_var_relationship(df, "a", "b")

  expect_equal(result$relation, "one-to-one")
})

# ---------------------------------------------------------------------------
# validate_primary_keys: NA key values (Fix 2)
# ---------------------------------------------------------------------------

test_that("validate_primary_keys returns FALSE when single NA in integer key", {
  df <- data.frame(id = c(1L, 2L, NA_integer_))
  result <- validate_primary_keys(df, "id")

  expect_false(result$is_primary_key)
  expect_true(result$has_na_keys)
  expect_true(result$na_in_keys[["id"]])
})

test_that("validate_primary_keys returns FALSE when single NA in character key", {
  df <- data.frame(id = c("a", "b", NA_character_), stringsAsFactors = FALSE)
  result <- validate_primary_keys(df, "id")

  expect_false(result$is_primary_key)
  expect_true(result$has_na_keys)
})

test_that("validate_primary_keys has_na_keys=FALSE when no NAs present", {
  df <- data.frame(id = 1:3)
  result <- validate_primary_keys(df, "id")

  expect_true(result$is_primary_key)
  expect_false(result$has_na_keys)
  expect_false(any(result$na_in_keys))
})

test_that("validate_primary_keys returns FALSE with multiple NAs (duplicate NA keys)", {
  df <- data.frame(id = c(1L, NA_integer_, NA_integer_))
  result <- validate_primary_keys(df, "id")

  expect_false(result$is_primary_key)
  expect_true(result$has_na_keys)
})

test_that("print.validate_pk warns about NA key columns", {
  df <- data.frame(id = c(1L, 2L, NA_integer_))
  result <- validate_primary_keys(df, "id")

  output <- capture.output(print(result), type = "message")
  combined <- paste(output, collapse = "\n")
  expect_true(grepl("NA values", combined, ignore.case = TRUE))
})

test_that("key and relationship checks ignore grouping and unused levels", {
  df <- data.frame(
    g = c("a", "b", "a", "b"),
    id = factor(c("z", "z", "q", "q"), levels = c("q", "z", "unused")),
    code = c(1L, 2L, 3L, 3L)
  )
  inputs <- list(
    df, dplyr::group_by(df, g), dplyr::group_by(df, id, .drop = FALSE),
    dplyr::rowwise(df)
  )
  for (input in inputs) {
    pk <- validate_primary_keys(input, c("id", "code"))
    expect_false(pk$is_primary_key)
    expect_equal(pk$n_unique_keys, 3L)
    expect_equal(as.character(pk$duplicate_keys$id), "q")
    expect_equal(pk$duplicate_keys$n, 2L)

    result <- validate_var_relationship(input, "id", "code")
    expect_equal(result$n_combinations, 3L)
    expect_equal(result$relation, "one-to-many")
  }
})

test_that("count columns retain keys named n and nn", {
  df <- data.frame(n = c(7L, 7L), nn = c(8L, 8L))
  pk <- validate_primary_keys(df, c("n", "nn"))
  expect_identical(pk$duplicate_keys, data.frame(n = 7L, nn = 8L, nnn = 2L))
  expect_identical(pk$n_duplicate_keys, 1L)
})

test_that("ordered factors and keys named n work in both mapping directions", {
  df <- data.frame(n = c(7L, 7L, 8L), grade = ordered(c("A", "B", "C")))
  expect_equal(validate_var_relationship(df, "n", "grade")$relation, "one-to-many")
  expect_equal(validate_var_relationship(df, "grade", "n")$relation, "many-to-one")
})

test_that("grouping for counts preserves names with special meanings in dplyr", {
  d <- data.frame(a = c(7L, 7L), b = c(9L, 9L))
  names(d) <- c("...", "..1")
  duplicates <- validate_primary_keys(d, names(d))$duplicate_keys
  expect_identical(names(duplicates), c(names(d), "n"))
  expect_identical(duplicates[1:2], d[1L, ])
  expect_identical(duplicates$n, 2L)
})

test_that("repeated keys are counted as dplyr::count() counts them", {
  df <- data.frame(
    i = c(2L, 1L, 2L, NA, NA, 3L, 1L),
    f = factor(c("b", "a", "b", NA, NA, "a", "a"), levels = c("a", "unused", "b")),
    d = as.Date("2024-01-01") + c(1, 0, 1, NA, NA, 2, 0)
  )
  for (data in list(df, dplyr::as_tibble(df))) {
    for (keys in list("i", "f", c("f", "i"), c("d", "i", "f"))) {
      counted <- dplyr::count(data[keys], dplyr::across(dplyr::everything()), name = "n")
      pk <- suppressWarnings(validate_primary_keys(data, keys))
      expect_identical(pk$duplicate_keys, counted[counted$n > 1L, , drop = FALSE])
      expect_identical(pk$n_duplicate_keys, sum(counted$n > 1L))
    }
  }
})
