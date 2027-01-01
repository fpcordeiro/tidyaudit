# What the pipeline audit reads from the code of a statement without running it.

reads <- function(code) tidyaudit:::.audit_value_symbols(substitute(code))

test_that("a verb reads its first table, and other names in it are columns", {
  expect_identical(reads(filter(raw, mpg > 20)), "raw")
  expect_identical(reads(mutate(raw, z = mpg)), "raw")
  expect_identical(reads(dplyr::select(raw, mpg)), "raw")
  expect_identical(reads(subset(x = raw, x > 1)), "raw")
  expect_identical(reads(mutate(z = mpg, .data = raw)), "raw")
  expect_identical(reads(raw |> filter(mpg > 20) |> count(cyl)), "raw")
})

test_that("a join and a function that binds or builds tables read all of them", {
  expect_identical(reads(left_join(raw, lookup, by = "id")), c("raw", "lookup"))
  expect_identical(reads(dplyr::left_join(y = lookup, x = raw, by = key)),
                   c("raw", "lookup"))
  expect_identical(reads(bind_rows(first = a, second = b, .id = id)), c("a", "b"))
  expect_identical(reads(data.frame(x = raw$x, check.names = strict)), "raw")
  expect_identical(reads(dplyr::tibble(x = raw$x, y = lookup$y)),
                   c("raw", "lookup"))
})

test_that("taking something out of a table reads the table", {
  expect_identical(reads(raw[raw$x > limit, ]), "raw")
  expect_identical(reads(raw[[name]]$x), "raw")
  expect_identical(reads(a$x + b$x), character())
})

test_that("any other function may read whatever it is given", {
  expect_identical(reads(helper(raw, x = lookup, y = other$y)),
                   c("raw", "lookup", "other"))
  expect_identical(reads(helper(raw, , raw)), "raw")
  expect_identical(reads(raw), "raw")
  expect_identical(reads(1), character())
  expect_identical(tidyaudit:::.audit_value_symbols(NULL), character())
})

test_that("an assignment names its table, its value and whether it changes it in place", {
  says <- function(code) tidyaudit:::.audit_assign_targets(str2lang(code))
  for (code in c("d <- v", "d = v", "d <<- v", "assign('d', v)")) {
    expect_identical(says(code), list(targets = "d", removed = character(),
                                      value = quote(v), inplace = FALSE))
  }
  for (code in c("d$x <- v", "d[1, 'x'] <- v", "names(d) <- v", "levels(d$x)[2] <- v")) {
    expect_identical(says(code), list(targets = "d", removed = character(),
                                      value = quote(v), inplace = TRUE))
  }
  expect_identical(says("rm(a, b)")$removed, c("a", "b"))
  for (code in c("print(d)", "d", "pkg::f(d)")) {
    expect_identical(says(code), list(targets = character(), removed = character(),
                                      value = NULL, inplace = FALSE))
  }
})

test_that("a function is known by its name, with or without its package", {
  name <- function(code) tidyaudit:::.audit_call_name(substitute(code))
  expect_identical(name(mutate), "mutate")
  expect_identical(name(dplyr::mutate), "mutate")
  expect_identical(name(pkg:::f), "f")
  expect_identical(name(f(x)), "")
  expect_identical(name(steps$clean), "")
})
