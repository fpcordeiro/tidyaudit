# Pipeline audit: the gate, which says what can be read from memory.
#
# A reader that parses lazily, and any package that defers its work in the
# same way, hands back vectors whose values do not exist until something asks
# for one. The audit asks the gate before it reads anything of the script's.
# The gate reads no value: the tests that follow run with warnings as errors,
# over files whose every deferred value fails to parse, so that a single read
# stops them.

# A table read lazily: `n` rows, a number column of which no value parses, and
# a text column.
gate_lazy <- function(n = 100L) {
  csv <- paste0("num,txt\n", paste(rep("oops", n), sprintf("t%d", seq_len(n)), sep = ",",
                                   collapse = "\n"), "\n")
  readr::read_csv(I(csv), col_types = "dc", lazy = TRUE)
}

# Run `code` where any warning stops it, as a read of the tables above does.
gate_strict <- function(code) {
  old <- options(warn = 2)
  on.exit(options(old), add = TRUE)
  force(code)
}

gate_ok <- function(x) tidyaudit:::.pl_in_memory(x)

test_that("ordinary vectors and R's own deferred forms are readable", {
  big <- runif(100)
  expect_true(gate_ok(big))
  expect_true(gate_ok(letters))
  expect_true(gate_ok(NULL))
  expect_true(gate_ok(factor(sample(letters, 100, TRUE))))
  # A sequence written as its ends, alone and under attributes.
  expect_true(gate_ok(1:100))
  expect_true(gate_ok(seq_len(1e6)))
  expect_true(gate_ok(structure(1:100, unit = "kg")))
  # A copy R puts off making, and the vector sort() hands back.
  expect_true(gate_ok(structure(big, unit = "kg")))
  expect_true(gate_ok(sort(big)))
  # Text R makes of numbers only when it is asked for: untouched, read value
  # by value, and made of a sequence.
  text <- as.character(big)
  expect_true(gate_ok(text))
  invisible(nchar(text))
  expect_true(gate_ok(text))
  expect_true(gate_ok(as.character(1:100)))
  # Lists and tables of those, at any depth.
  expect_true(gate_ok(list(1, list(big, list(1:100, as.character(big))))))
  expect_true(gate_ok(data.frame(id = 1:100, v = big, t = as.character(big))))
  nested <- data.frame(id = 1:2)
  nested$inner <- data.frame(a = 3:4, b = c("x", "y"))
  nested$items <- list(1:3, letters)
  expect_true(gate_ok(nested))
})

test_that("things that hold no data to read are readable, and none stops the gate", {
  expect_true(gate_ok(globalenv()))
  expect_true(gate_ok(sum))
  expect_true(gate_ok(function(x) x))
  expect_true(gate_ok(quote(a + b)))
  expect_true(gate_ok(quote(a)))
  expect_true(gate_ok(expression(a, 1)))
  expect_true(gate_ok(pairlist(a = 1, b = "x")))
  expect_true(gate_ok(methods::new("numeric")))
  expect_true(gate_ok(stats::lm))
  expect_true(gate_ok(list(globalenv(), sum, quote(x), NULL, list())))
  expect_true(gate_ok(character()))
  expect_true(gate_ok(data.frame()))
  # A pair that does not end in NULL, as R keeps inside its own deferred text.
  dotted <- pairlist(1)
  expect_true(gate_ok(as.character(runif(64))))
  expect_true(gate_ok(dotted))
  # Nested far deeper than any table: said to be not readable, without a fault.
  deep <- list(1)
  for (i in 1:5000) deep <- list(deep)
  expect_false(gate_ok(deep))
  shallow <- list(1)
  for (i in 1:20) shallow <- list(shallow)
  expect_true(gate_ok(shallow))
})

test_that("a vector whose values are not in memory is not readable, wherever it sits", {
  skip_if_not_installed("readr")
  gate_strict({
    d <- gate_lazy()
    expect_false(gate_ok(d$num))
    expect_false(gate_ok(d$txt))
    expect_false(gate_ok(d))
    # Under attributes, twice over, and as the text R would make of it.
    expect_false(gate_ok(structure(d$num, unit = "kg")))
    expect_false(gate_ok(structure(structure(d$num, unit = "kg"), more = 1)))
    expect_false(gate_ok(as.character(d$num)))
    # In a list, at any depth, and in a table inside a table.
    expect_false(gate_ok(list(d$num)))
    expect_false(gate_ok(list(1, list(2, list(d$num)))))
    packed <- data.frame(id = seq_len(100))
    packed$extra <- d["num"]
    expect_false(gate_ok(packed))
    expect_false(gate_ok(packed$extra))
    # As the names of a table, and as the levels of a factor.
    one <- readr::read_csv(I("v\noops\n"), col_types = "d", lazy = TRUE)$v
    named <- data.frame(id = 1)
    names(named) <- as.character(one)
    expect_false(gate_ok(named))
    expect_true(gate_ok(named[[1L]]))
    levelled <- structure(rep(1L, 100), levels = d$txt, class = "factor")
    expect_false(gate_ok(levelled))
  })
})

test_that("a deferred vector is readable once its values are in memory", {
  skip_if_not_installed("readr")
  csv <- paste0("num,txt\n", paste(1:100, sprintf("t%d", 1:100), sep = ",", collapse = "\n"), "\n")
  d <- readr::read_csv(I(csv), col_types = "dc", lazy = TRUE)
  expect_false(gate_ok(d$num))
  # Arithmetic takes the whole column.
  invisible(d$num + 0)
  expect_true(gate_ok(d$num))
  expect_true(gate_ok(structure(d$num, unit = "kg")))
  expect_true(gate_ok(as.character(d$num)))
  # Reading text value by value leaves it where it was. Sorting brings it in.
  invisible(sum(nchar(d$txt)))
  expect_false(gate_ok(d$txt))
  invisible(order(d$txt))
  expect_true(gate_ok(d$txt))
  expect_true(gate_ok(d))
  # A file read eagerly is in memory from the start.
  expect_true(gate_ok(readr::read_csv(I(csv), col_types = "dc", lazy = FALSE)))
})

test_that("a table is looked at column by column, and its own attributes apart", {
  skip_if_not_installed("readr")
  # Nothing to say of a table that is all in memory.
  expect_null(tidyaudit:::.pl_look(data.frame(id = 1:100, v = runif(100))))
  gate_strict({
    d <- gate_lazy()
    d$id <- seq_len(100)
    look <- tidyaudit:::.pl_look(d)
    expect_identical(look$ok, c(FALSE, FALSE, TRUE))
    expect_true(look$attrs)
    expect_identical(look$form, c("vroom::vroom_dbl", "vroom::vroom_chr", ""))
    expect_identical(look$why[[3L]], "")
    expect_match(look$why[[1L]], "not in memory", fixed = TRUE)
    # A column that holds such a vector says which kind it holds.
    d$held <- structure(d$num, unit = "kg")
    d$listed <- rep(list(d$txt), 100)
    look <- tidyaudit:::.pl_look(d)
    expect_identical(look$ok, c(FALSE, FALSE, TRUE, FALSE, FALSE))
    expect_identical(look$form[4:5], c("vroom::vroom_dbl", "vroom::vroom_chr"))
    # A look that is only to know the table again by does not enter a list
    # column: of that column it says what its class and its length need.
    # Every other column it sees as the full look does.
    shallow <- tidyaudit:::.pl_look(d, deep = FALSE)
    expect_identical(shallow$ok, c(FALSE, FALSE, TRUE, FALSE, TRUE))
    expect_identical(shallow$form, c(look$form[1:4], ""))
    # What a guard goes by is the same in both: a list column's guard reads
    # none of its elements, whatever they are.
    expect_identical(look$top, c(FALSE, FALSE, TRUE, FALSE, TRUE))
    expect_identical(shallow[c("top", "top_form")], look[c("top", "top_form")])
    expect_identical(tidyaudit:::.pl_fp(d, deep = FALSE)$col_guard, tidyaudit:::.pl_fp(d)$col_guard)
    expect_identical(tidyaudit:::.pl_fp(d)$col_guard[[5L]], "list:100")
    # A list column whose own names are not in memory is not read for a guard.
    d$tagged <- stats::setNames(as.list(1:100), d$txt)
    expect_false(tidyaudit:::.pl_look(d, deep = FALSE)$top[[6L]])
    expect_identical(tidyaudit:::.pl_fp(d)$col_guard[[6L]], "\001vroom::vroom_chr")
    d$tagged <- NULL
    # A table whose list columns are all in memory has nothing said of it.
    plain <- data.frame(id = 1:3)
    plain$l <- list(1, "a", 1:3)
    expect_null(tidyaudit:::.pl_look(plain))
    expect_null(tidyaudit:::.pl_look(plain, deep = FALSE))
    # Names that are not in memory are the table's, not a column's.
    one <- readr::read_csv(I("v\noops\n"), col_types = "d", lazy = TRUE)$v
    named <- data.frame(id = 1)
    names(named) <- as.character(one)
    look <- tidyaudit:::.pl_look(named)
    expect_identical(look$ok, TRUE)
    expect_false(look$attrs)
  })
  # Once in memory the column is readable, and is still known for what it is:
  # the audit tells such a column by its form, not by its first and last value,
  # before and after.
  csv <- paste0("num\n", paste(1:100, collapse = "\n"), "\n")
  d <- readr::read_csv(I(csv), col_types = "d", lazy = TRUE)
  before <- tidyaudit:::.pl_look(d)
  guard <- tidyaudit:::.pl_fp(d)$col_guard
  invisible(d$num + 0)
  after <- tidyaudit:::.pl_look(d)
  expect_identical(before$ok, FALSE)
  expect_identical(after$ok, TRUE)
  expect_identical(after$form, before$form)
  expect_identical(tidyaudit:::.pl_fp(d)$col_guard, guard)
  expect_identical(tidyaudit:::.pl_fp(d)$col_guard, "\001vroom::vroom_dbl")
  # Another vector of the same form is known apart by where it lives.
  other <- readr::read_csv(I(csv), col_types = "d", lazy = TRUE)
  expect_false(identical(tidyaudit:::.pl_fp(other)$col_addr, tidyaudit:::.pl_fp(d)$col_addr))
})

test_that("columns another package defers are treated like a lazy reader's", {
  skip_if_not_installed("arrow")
  # arrow is not among the packages the tests declare: it is used where it
  # happens to be installed, and fetched by name so that nothing asks for it.
  arrow_table <- getExportedValue("arrow", "arrow_table")
  table <- as.data.frame(arrow_table(a = c(1.5, NA, 3), b = c("x", "y", NA), i = 1:3))
  look <- tidyaudit:::.pl_look(table)
  # A number column with a missing value and a text column are converted when
  # first read. A column arrow can hand over as it is, is in memory.
  expect_identical(look$ok, c(FALSE, FALSE, TRUE))
  expect_true(all(startsWith(look$form, "arrow::")))
})
