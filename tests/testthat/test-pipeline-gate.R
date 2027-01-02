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

test_that("a deferred vector is found wherever R keeps code, and in what an object carries", {
  skip_if_not_installed("readr")
  bad <- gate_lazy()$num
  # Whatever the audit does with a value it may read (copy it, compare it,
  # take a part of it) goes through calls, pair lists, expressions and the
  # arguments and body of a function as it goes through a list.
  holder <- function(x) NULL
  defaulted <- holder
  formals(defaulted)$x <- bad
  bodied <- holder
  body(bodied) <- call("sum", bad)
  model <- y ~ x
  model[[3L]] <- bad
  written <- expression(1, x)
  written[[2L]] <- bad
  gate_strict({
    expect_false(gate_ok(call("f", bad)))
    expect_false(gate_ok(call("f", call("g", 1, bad))))
    expect_false(gate_ok(structure(1, note = call("f", bad))))
    expect_false(gate_ok(as.call(list(as.name("f"), list(1, bad)))))
    expect_false(gate_ok(written))
    expect_false(gate_ok(as.pairlist(list(a = 1, b = bad))))
    expect_false(gate_ok(defaulted))
    expect_false(gate_ok(bodied))
    expect_false(gate_ok(model))
    expect_false(gate_ok(list(1, list(quote(x), call("f", list(bad))))))
    # What hangs on an object that is not data is still what it carries.
    expect_false(gate_ok(structure(function() 1, note = bad)))
    expect_false(gate_ok(structure(new.env(), note = bad)))
    expect_false(gate_ok(structure(quote(f(x)), note = bad)))
    expect_false(gate_ok(structure(as.pairlist(list(a = 1)), note = bad)))
    # A column that carries one, in a table.
    b <- data.frame(i = 1)
    b$x <- structure(1, note = call("f", bad))
    expect_false(gate_ok(b$x))
    expect_identical(tidyaudit:::.pl_look(b)$ok, c(TRUE, FALSE))
    expect_identical(tidyaudit:::.pl_look(b, deep = FALSE)$top, c(TRUE, FALSE))
    held <- data.frame(i = 1)
    attr(held, "made_by") <- call("f", bad)
    expect_false(tidyaudit:::.pl_attributes_in_memory(held))
  })
  expect_false(gate_ok(bad))
  # A function R has compiled keeps the code it was written as.
  quiet <- holder
  body(quiet) <- call("if", FALSE, call("sum", bad))
  compiled <- compiler::cmpfun(quiet)
  if (!gate_ok(bad)) gate_strict(expect_false(gate_ok(compiled)))
})

test_that("code and objects that hold nothing deferred are readable", {
  fit <- stats::lm(mpg ~ wt, data = datasets::mtcars)
  expect_true(gate_ok(fit))
  expect_true(gate_ok(list(fit, summary(fit))))
  expect_true(gate_ok(quote(f(1, "a", g(2:3)))))
  expect_true(gate_ok(y ~ x + log(z)))
  expect_true(gate_ok(function(x = c(1, 2), ...) x + 1))
  expect_true(gate_ok(compiler::cmpfun(function(x = 1) x + 1)))
  expect_true(gate_ok(as.pairlist(list(a = 1, b = letters))))
  expect_true(gate_ok(expression(a + 1, 2)))
  expect_true(gate_ok(structure(1:3, note = quote(f(x)), made = Sys.time())))
  held <- data.frame(id = 1:3)
  held$model <- list(fit, fit, fit)
  held$fn <- list(mean, function(x) x, sum)
  expect_null(tidyaudit:::.pl_look(held))
  # A form the gate has no rule for is not said to be readable.
  expect_false(gate_ok(compiler::compile(quote(1 + 1))))
  expect_false(gate_ok(list(1, compiler::compile(quote(1 + 1)))))
})

test_that("an expression is taken with a marker for each value that is not in memory", {
  taken <- tidyaudit:::.pl_taken_expr
  away <- tidyaudit:::.pl_is_away
  # With everything in memory it comes back as it is.
  for (whole in list(quote(f(x, a = 1, , g(y)[["b"]], function(z = 2) z)), quote(x), y ~ x + 1,
                     rlang::quo(x > 1), 3, NULL)) {
    expect_identical(taken(whole), whole)
  }

  skip_if_not_installed("readr")
  num <- gate_lazy()$num
  name <- gate_lazy(1L)$txt
  call <- quote(f(x, a = 1, , .data[["b"]] > 2))
  call$a <- num
  call[[5L]][[2L]][[3L]] <- name
  model <- y ~ x
  model[[3L]] <- num
  quo <- rlang::new_quosure(call("sum", num), globalenv())
  fun <- quote(function(x = 1) x)
  fun[[2L]]$x <- num
  held <- eval(fun)
  gate_strict({
    got <- taken(call)
    expect_true(gate_ok(got))
    expect_identical(names(got), names(call))
    expect_identical(got[[2L]], quote(x))
    expect_true(rlang::is_missing(got[[4L]]))
    expect_true(away(got$a))
    # What is known of a value without reading it: of what kind it is.
    expect_identical(got$a[c("type", "bare", "ordinary", "shown")],
                     list(type = "double", bare = TRUE, ordinary = TRUE, shown = "<value>"))
    key <- got[[5L]][[2L]][[3L]]
    expect_true(away(key))
    expect_identical(key[c("type", "bare")], list(type = "character", bare = TRUE))
    # The call it was taken from is as it was, and still holds the values.
    expect_false(gate_ok(call))
    expect_identical(typeof(call$a), "double")

    # A formula and a quosure stay what they are.
    got <- taken(model)
    expect_s3_class(got, "formula")
    expect_identical(environment(got), environment(model))
    expect_true(away(got[[3L]]))
    got <- taken(quo)
    expect_true(rlang::is_quosure(got))
    expect_identical(rlang::quo_get_env(got), globalenv())
    expect_true(away(rlang::quo_get_expr(got)[[2L]]))
    # The default of an argument, and a function that was put into the call.
    expect_true(away(taken(fun)[[2L]]$x))
    got <- taken(as.call(list(held, 1)))
    expect_true(away(got[[1L]]))
    expect_identical(got[[1L]]$shown, "<function>")

    # A table stays: its columns are asked about one by one.
    table <- data.frame(i = 1:100, v = I(num))
    expect_true(is.data.frame(taken(as.call(list(quote(nrow), table)))[[2L]]))
    # What an expression carries can be out of memory, and then it is as a whole.
    noted <- structure(quote(f(x)), note = num)
    expect_true(away(taken(noted)))
  })
  # Nested deeper than R can follow, it is one of which nothing is known.
  deep <- quote(x)
  for (i in 1:20000) deep <- call("(", deep)
  expect_true(away(taken(deep)))
  long <- quote(x)
  for (i in 1:300) long <- call("+", long, 1)
  expect_identical(taken(long), long)
})

test_that("a value that is not in memory is not asked how long it is", {
  new_text <- get0("new_lazy_character", asNamespace("vctrs"), inherits = FALSE)
  skip_if(is.null(new_text), "vctrs has no text of this kind")
  # Text that vctrs makes when something asks for it, if only for its length.
  made <- 0L
  text <- new_text(function() {
    made <<- made + 1L
    "id"
  })
  expect_false(gate_ok(text))
  taken <- tidyaudit:::.pl_taken_expr
  for (expr in list(bquote(x > .(text)), bquote(.data[[.(text)]]), bquote(c(.(text), 1)))) {
    got <- taken(expr)
    expect_false(is.null(tidyaudit:::.pl_gone(got)))
    # Whether it is a constant is asked of what a call was given as well.
    tidyaudit:::.pl_is_literal(got)
    tidyaudit:::.pl_safe_value(expr)
  }
  expect_true(tidyaudit:::.pl_safe_value(text)$bare)
  expect_identical(made, 0L)
  expect_length(text, 1L)
  expect_identical(made, 1L)
})

test_that("what hangs on the environment of a quosure does not keep it from being taken", {
  skip_if_not_installed("readr")
  num <- gate_lazy()$num
  env <- new.env()
  attr(env, "name") <- num
  taken <- function(expr) tidyaudit:::.pl_taken_expr(expr)
  gate_strict({
    quo <- rlang::new_quosure(quote(a > 1), env)
    expect_false(gate_ok(quo))
    expect_true(rlang::is_quosure(taken(quo)))
    expect_identical(rlang::quo_get_expr(taken(quo)), quote(a > 1))
    expect_true(tidyaudit:::.pl_same_env(rlang::quo_get_env(taken(quo)), env))
    # A value in it is still one that is not taken.
    held <- rlang::new_quosure(call("f", num), env)
    expect_true(tidyaudit:::.pl_is_away(rlang::quo_get_expr(taken(held))[[2L]]))
    none <- rlang::new_quosure(quote(expr = ), env)
    expect_true(rlang::quo_is_missing(taken(none)))
  })
  # One with an expression that cannot be gone through is a quosure too: who
  # asked for a condition is given one. Nested as deep as here, R gives up.
  deep <- num
  for (i in 1:20000) deep <- call("(", deep)
  got <- taken(rlang::new_quosure(deep, env))
  expect_true(rlang::is_quosure(got))
  expect_true(tidyaudit:::.pl_is_away(rlang::quo_get_expr(got)))
  expect_false(tidyaudit:::.pl_in_memory(num))
})

test_that("a function that holds a value that is not in memory is known by nothing", {
  # Telling one function from another compares what is written in them.
  skip_if_not_installed("readr")
  num <- gate_lazy()$num
  env <- new.env()
  env$between <- function(x, left, right) NULL
  formals(env$between)$left <- num
  env$plain <- function(x) x
  gate_strict({
    expect_true(tidyaudit:::.pl_is_missing(tidyaudit:::.pl_find_fn("between", env)))
    expect_identical(tidyaudit:::.pl_find_fn("plain", env), env$plain)
  })
})

test_that("a function is compared with another only when what it holds is in memory", {
  skip_if_not_installed("readr")
  # A copy that a script made of R's own function, with a default of its own.
  copy <- base::library
  formals(copy)$pos <- gate_lazy()$num
  noted <- structure(base::library, note = gate_lazy()$num)
  gate_strict({
    expect_false(tidyaudit:::.pl_is_fn(copy, base::library))
    expect_false(tidyaudit:::.pl_is_fn(noted, base::library))
    expect_false(tidyaudit:::.pl_is_fn(base::require, base::library))
    expect_true(tidyaudit:::.pl_is_fn(base::library, base::library))
  })
  # The same objects in the same places are told without a look at any.
  held <- function(...) list(at = c("a", "b"), fns = list(f = copy, ...), none = NULL)
  same <- tidyaudit:::.pl_same_objects
  gate_strict({
    expect_true(same(held(), held()))
    expect_false(same(held(), held(noted)))
    expect_false(same(held(noted), held(copy)))
    expect_false(same(list(a = copy), list(b = copy)))
    expect_false(same(list("a"), list("b")))
    expect_false(same(list(copy), copy))
  })
  # Two readings of the methods registered in this session are the same one.
  expect_true(same(tidyaudit:::.pl_registered(), tidyaudit:::.pl_registered()))
})

test_that("an environment is told by being that one, whatever hangs on it", {
  skip_if_not_installed("readr")
  num <- gate_lazy()$num
  one <- new.env()
  other <- new.env()
  attr(one, "name") <- num
  attr(other, "name") <- num
  ns <- asNamespace("tidyaudit")
  within <- tidyaudit:::.pl_env_within
  gate_strict({
    expect_true(tidyaudit:::.pl_same_env(one, one))
    expect_false(tidyaudit:::.pl_same_env(one, other))
    expect_false(within(one, ns))
    expect_true(within(ns, ns))
    inside <- new.env(parent = ns)
    attr(inside, "name") <- num
    expect_true(within(inside, ns))
    expect_true(within(new.env(parent = inside), ns))
    expect_false(within(asNamespace("stats"), ns))
    expect_false(within(globalenv(), ns))
    expect_false(within(emptyenv(), ns))
    # A function made there is the user's, by whatever name the place goes.
    expect_true(tidyaudit:::.pl_user_env(one))
  })
})

test_that("an environment is not entered, and neither is what a pointer keeps", {
  skip_if_not_installed("readr")
  # Nothing the audit does with a value goes into an environment: one is the
  # same as another only when it is that very environment. So what is kept in
  # one says nothing of whether the value that holds it can be read.
  bad <- gate_lazy()$num
  gate_strict({
    e <- new.env()
    e$v <- bad
    expect_true(gate_ok(e))
    expect_true(gate_ok(list(1, e)))
    keeper <- local({
      v <- bad
      function() v
    })
    expect_true(gate_ok(keeper))
    expect_true(gate_ok(structure(1, where = e)))
  })
  expect_false(gate_ok(bad))
})

test_that("the gate's work grows with what there is, not with how often it is shared", {
  # A list that holds itself twice over, 24 times: 25 lists, and 2^24 ways
  # through them.
  x <- list(1)
  for (i in 1:24) x <- list(x, x)
  d <- data.frame(id = 1)
  attr(d, "info") <- x
  d$held <- list(x)
  took <- numeric()
  t0 <- proc.time()[["elapsed"]]
  expect_true(gate_ok(x))
  expect_true(tidyaudit:::.pl_attributes_in_memory(d))
  expect_null(tidyaudit:::.pl_look(d))
  expect_null(tidyaudit:::.pl_look(d, deep = FALSE))
  took[[1L]] <- proc.time()[["elapsed"]] - t0
  # The same through attributes alone: a vector that carries two such vectors.
  a <- 1
  for (i in 1:24) a <- structure(1, p = a, q = a)
  carrying <- data.frame(id = 1)
  attr(carrying, "info") <- a
  carrying$x <- structure(2, more = a)
  # And one long list, held many times over: as much to walk each time.
  leaf <- vector("list", 1e4)
  held <- rep(list(leaf), 2e4)
  keeping <- data.frame(id = 1)
  attr(keeping, "info") <- held
  t0 <- proc.time()[["elapsed"]]
  expect_true(gate_ok(a))
  expect_null(tidyaudit:::.pl_look(carrying))
  expect_null(tidyaudit:::.pl_look(carrying, deep = FALSE))
  expect_true(gate_ok(held))
  expect_true(tidyaudit:::.pl_attributes_in_memory(keeping))
  expect_null(tidyaudit:::.pl_look(keeping, deep = FALSE))
  took[[2L]] <- proc.time()[["elapsed"]] - t0
  # CRAN runs this under valgrind and the like too, where anything takes long.
  skip_on_cran()
  expect_lt(max(took), 1)
})

test_that("what two columns share is counted for each of them", {
  skip_if_not_installed("readr")
  bad <- gate_lazy()$num
  shared <- list(list(bad))
  for (i in 1:12) shared <- list(shared, shared)
  fine <- list(list(1))
  for (i in 1:12) fine <- list(fine, fine)
  b <- data.frame(i = 1)
  b$p <- list(shared)
  b$f <- list(fine)
  b$q <- list(shared)
  b$g <- list(fine)
  # And once more with more ways through the lists than the gate walks before
  # it starts to remember where it has been (2^18), and the deferred vector
  # behind all of them: what one column's look remembers is not what the next
  # column's look has seen.
  many <- list(list(1))
  for (i in 1:18) many <- list(many, many)
  late <- list(many, list(bad))
  b2 <- data.frame(i = 1)
  b2$p <- list(late)
  b2$q <- list(late)
  b2$f <- list(many)
  gate_strict({
    look <- tidyaudit:::.pl_look(b)
    expect_identical(look$ok, c(TRUE, FALSE, TRUE, FALSE, TRUE))
    expect_false(gate_ok(list(shared, shared)))
    expect_true(gate_ok(list(fine, fine)))
    expect_identical(tidyaudit:::.pl_look(b2)$ok, c(TRUE, FALSE, FALSE, TRUE))
    expect_false(gate_ok(list(late, late)))
    expect_true(gate_ok(list(many, many)))
  })
})

test_that("a table R keeps in a wrapper is looked at like any other", {
  skip_if_not_installed("readr")
  # R wraps a list of 64 elements or more whose names are changed while
  # something else holds it. A table is such a list.
  wide <- function(lazy) {
    csv <- paste0(paste0("c", 1:70, collapse = ","), "\n", paste(rep("oops", 70), collapse = ","), "\n")
    readr::read_csv(I(csv), col_types = strrep("c", 70), lazy = lazy)
  }
  d <- wide(TRUE)
  e <- d
  names(e) <- toupper(names(e))
  gate_strict({
    expect_false(gate_ok(e))
    look <- tidyaudit:::.pl_look(e)
    expect_false(any(look$ok))
    expect_true(look$attrs)
    expect_false(any(tidyaudit:::.pl_look(e, deep = FALSE)$top))
    expect_identical(tidyaudit:::.pl_cols_ok(e, c("C1", "C70")), c(FALSE, FALSE))
  })
  # In memory, a wrapped table is as readable as the one it wraps.
  full <- wide(FALSE)
  again <- full
  names(again) <- toupper(names(again))
  expect_true(gate_ok(again))
  expect_null(tidyaudit:::.pl_look(again))
  # What is no list at all has no element that is said to be readable.
  expect_false(any(tidyaudit:::.pl_look(quote(f(x, y)))$ok))
  expect_null(tidyaudit:::.pl_look(NULL))
})

test_that("how large a table is, and what it is grouped by, is not asked of its class", {
  skip_if_not_installed("readr")
  # A class whose every method that R would ask here ends the test.
  table <- .BaseNamespaceEnv[[".__S3MethodsTable__."]]
  asked <- c("dim", "length", "names", "[[", "[")
  on.exit(rm(list = intersect(paste0(asked, ".pl_asked"), names(table)), envir = table), add = TRUE)
  for (generic in asked) {
    registerS3method(generic, "pl_asked", function(x, ...) stop("asked"), envir = baseenv())
  }
  cells <- list(id = 1:4, num = gate_lazy(4L)$num, g = c("a", "a", "b", "b"))
  groups <- dplyr::group_data(dplyr::group_by(data.frame(g = cells$g), g))
  x <- structure(cells, row.names = 1:4, groups = groups,
                 class = c("pl_asked", "grouped_df", "tbl_df", "tbl", "data.frame"))
  gate_strict({
    expect_error(nrow(x), "asked")
    expect_identical(tidyaudit:::.pl_nrow(x), 4L)
    expect_identical(tidyaudit:::.pl_ncol(x), 3L)
    expect_identical(tidyaudit:::.pl_names(x), c("id", "num", "g"))
    expect_identical(tidyaudit:::.pl_groups(x), "g")
    expect_identical(tidyaudit:::.pl_groups(data.frame(g = 1)), character())
    # One that says it is grouped, and has lost what by.
    expect_identical(tidyaudit:::.pl_groups(structure(x, groups = NULL)), character())
    expect_identical(tidyaudit:::.pl_cols_ok(x), c(TRUE, FALSE, TRUE))
    expect_identical(tidyaudit:::.pl_cols_ok(x, c("num", "g")), c(FALSE, TRUE))
    fp <- tidyaudit:::.pl_fp(x)
    expect_identical(fp$nrow, 4L)
    expect_named(fp$col_addr, c("id", "num", "g"))

    # What is handed on to code that may ask is a table that has no such class,
    # and no column that is not in memory.
    part <- tidyaudit:::.pl_part(x)
    expect_s3_class(part, c("grouped_df", "tbl_df", "tbl", "data.frame"), exact = TRUE)
    expect_identical(dim(part), c(4L, 2L))
    expect_identical(names(part), c("id", "g"))
    expect_identical(dplyr::group_vars(part), "g")
  })
  # One that is in memory is handed on as it is.
  whole <- structure(cells[c("id", "g")], row.names = 1:4, class = c("pl_asked", "data.frame"))
  expect_true(rlang::is_reference(tidyaudit:::.pl_part(whole), whole))

  # A column that is a table, a matrix or a list is known by its rows, and is
  # not asked for them either.
  inner <- structure(list(v = 1:4), row.names = 1:4, class = c("pl_asked", "data.frame"))
  guard <- function(col) tidyaudit:::.pl_value_guard(col, 4L)
  expect_identical(guard(inner), "pl_asked:4")
  expect_identical(guard(structure(list(1, 2, 3, 4), class = "pl_asked")), "pl_asked:4")
  expect_identical(guard(matrix(1:8, nrow = 4L)), "matrix:4")
  expect_identical(guard(structure(1:8, dim = c(4L, 2L), class = "pl_asked")), "pl_asked:4")
})

test_that("nothing a package deferred is in memory once the session is closing", {
  skip_if_not_installed("readr")
  closing <- tidyaudit:::.pl_gate_closing
  on.exit(closing(FALSE), add = TRUE)
  d <- readr::read_csv(I("a,b\n1,2\n3,4\n"), col_types = "dd", lazy = TRUE)
  invisible(d$a + d$b)
  own <- data.frame(id = 1:3, t = as.character(c(1.5, 2.5, 3.5)))
  expect_true(gate_ok(d))
  expect_false(closing(TRUE))
  # The values are there. What they are made of may not be, by then, and only
  # the package could say.
  expect_false(gate_ok(d$a))
  expect_false(tidyaudit:::.pl_values_in_memory(d$a))
  expect_identical(tidyaudit:::.pl_look(d)$ok, c(FALSE, FALSE))
  # What R keeps itself is as it was.
  expect_true(gate_ok(own))
  expect_true(tidyaudit:::.pl_values_in_memory(own$t))
  expect_true(closing(FALSE))
  expect_true(gate_ok(d))
})

test_that("the class of a value is asked about before it is read", {
  skip_if_not_installed("readr")
  # A class is text, and text can be kept in a vector that is not in memory.
  cls <- readr::read_csv(I("c\ndata.frame\n"), col_types = "c", lazy = TRUE)$c
  odd <- structure(list(a = 1), class = cls)
  expect_false(tidyaudit:::.pl_class_in_memory(odd))
  expect_false(tidyaudit:::.pl_is_df(odd))
  expect_true(tidyaudit:::.pl_any_table(odd))
  expect_true(tidyaudit:::.pl_any_table(data.frame(a = 1)))
  expect_false(tidyaudit:::.pl_any_table(list(a = 1)))
  expect_true(tidyaudit:::.pl_class_in_memory(data.frame(a = 1)))
  expect_true(tidyaudit:::.pl_is_df(data.frame(a = 1)))
  expect_false(tidyaudit:::.pl_is_df(list(a = 1)))
  expect_false(tidyaudit:::.pl_any_table(structure(1, class = cls)))
  expect_true(tidyaudit:::.pl_class_in_memory(NULL))
  # A list whose elements are handed out as they are, and one that is none.
  expect_true(tidyaudit:::.pl_plain_list(list(1, 2)))
  expect_true(tidyaudit:::.pl_plain_list(data.frame(a = 1)))
  expect_false(tidyaudit:::.pl_plain_list(1:3))
  expect_false(tidyaudit:::.pl_plain_list(pairlist(a = 1)))
})

test_that("a deferred column is told from another by what its package keeps in it", {
  skip_if_not_installed("readr")
  ref_to <- function(x) tidyaudit:::.pl_handle_ref(x)
  is_it <- function(x, ref) tidyaudit:::.pl_handle_is(x, ref)
  gate_strict({
    d <- gate_lazy()
    e <- gate_lazy()
    ref <- ref_to(d$num)
    # A reference that keeps nothing alive.
    expect_identical(typeof(ref), "weakref")
    expect_true(is_it(d$num, ref))
    # Another column of the same table, and the same column of another one.
    expect_false(is_it(d$txt, ref))
    expect_false(is_it(e$num, ref))
    # Under an attribute, and in the text R would make of it.
    expect_true(is_it(structure(d$num, unit = "kg"), ref))
    expect_true(is_it(as.character(d$num), ref))
    # A vector no package deferred has no handle, and neither has a list,
    # whatever it holds.
    for (x in list(c(1, 2), as.character(runif(100)), 1:100, list(d$num), NULL)) {
      expect_null(ref_to(x))
      expect_identical(is_it(x, ref), NA)
    }
    # Nothing to compare with is no match.
    expect_false(is_it(d$num, NULL))
    # And nothing was read.
    expect_false(gate_ok(d$num))
    expect_false(gate_ok(d$txt))
  })
  # Read in full, it is still the column it was.
  csv <- paste0("num,txt\n", paste(1:100, sprintf("t%d", 1:100), sep = ",", collapse = "\n"), "\n")
  full <- readr::read_csv(I(csv), col_types = "dc", lazy = TRUE)
  num <- ref_to(full$num)
  txt <- ref_to(full$txt)
  invisible(order(full$num))
  invisible(order(full$txt))
  expect_true(gate_ok(full))
  expect_true(is_it(full$num, num))
  expect_true(is_it(full$txt, txt))
})

test_that("what a column carries does not say which column it is", {
  skip_if_not_installed("readr")
  values_ok <- function(x) tidyaudit:::.pl_values_in_memory(x)
  gate_strict({
    d <- gate_lazy()
    shops <- structure(c(2L, 1L, 2L), levels = d$txt, class = "factor")
    # Any number of factors can have the very same levels.
    expect_null(tidyaudit:::.pl_handle_ref(shops))
    expect_identical(tidyaudit:::.pl_handle_is(shops, tidyaudit:::.pl_handle_ref(d$txt)), NA)
    # Its codes can be taken, and its levels were not read.
    expect_false(gate_ok(shops))
    expect_true(values_ok(shops))
    expect_identical(.subset2(shops, 3L), 2L)
    expect_false(gate_ok(d$txt))
    # A column that is not in memory, as it is and in forms of R's own.
    for (x in list(d$num, d$txt, structure(d$num, unit = "kg"), as.character(d$num))) {
      expect_false(values_ok(x))
    }
    expect_true(all(vapply(list(1:3, letters, as.character(runif(3)), sort(runif(100))),
                           values_ok, logical(1L))))
    # Of a list no value is taken at all.
    expect_false(values_ok(list(1, 2)))
    expect_false(values_ok(NULL))
  })
  full <- readr::read_csv(I("num\n1\n2\n3\n"), col_types = "d", lazy = TRUE)
  invisible(order(full$num))
  expect_true(values_ok(full$num))
})

test_that("the values that say which column it is are taken without a look at its class", {
  skip_if_not_installed("readr")
  # A class can be text that is not in memory. To ask such a column for its
  # length is to look for a method, and that reads the class.
  asked <- 0L
  registerS3method("length", "pl_unread_class", function(x) asked <<- asked + 1L,
                   envir = baseenv())
  cls <- readr::read_csv(I("c\npl_unread_class\n"), col_types = "c", lazy = TRUE)$c
  odd <- structure(c(1, 2), class = cls)
  expect_false(gate_ok(odd))
  asked <- 0L
  expect_match(tidyaudit:::.pl_ends(odd, 2L), "^[0-9a-f]{32}$")
  expect_identical(asked, 0L)
})

test_that("a date-time kept as its parts is asked for none that is not in memory", {
  skip_if_not_installed("readr")
  guard <- function(x) tidyaudit:::.pl_value_guard(x, 100L)
  when <- as.POSIXlt(as.POSIXct(1:100, origin = "1970-01-01", tz = "UTC"))
  expect_match(guard(when), "^[0-9a-f]{32}$")
  parts <- unclass(when)
  parts$sec <- gate_lazy()$num
  class(parts) <- class(when)
  gate_strict({
    expect_identical(guard(parts), tidyaudit:::.pl_unread_guard)
    expect_false(gate_ok(parts))
  })
})

test_that("the forms R itself keeps a vector in are told by name", {
  own <- function(x) tidyaudit:::.pl_own_form(x)
  expect_identical(own(1:100), "compact_intseq")
  expect_identical(own(as.character(runif(100))), "deferred_string")
  for (x in list(c(1, 2), letters, list(1:3), data.frame(a = 1), NULL, globalenv())) {
    expect_identical(own(x), "")
  }
  # Text made from numbers lets go of them once all of it was read, also when
  # a copy that is put off holds it.
  alone <- function(x) tidyaudit:::.pl_text_alone(x)
  text <- as.character(runif(100))
  copy <- structure(text, unit = "kg")
  expect_false(alone(text))
  expect_false(alone(copy))
  invisible(order(text))
  expect_true(alone(text))
  expect_true(alone(copy))
  for (x in list(c(1, 2), letters, 1:100, structure(runif(100), unit = "kg"), list(text), NULL)) {
    expect_false(alone(x))
  }
  skip_if_not_installed("readr")
  # A package's own form is none of R's.
  gate_strict({
    expect_identical(own(gate_lazy()$num), "")
    expect_false(alone(gate_lazy()$txt))
  })
})
