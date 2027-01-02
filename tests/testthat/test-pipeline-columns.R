# -- When two columns are the same column -------------------------------------
#
# R gives the place of a vector that is gone to another one, and in a loop
# over files that is soon a column of the next file. A column is the same
# column only if it is the same vector, wherever it lives.

# Runs `code` while there is a run that holds nothing but its record of the
# deferred columns it has met.
pl_stamping <- function(code) {
  here <- tidyaudit:::.pl
  before <- here$session
  on.exit(here$session <- before)
  here$session <- new.env(parent = emptyenv())
  here$session$stamps <- new.env(parent = emptyenv())
  here$session$stamp_seq <- 0L
  force(code)
}

# A file of 100 rows read lazily, every value of which can be read.
pl_lazy_full <- function(from = 0) {
  readr::read_csv(I(paste0("num,txt\n", paste(from + 1:100, sprintf("t%d", from + 1:100), sep = ",",
                                              collapse = "\n"), "\n")),
                  col_types = "dc", lazy = TRUE)
}

test_that("a deferred column that lives where another one did is not taken for it", {
  skip_if_not_installed("readr")
  form <- "vroom::vroom_dbl"
  # The guard of a column, all of them living in one and the same place.
  guard <- function(x, n = 100L, as = form) tidyaudit:::.pl_stamp(x, "one place", n, as)
  pl_stamping({
    one <- pl_lazy_full()
    two <- pl_lazy_full()
    first <- guard(one$num)
    expect_identical(guard(one$num), first)
    second <- guard(two$num)
    expect_false(identical(second, first))
    # A column keeps its number once it was read.
    invisible(two$num + 0)
    expect_true(tidyaudit:::.pl_in_memory(two$num))
    expect_identical(guard(two$num), second)
    # A column in no package's form is none of those the record is about.
    expect_null(guard(c(1, 2), as = NULL))
    expect_identical(guard(two$num), second)
  })
  # Outside a run there is no record: the form alone, as for any two columns
  # of one kind.
  expect_identical(guard(pl_lazy_full()$num), paste0("\001", form))
})

test_that("a column that let go of its handle is known by its first and last value", {
  skip_if_not_installed("arrow")
  # arrow lets go of what a column was made from once all of it was read. It
  # is fetched by name: see above.
  arrow_table <- getExportedValue("arrow", "arrow_table")
  read <- function(v) as.data.frame(arrow_table(v = v))$v
  guard <- function(x) tidyaudit:::.pl_stamp(x, "one place", 3L, "arrow::array_dbl_vector")
  full <- function(x) {
    invisible(rev(x))
    invisible(x + 0)
    expect_true(tidyaudit:::.pl_in_memory(x))
    x
  }
  pl_stamping({
    one <- read(c(1.5, NA, 3))
    first <- guard(one)
    full(one)
    skip_if_not(is.na(tidyaudit:::.pl_handle_is(one, NULL)), "this arrow keeps its handle")
    expect_identical(guard(one), first)
    # Another one that was read before the audit saw it, in the same place.
    two <- full(read(c(2.5, NA, 4)))
    second <- guard(two)
    expect_false(identical(second, first))
    expect_identical(guard(two), second)
    # And one that was not read.
    expect_false(guard(read(c(2.5, NA, 4))) %in% c(first, second))
  })
})

test_that("a copy that holds no deferred column is not taken for one that did", {
  skip_if_not_installed("readr")
  # Given an attribute, a vector of this length is a copy that R puts off.
  labelled <- function(x) structure(x, label = "answer")
  guard <- function(x, as = NULL) tidyaudit:::.pl_stamp(x, "one place", 100L, as)
  form <- "vroom::vroom_dbl"
  pl_stamping({
    d <- pl_lazy_full()
    copy <- labelled(d$num)
    plain <- labelled(as.numeric(1:100))
    skip_if_not(identical(tidyaudit:::.pl_own_form(copy), "wrap_real"), "R makes the copy at once")
    expect_identical(tidyaudit:::.pl_own_form(plain), "wrap_real")
    first <- guard(copy, form)
    # Another copy lives where that one did. Of the values of the first nothing
    # was seen, and nothing says that this is it.
    expect_null(guard(plain))
    expect_identical(guard(copy, form), first)
    # Once they were seen it is known by them, should R let go of what it holds.
    invisible(d$num + 0)
    expect_true(tidyaudit:::.pl_in_memory(copy))
    expect_identical(guard(copy, form), first)
    expect_identical(guard(plain), first)
    expect_null(guard(labelled(as.numeric(2:101))))
    # The text of the same numbers is another column.
    expect_false(identical(guard(as.character(d$num), form), first))
  })
})

test_that("factors that have the same levels, not read, are columns of their own", {
  skip_if_not_installed("readr")
  guard <- function(x) tidyaudit:::.pl_stamp(x, "one place", 100L, "vroom::vroom_chr")
  shops <- function(codes, levels) structure(codes, levels = levels, class = "factor")
  codes <- rep(1:4, 25L)
  pl_stamping({
    levels <- pl_lazy_full()$txt
    one <- shops(codes, levels)
    two <- shops(rev(codes), levels)
    first <- guard(one)
    expect_identical(guard(one), first)
    second <- guard(two)
    expect_false(identical(second, first))
    expect_false(tidyaudit:::.pl_in_memory(levels))
    # Reading the levels does not make it another column.
    invisible(order(levels))
    expect_true(tidyaudit:::.pl_in_memory(two))
    expect_identical(guard(two), second)
    # The same codes for other levels do.
    others <- pl_lazy_full(from = 500)$txt
    invisible(order(others))
    expect_false(identical(guard(shops(rev(codes), others)), second))
  })
})

test_that("text made from numbers is the same column before and after it was read", {
  # R makes the text of each number when it is asked for it, and lets go of
  # the numbers once it has made all of it.
  made <- function(x) as.character(x)
  read <- function(x) invisible(order(x))
  own <- function(x) tidyaudit:::.pl_own_form(x)
  guard <- function(x) tidyaudit:::.pl_value_guard(x, 100L)
  num <- 1:100 + 0.5
  for (text in list(made(num), structure(made(num), unit = "kg"), made(1:100))) {
    before <- guard(text)
    read(text)
    expect_identical(guard(text), before)
  }
  expect_false(identical(guard(made(num)), guard(made(rev(num)))))

  skip_if_not_installed("readr")
  pl_stamping({
    d <- pl_lazy_full()
    d$text <- made(d$num)
    before <- tidyaudit:::.pl_fp(d)$col_guard
    # The numbers were not read, and the text is known by their handle.
    expect_false(tidyaudit:::.pl_in_memory(d$num))
    expect_match(before, "^\001vroom::")
    read(d$text)
    # It is now plain text as far as the gate can tell, and the same column.
    expect_null(tidyaudit:::.pl_look(d["text"]))
    expect_identical(own(d$text), "deferred_string")
    expect_identical(tidyaudit:::.pl_fp(d)$col_guard, before)
    # From here on its first and last value are known too: other text in its
    # place is another column.
    at <- rlang::obj_address(d$text)
    other <- made(num)
    expect_null(tidyaudit:::.pl_stamp(other, at, 100L))
  })
})

test_that("a column is not given the name, or the numbers, of one that lived where it does", {
  value <- data.frame(now = c(1, NA, 3))
  fp <- tidyaudit:::.pl_fp(value)
  s <- new.env()
  s$opts <- tidyaudit:::.pl_default_opts()
  s$col_seq <- 1L
  s$late <- new.env()
  s$colprof <- list2env(list(c1 = list(type = "numeric", kind = "num", n_na = 99L)))
  # An input that is gone, whose column `then` lived where `now` lives.
  input <- function(guard) {
    list(nrow = 3L, ncol = 1L, cols = "c1", col_names = "then", n_na = 99,
         col_addr = c(then = unname(fp$col_addr)), col_guard = guard)
  }
  step <- function(cols) {
    list(nrow = 3L, ncol = 1L, cols = cols, col_names = "now", n_na = 1,
         col_addr = fp$col_addr, col_guard = fp$col_guard)
  }
  s$nodes <- list(n1 = input("another column"))
  made <- tidyaudit:::.pl_profile(s, value, fp, "n1")
  expect_false(identical(made$cols, "c1"))
  expect_identical(s$colprof[[made$cols]]$n_na, 1L)
  changes <- tidyaudit:::.pl_changes(s, s$nodes$n1, step(made$cols))
  expect_length(changes$renamed, 0L)
  expect_identical(c(changes$added, changes$removed), c("now", "then"))
  # When it is that very column it has its numbers, and got another name.
  s$nodes <- list(n1 = input(fp$col_guard))
  made <- tidyaudit:::.pl_profile(s, value, fp, "n1")
  expect_identical(made$cols, "c1")
  changes <- tidyaudit:::.pl_changes(s, s$nodes$n1, step("c1"))
  expect_identical(changes$renamed, list(list(from = "then", to = "now")))
  expect_length(c(changes$added, changes$removed), 0L)
})

test_that("in a loop over files each step has the file, and the numbers, of its own turn", {
  skip_on_cran()
  skip_if_not_installed("readr")
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  # How many amounts are missing in each file.
  holes <- c(0L, 0L, 3L, 0L, 5L, 0L, 9L, 2L, 0L, 7L, 0L, 0L)
  months <- file.path(dir, sprintf("m%02d", seq_along(holes)))
  # Fetched by name: arrow is not among the packages the tests declare.
  parquet <- if (rlang::is_installed("arrow")) getExportedValue("arrow", "write_parquet")
  for (i in seq_along(holes)) {
    amount <- 100 * i + 1:40
    amount[1L + seq_len(holes[[i]])] <- NA
    month <- data.frame(region = c("north", "south"), amount = amount)
    utils::write.csv(month, paste0(months[[i]], ".csv"), row.names = FALSE, na = "")
    if (!is.null(parquet)) parquet(month, paste0(months[[i]], ".parquet"))
  }
  # Read by the script, and by code of the user's that the audit does not follow.
  read <- readr::read_csv
  helper <- function(lazy) function(m) read(paste0(m, ".csv"), col_types = "cd", lazy = lazy)
  ways <- list(
    lazy = "readr::read_csv(paste0(m, '.csv'), col_types = 'cd', lazy = TRUE)",
    eager = "readr::read_csv(paste0(m, '.csv'), col_types = 'cd', lazy = FALSE)",
    lazy_helper = "lazily(m)", eager_helper = "eagerly(m)"
  )
  if (!is.null(parquet)) ways$arrow <- "arrow::read_parquet(paste0(m, '.parquet'))"
  for (way in names(ways)) {
    env <- pl_env()
    env$months <- months
    env$lazily <- helper(TRUE)
    env$eagerly <- helper(FALSE)
    path <- pl_script(c(
      "for (m in months) {", paste("  d <-", ways[[way]]),
      "  total <- dplyr::summarise(d, total = sum(amount, na.rm = TRUE), .by = region)",
      # The table is gone, and its place is free for the next one.
      "  rm(d)", "  gc()", "}"
    ))
    audit <- suppressWarnings(suppressMessages(
      audit_pipeline(path, env = env, open = FALSE, quiet = TRUE)
    ))
    unlink(path)
    expect_length(audit$notes, 0L)
    steps <- unname(Filter(function(n) identical(n$op, "summarise"), audit$nodes))
    given <- lapply(steps, function(n) audit$nodes[[n$parents[[1L]]]])
    expect_length(steps, length(holes))
    if (!grepl("helper", way)) {
      from <- vapply(given, function(n) basename(audit$files[[n$file]]$display), character(1L))
      expect_identical(sub("[.].*", "", from), basename(months), label = paste(way, "files"))
    }
    # What is said of a table, and of the step made from it, is what is in
    # the file. A column that was not in memory has no count.
    missing <- vapply(given, function(n) {
      p <- audit$columns[[n$cols[[match("amount", n$col_names)]]]]
      if (pl_ne(p)) NA_integer_ else as.integer(p$n_na)
    }, integer(1L))
    told <- !is.na(missing)
    expect_identical(missing[told], holes[told], label = paste(way, "missing values"))
    flagged <- vapply(Filter(function(f) identical(f$code, "na_rm"), audit$flags),
                      `[[`, character(1L), "node")
    ids <- vapply(steps, `[[`, character(1L), "id")
    expect_setequal(match(flagged, ids), which(holes > 0L))
  }
})

test_that("what is said of a cleaned column is not what was in one that lived there before", {
  skip_on_cran()
  skip_if_not_installed("readr")
  # A survey, one column for each question, in which 99 stands for no answer.
  # Every other question is cleaned, and then a function is called for each.
  questions <- 16L
  survey <- as.data.frame(lapply(seq_len(questions), function(q) {
    replace(100 * q + 1:100, 1L + seq_len(q), 99)
  }), col.names = sprintf("q%02d", seq_len(questions)))
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  utils::write.csv(survey, file, row.names = FALSE)
  for (lazy in c(TRUE, FALSE)) {
    env <- pl_env()
    env$file <- file
    env$lazy <- lazy
    audit <- pl_run(c(
      "survey <- readr::read_csv(file, show_col_types = FALSE, lazy = lazy)",
      "for (q in names(survey)[c(FALSE, TRUE)]) survey[[q]][survey[[q]] == 99] <- NA",
      "one <- function(answer, name) {", "  attr(answer, 'label') <- name", "  d <- data.frame(answer)",
      "  a <- dplyr::mutate(d, question = name)", "  b <- dplyr::arrange(a, answer)",
      "  dplyr::relocate(a, question)", "}", "for (q in names(survey)) { gc(); one(survey[[q]], q) }"
    ), env = env)
    expect_length(audit$notes, 0L)
    asked <- unname(Filter(function(n) identical(n$op, "mutate"), audit$nodes))
    expect_length(asked, questions)
    missing <- vapply(asked, function(n) {
      p <- audit$columns[[n$cols[[match("answer", n$col_names)]]]]
      if (pl_ne(p)) NA_integer_ else as.integer(p$n_na)
    }, integer(1L))
    cleaned <- seq_len(questions) %% 2L == 0L
    # A question that was not cleaned and not read either has no count.
    expect_identical(missing[cleaned], which(cleaned), label = paste("lazy =", lazy))
    expect_true(all(missing[!cleaned] %in% c(0L, NA)), label = paste("lazy =", lazy))
  }
})

test_that("tables whose factors have the levels of one table read lazily have their own numbers", {
  skip_on_cran()
  skip_if_not_installed("readr")
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  names <- sprintf("shop%03d", 1:200)
  holes <- c(0L, 4L, 0L, 7L, 1L, 0L, 0L, 9L, 0L, 2L, 0L, 5L)
  months <- file.path(dir, sprintf("m%02d.csv", seq_along(holes)))
  utils::write.csv(data.frame(shop = names), file.path(dir, "shops.csv"), row.names = FALSE)
  for (i in seq_along(holes)) {
    shop <- c(names[i], rep(names[c(5, 80, 120, 60)], length.out = 58L), names[200L - i])
    shop[1L + seq_len(holes[[i]])] <- NA
    utils::write.csv(data.frame(shop = shop, amount = 60:1), months[[i]], row.names = FALSE)
  }
  env <- pl_env()
  env$dir <- dir
  env$months <- months
  audit <- pl_run(c(
    "shops <- readr::read_csv(file.path(dir, 'shops.csv'), col_types = 'c', lazy = TRUE)",
    "o <- order(shops$shop)", "for (m in months) {",
    "  d <- readr::read_csv(m, col_types = readr::cols(shop = readr::col_factor(levels = shops$shop)), lazy = FALSE)",
    "  x <- d[order(d$amount), ]", "  k <- dplyr::filter(x, amount > 0)", "  rm(d, x)", "  gc()", "}"
  ), env = env)
  expect_length(audit$notes, 0L)
  kept <- unname(Filter(function(n) identical(n$op, "filter"), audit$nodes))
  expect_length(kept, length(holes))
  given <- lapply(kept, function(n) audit$nodes[[n$parents[[1L]]]])
  missing <- vapply(given, function(n) {
    p <- audit$columns[[n$cols[[match("shop", n$col_names)]]]]
    if (pl_ne(p)) NA_integer_ else as.integer(p$n_na)
  }, integer(1L))
  expect_identical(missing, holes)
})

test_that("a script that reads the text it made of numbers did not change its table", {
  skip_if_not_installed("readr")
  for (lazy in c(TRUE, FALSE)) {
    audit <- pl_run(c(
      sprintf(paste0("d <- readr::read_csv(I(paste0('num\\n', paste(1:100 + 0.5, collapse = '\\n'), ",
                     "'\\n')), col_types = 'd', lazy = %s)"), lazy),
      "d <- dplyr::mutate(d, text = as.character(num))", "o <- order(d$text)",
      "e <- dplyr::filter(d, num > 0)"
    ))
    ops <- unname(vapply(audit$nodes, `[[`, character(1L), "op"))
    expect_identical(ops, c("read_csv", "mutate", "filter"), label = paste("lazy =", lazy))
  }
})

test_that("what an audit holds is data, and refers to nothing of the script's", {
  skip_if_not_installed("readr")
  audit <- pl_run(c(sprintf("d <- %s", pl_lazy_wide()), "k <- dplyr::filter(d, id > 5)",
                    "s <- dplyr::mutate(d, text = as.character(id))"))
  kinds <- character()
  walk <- function(x) {
    kinds <<- union(kinds, typeof(x))
    if (is.list(x)) for (el in unclass(x)) walk(el)
  }
  walk(audit)
  expect_true(all(kinds %in% c("list", "character", "double", "integer", "logical", "NULL")))
})
