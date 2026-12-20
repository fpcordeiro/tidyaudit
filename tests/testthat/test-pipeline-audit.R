# Pipeline audit (prototype): tracing unmodified scripts.

pl_script <- function(lines, dir = tempdir()) {
  path <- tempfile("pl-", tmpdir = dir, fileext = ".R")
  writeLines(lines, path)
  path
}

pl_run <- function(lines, ...) {
  path <- pl_script(lines)
  on.exit(unlink(path), add = TRUE)
  suppressWarnings(suppressMessages(
    audit_pipeline(path, open = FALSE, quiet = TRUE, ...)
  ))
}

# Scripts are sourced into a child of the global environment, as a user's
# would be: an environment that inherits from a namespace resolves `::` and
# imported verbs before it ever reaches the search path.
pl_env <- function() new.env(parent = globalenv())

pl_named <- function(audit, name, version = NULL) {
  hits <- Filter(function(n) {
    identical(n$name, name) && (is.null(version) || identical(n$version, version))
  }, audit$nodes)
  if (length(hits)) hits[[length(hits)]] else NULL
}

pl_codes <- function(audit) vapply(audit$flags, `[[`, character(1L), "code")

pl_clean <- function() {
  is.null(tidyaudit:::.pl$session) && !("tidyaudit:shims" %in% search())
}

# Ends an audit a test started by hand and did not get to finish, so that a
# failure in one test cannot take the following ones down with it.
pl_end <- function() {
  s <- tidyaudit:::.pl$session
  if (!is.null(s)) try(tidyaudit:::.pl_finish(s), silent = TRUE)
  invisible(NULL)
}

test_that("pipes, nested calls and namespaced verbs become a lineage graph", {
  audit <- pl_run(c(
    "raw <- data.frame(id = 1:6, g = c('a', 'a', 'b', 'b', 'c', 'c'), x = c(1, 5, 3, NA, 9, 2))",
    "kept <- raw |> dplyr::filter(x > 1) |> dplyr::mutate(y = x * 2)",
    "agg <- dplyr::summarise(dplyr::group_by(kept, g), total = sum(y))"
  ))
  expect_s3_class(audit, "pipeline_audit")
  expect_true(pl_clean())

  ops <- vapply(audit$nodes, `[[`, character(1L), "op")
  expect_equal(unname(ops), c("data.frame", "filter", "mutate", "group_by", "summarise"))

  raw <- pl_named(audit, "raw")
  kept <- pl_named(audit, "kept")
  agg <- pl_named(audit, "agg")
  expect_equal(raw$class, "source")
  expect_equal(kept$op, "mutate")
  expect_equal(kept$nrow, 4L)
  expect_equal(agg$op, "summarise")

  # mutate <- filter <- raw, and summarise <- group_by <- kept
  filter_node <- audit$nodes[[kept$parents[[1L]]]]
  expect_equal(filter_node$op, "filter")
  expect_equal(filter_node$parents, raw$id)
  expect_equal(audit$nodes[[agg$parents[[1L]]]]$parents, kept$id)
  expect_equal(filter_node$label, "filter(x > 1)")
})

test_that("an audited run leaves results and the random stream untouched", {
  lines <- c(
    "set.seed(42)",
    "a <- data.frame(id = 1:50, v = runif(50))",
    "b <- dplyr::bind_rows(a, a[sample(50, 5), ])",
    "d <- dplyr::filter(b, runif(dplyr::n()) < 0.7)",
    "e <- dplyr::left_join(d, data.frame(id = 1:25, w = rnorm(25)), by = 'id')",
    "after <- runif(3)"
  )
  path <- pl_script(lines)
  on.exit(unlink(path), add = TRUE)

  plain <- pl_env()
  source(path, local = plain)
  audited <- pl_env()
  suppressMessages(audit_pipeline(path, env = audited, open = FALSE, quiet = TRUE))

  expect_setequal(ls(audited), ls(plain))
  for (nm in ls(plain)) {
    expect_identical(get(nm, audited), get(nm, plain), info = nm)
  }
})

test_that("arguments are never evaluated a second time", {
  env <- pl_env()
  env$n_calls <- 0L
  path <- pl_script(c(
    "make <- function() { n_calls <<- n_calls + 1L; data.frame(k = 1:3) }",
    "both <- dplyr::bind_rows(make(), data.frame(k = 4:5))",
    "kept <- dplyr::filter(make(), k > 1)"
  ))
  on.exit(unlink(path), add = TRUE)
  suppressMessages(audit_pipeline(path, env = env, open = FALSE, quiet = TRUE))
  expect_equal(env$n_calls, 2L)
})

test_that("joins are diagnosed and flagged", {
  audit <- pl_run(c(
    "orders <- data.frame(id = 1:6, cust = c('a', 'b', 'b', 'c', 'A ', 'z'), amount = 1:6)",
    "custs <- data.frame(cust = c('a', 'b', 'b', 'c'), region = c('N', 'S', 'S', 'E'))",
    "joined <- dplyr::left_join(orders, custs, by = 'cust')"
  ))
  joined <- pl_named(audit, "joined")
  d <- joined$diag
  expect_equal(d$type, "left_join")
  expect_equal(d$relation, "many-to-many")
  expect_equal(d$n_only_x, 2L)
  expect_equal(d$n_out, 8L)
  expect_equal(d$recoverable$n_keys, 1L)
  expect_equal(joined$parents, c(pl_named(audit, "orders")$id, pl_named(audit, "custs")$id))

  codes <- pl_codes(audit)
  expect_true(all(c("join_many_to_many", "join_recoverable", "join_unmatched") %in% codes))
  high <- Filter(function(f) f$severity == "high", audit$flags)
  expect_true(all(vapply(high, function(f) identical(f$node, joined$id), logical(1L))))
})

test_that("rows dropped by NA conditions and failed conversions are flagged", {
  audit <- pl_run(c(
    "raw <- data.frame(id = 1:5, amount = c('10', '20', 'N/A', '40', NA), flag = c(TRUE, NA, TRUE, FALSE, TRUE))",
    "num <- dplyr::mutate(raw, amount = as.numeric(amount))",
    "kept <- dplyr::filter(num, flag)"
  ))
  kept <- pl_named(audit, "kept")
  expect_equal(kept$diag$na_dropped, 1L)
  expect_equal(kept$diag$dropped, 2L)

  num <- pl_named(audit, "num")
  expect_equal(num$diag$modified[[1L]]$na_new, 1L)
  expect_equal(num$diag$modified[[1L]]$lost, "N/A")
  expect_true(all(c("filter_na", "coercion_na") %in% pl_codes(audit)))
})

test_that("changes made outside tracked verbs are adopted and linked", {
  audit <- pl_run(c(
    "df <- data.frame(a = 1:4, b = c(2, 4, 6, 8))",
    "df$c <- df$a + df$b",
    "wide <- head(dplyr::filter(df, a > 1), 2)",
    "out <- dplyr::mutate(wide, d = 1)"
  ))
  v1 <- pl_named(audit, "df", 1L)
  v2 <- pl_named(audit, "df", 2L)
  expect_equal(v2$class, "modify")
  expect_equal(v2$parents, v1$id)
  expect_equal(v2$changes$added, "c")

  # head() is not tracked: its result is tied to the filter that fed it.
  wide <- pl_named(audit, "wide")
  expect_equal(wide$class, "untracked")
  expect_equal(wide$op, "head")
  expect_equal(audit$nodes[[wide$parents[[1L]]]]$op, "filter")
  expect_equal(pl_named(audit, "out")$parents, wide$id)
})

test_that("files link scripts, and overwriting an input is flagged", {
  # The paths go into script text, where a backslash would start an escape.
  dir <- normalizePath(tempfile("pl-io-"), winslash = "/", mustWork = FALSE)
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  raw <- file.path(dir, "raw.csv")
  mid <- file.path(dir, "mid.rds")
  utils::write.csv(data.frame(zip = c("01234", "02139", "10001"), v = 1:3),
                   raw, row.names = FALSE)
  one <- pl_script(c(
    sprintf("raw <- read.csv('%s')", raw),
    "clean <- dplyr::filter(raw, v > 1)",
    sprintf("saveRDS(clean, '%s')", mid)
  ), dir)
  two <- pl_script(c(
    sprintf("again <- readRDS('%s')", mid),
    sprintf("write.csv(again, '%s', row.names = FALSE)", raw)
  ), dir)
  audit <- suppressMessages(audit_pipeline(c(one, two), open = FALSE, quiet = TRUE))

  expect_length(audit$scripts, 2L)
  types <- vapply(audit$io, `[[`, character(1L), "type")
  expect_equal(types, c("read", "write", "read", "write"))
  expect_true(audit$io[[4L]]$overwrote_input)
  expect_false(audit$io[[2L]]$overwrote_input)
  expect_equal(audit$io[[2L]]$file, audit$io[[3L]]$file)

  codes <- pl_codes(audit)
  expect_true("raw_overwritten" %in% codes)
  expect_true("leading_zeros" %in% codes)
})

test_that("a failing script still yields an audit and the error surfaces", {
  path <- pl_script(c(
    "a <- data.frame(x = 1:3)",
    "b <- dplyr::filter(a, x > 1)",
    "stop('broken on purpose')",
    "never <- 1"
  ))
  on.exit(unlink(path), add = TRUE)
  env <- pl_env()
  expect_error(
    suppressMessages(audit_pipeline(path, env = env, open = FALSE, quiet = TRUE)),
    "broken on purpose"
  )
  expect_true(pl_clean())
  expect_false(exists("never", envir = env, inherits = FALSE))

  audit <- audit_last()
  expect_true(audit$failed)
  expect_equal(pl_named(audit, "b")$nrow, 2L)
  expect_true("error" %in% pl_codes(audit))
})

test_that("errors handled inside the script are not failures", {
  audit <- pl_run(c(
    "a <- data.frame(x = 1:3)",
    "ok <- tryCatch(dplyr::filter(a, nope > 1), error = function(e) 'handled')",
    "b <- dplyr::filter(a, x > 1)"
  ))
  expect_false(audit$failed)
  expect_false("error" %in% pl_codes(audit))
  expect_equal(pl_named(audit, "b")$nrow, 2L)
})

test_that("heavily repeated verbs collapse into one statement-level step", {
  audit <- pl_run(c(
    "acc <- data.frame(i = 0L)",
    "for (i in 1:30) acc <- dplyr::mutate(acc, i = i)",
    "done <- dplyr::filter(acc, i > 0)"
  ), max_stmt_nodes = 10L)
  ops <- vapply(audit$nodes, `[[`, character(1L), "op")
  expect_lt(length(ops), 10L)
  acc2 <- pl_named(audit, "acc", 2L)
  expect_match(acc2$label, "repeated calls: 30")
  expect_equal(pl_named(audit, "done")$parents, acc2$id)
})

test_that("bare verbs are intercepted and unrelated functions pass through", {
  attached <- "package:dplyr" %in% search()
  if (!attached) on.exit(detach("package:dplyr"), add = TRUE)
  audit <- pl_run(c(
    "smooth <- stats::filter(1:10, rep(1 / 3, 3))",
    "suppressPackageStartupMessages(library(dplyr))",
    "d <- tibble(k = c(1, 2, 2), v = 1:3)",
    "u <- d %>% distinct(k) %>% arrange(desc(k))",
    "s <- union(1:3, 2:5)"
  ))
  u <- pl_named(audit, "u")
  expect_equal(u$op, "arrange")
  expect_equal(audit$nodes[[u$parents[[1L]]]]$op, "distinct")
  expect_true(pl_clean())
  expect_identical(dplyr::filter, get("filter", asNamespace("dplyr")))
})

test_that("audit_on() and audit_off() trace a sourced script", {
  path <- pl_script(c(
    "tidyaudit::audit_on(open = FALSE, quiet = TRUE)",
    "a <- data.frame(x = c(1, NA, 3))",
    "b <- dplyr::filter(a, x > 0)",
    "tidyaudit::audit_off()",
    "later <- dplyr::mutate(b, y = 1)"
  ))
  on.exit(unlink(path), add = TRUE)
  env <- pl_env()
  source(path, local = env)

  expect_true(pl_clean())
  expect_equal(nrow(env$later), 2L)
  audit <- audit_last()
  expect_equal(audit$mode, "tags")
  expect_equal(pl_named(audit, "b")$diag$na_dropped, 1L)
  expect_null(pl_named(audit, "later"))
  stmt <- audit$statements[[pl_named(audit, "b")$stmt]]
  expect_equal(stmt$line1, 3L)
})

test_that("a lone audit_on() finishes when the sourced file ends", {
  path <- pl_script(c(
    "tidyaudit::audit_on(open = FALSE, quiet = TRUE)",
    "a <- data.frame(x = 1:4)",
    "b <- dplyr::filter(a, x > 2)"
  ))
  on.exit(unlink(path), add = TRUE)
  source(path, local = pl_env())
  expect_true(pl_clean())
  expect_equal(pl_named(audit_last(), "b")$op, "filter")
  expect_equal(pl_named(audit_last(), "b")$nrow, 2L)
})

test_that("only one audit runs at a time, and audit_off() needs one", {
  expect_error(audit_off(), "No pipeline audit is running")
  path <- pl_script("x <- try(tidyaudit::audit_on(), silent = TRUE)")
  on.exit(unlink(path), add = TRUE)
  env <- pl_env()
  suppressMessages(audit_pipeline(path, env = env, open = FALSE, quiet = TRUE))
  expect_s3_class(env$x, "try-error")
  expect_true(pl_clean())
  expect_error(audit_pipeline("no-such-file.R"), "not found")
  expect_error(pl_run("x <- 1", bogus = TRUE), "Unknown option")
})

test_that("values = FALSE keeps data values out of the audit", {
  audit <- pl_run(c(
    "d <- data.frame(k = c('secret', 'secret', 'Secret '), stringsAsFactors = FALSE)",
    "j <- dplyr::left_join(d, data.frame(k = 'other', z = 1), by = 'k')"
  ), values = FALSE)
  expect_false(grepl("secret", paste(unlist(audit$columns), collapse = " "), ignore.case = TRUE))
  expect_null(pl_named(audit, "j")$diag$only_x)
})

test_that("the audit prints and exports", {
  audit <- pl_run(c(
    "d <- data.frame(k = c(1, 2, NA))",
    "e <- dplyr::filter(d, k > 1)"
  ))
  printed <- cli::cli_fmt(print(audit))
  expect_true(any(grepl("Pipeline audit", printed, fixed = TRUE)))
  expect_true(any(grepl("condition was NA", printed, fixed = TRUE)))
  skip_if_not_installed("jsonlite")
  out <- tempfile(fileext = ".html")
  on.exit(unlink(out), add = TRUE)
  expect_identical(audit_export(audit, out), normalizePath(out, winslash = "/"))
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(html, "filter_na", fixed = TRUE)
  expect_false(grepl("__PIPELINE_DATA__", html, fixed = TRUE))
})

# ---- Keys, baseline, block form and the wider set of checks -----------------

pl_flag <- function(audit, code) {
  hits <- Filter(function(f) identical(f$code, code), audit$flags)
  if (length(hits)) hits[[1L]] else NULL
}

test_that("a braced block is audited in place and declared keys are checked", {
  env <- pl_env()
  audit <- suppressMessages(audit_pipeline({
    orders <- data.frame(order_id = 101:106,
                         account = c("A", "A", "B", "C", " D ", "E"),
                         amount = c(100, 50, 80, 20, 35, 15))
    accounts <- data.frame(account = c("A", "A", "B", "C", "D"),
                           region = c("East", "East", "West", "East", "West"))
    sales <- orders |>
      dplyr::left_join(accounts, by = "account", relationship = "many-to-many") |>
      dplyr::filter(!is.na(region))
  }, env = env, keys = list(accounts = "account", sales = "order_id", orders = "order_id"),
  open = FALSE, quiet = TRUE))

  # Two errors cancel out in the row count: six orders in, six rows out.
  expect_equal(nrow(env$sales), 6L)
  expect_equal(sum(env$sales$amount), 400)

  join <- Filter(function(n) n$class == "join", audit$nodes)[[1L]]
  expect_equal(join$diag$relation, "many-to-many")
  expect_equal(join$diag$expected, 6L)
  expect_equal(join$diag$extra, 2L)
  # Declared in the call, so it is reported without alarm.
  expect_equal(pl_flag(audit, "join_many_to_many")$severity, "info")

  expect_true(pl_named(audit, "orders")$key$valid)
  expect_false(pl_named(audit, "accounts")$key$valid)
  expect_equal(pl_named(audit, "accounts")$key$duplicates, 1L)
  expect_false(pl_named(audit, "sales")$key$valid)
  expect_equal(sum(pl_codes(audit) == "key_invalid"), 2L)
  expect_true(all(c("duplicate_rows", "join_recoverable") %in% pl_codes(audit)))

  # The unsaved result is listed as an output, with what sits upstream of it.
  out <- Filter(function(o) o$label == "sales", audit$outputs)[[1L]]
  expect_gte(out$high, 2L)
  expect_error(audit_pipeline({ x <- 1 }, keys = list("a")), "named list")
})

test_that("repeated matches are reported even when dropped rows hide them", {
  audit <- pl_run(c(
    "x <- data.frame(k = c('a', 'b', 'c', 'd'), v = 1:4)",
    "y <- data.frame(k = c('a', 'a', 'b'), w = 1:3)",
    "z <- dplyr::inner_join(x, y, by = 'k')",
    "dup_only_unmatched <- dplyr::left_join(x, data.frame(k = c('q', 'q', 'a'), w = 1:3), by = 'k')"
  ))
  z <- pl_named(audit, "z")
  expect_equal(z$nrow, 3L)
  expect_equal(z$diag$extra, 1L)
  growth <- Filter(function(f) identical(f$node, z$id) && f$code == "join_row_growth", audit$flags)
  expect_length(growth, 1L)
  expect_match(growth[[1L]]$detail, "row count hides it")

  # Keys repeated only among unmatched rows multiply nothing.
  other <- pl_named(audit, "dup_only_unmatched")
  expect_equal(other$diag$relation, "one-to-one")
  expect_equal(other$diag$extra, 0L)
})

test_that("conditions that could have side effects are never evaluated twice", {
  env <- pl_env()
  env$calls <- 0L
  path <- pl_script(c(
    "keep <- function(x) { calls <<- calls + 1L; x > 1 }",
    "d <- data.frame(x = c(1, NA, 3))",
    "a <- dplyr::filter(d, keep(x))",
    "b <- dplyr::filter(d, x > 1)"
  ))
  on.exit(unlink(path), add = TRUE)
  audit <- suppressMessages(audit_pipeline(path, env = env, open = FALSE, quiet = TRUE))
  expect_equal(env$calls, 1L)
  expect_equal(pl_named(audit, "a")$diag$na_unchecked, "keep")
  expect_null(pl_named(audit, "a")$diag$na_dropped)
  expect_equal(pl_named(audit, "b")$diag$na_dropped, 1L)
  kinds <- vapply(audit$coverage, `[[`, character(1L), "kind")
  expect_true("filter" %in% kinds)
})

test_that("checks beyond joins and filters raise their findings", {
  audit <- pl_run(c(
    "raw <- data.frame(id = c(1, 1, 2, 3, 3), f = factor(c('10', '10', '20', '30', '30')),",
    "                  note = c('ok', 'ok', 'N/A', 'null', 'x'), a = c(1, 1, 2, 3, 3),",
    "                  b = c(1, 1, 0, 2, 2), stringsAsFactors = FALSE)",
    "one <- dplyr::distinct(raw, id, .keep_all = TRUE)",
    "sorted <- dplyr::distinct(dplyr::arrange(raw, id), id, .keep_all = TRUE)",
    "codes <- dplyr::mutate(raw, f = as.numeric(f), ratio = a / b)",
    "draw <- raw[sample(nrow(raw), 2), ]"
  ))
  codes <- pl_codes(audit)
  expect_true(all(c("duplicate_rows", "na_words", "distinct_arbitrary", "factor_codes",
                    "infinite", "unseeded_random") %in% codes))
  expect_equal(pl_flag(audit, "distinct_arbitrary")$node, pl_named(audit, "one")$id)
  # One of the two dropped rows was an exact copy; only the other one matters.
  expect_equal(pl_named(audit, "one")$diag$conflicting, 1L)
  expect_equal(pl_named(audit, "raw")$dup_rows, 1L)
  plain <- Filter(function(f) f$code == "distinct", audit$flags)
  expect_equal(plain[[1L]]$node, pl_named(audit, "sorted")$id)
  areas <- unique(vapply(audit$flags, `[[`, character(1L), "area"))
  expect_true(all(areas %in% vapply(tidyaudit:::.pl_areas, `[[`, character(1L), "id")))

  seeded <- pl_run(c("set.seed(1)", "d <- data.frame(x = 1:5)", "s <- d[sample(5, 2), , drop = FALSE]"))
  expect_false("unseeded_random" %in% pl_codes(seeded))
})

test_that("a baseline run reveals what changed since", {
  first <- pl_run(c(
    "raw <- data.frame(id = 1:10, status = rep(c('paid', 'open'), 5), amount = 1:10)",
    "kept <- dplyr::filter(raw, id > 2)"
  ))
  saved <- tempfile(fileext = ".rds")
  on.exit(unlink(saved), add = TRUE)
  saveRDS(first, saved)
  second <- pl_run(c(
    "raw <- data.frame(id = 1:16, status = c(rep(c('paid', 'open'), 7), 'chargeback', NA),",
    "                  amount = as.character(1:16), channel = 'web')",
    "kept <- dplyr::filter(raw, id > 2)"
  ), baseline = saved)

  drift <- Filter(function(f) f$area == "drift", second$flags)
  codes <- vapply(drift, `[[`, character(1L), "code")
  expect_setequal(codes, c("schema_changed", "columns_added", "row_count_changed",
                           "new_categories", "missing_rate_changed"))
  # Reported where the change enters, not again downstream.
  expect_true(all(vapply(drift, function(f) f$table == "raw", logical(1L))))
  expect_match(pl_flag(second, "new_categories")$title, "chargeback")

  same <- pl_run(c(
    "raw <- data.frame(id = 1:10, status = rep(c('paid', 'open'), 5), amount = 1:10)",
    "kept <- dplyr::filter(raw, id > 2)"
  ), baseline = first)
  expect_length(Filter(function(f) f$area == "drift", same$flags), 0L)
  expect_false(any(vapply(same$flags, function(f) isTRUE(f$new), logical(1L))))
  expect_error(pl_run("x <- 1", baseline = list()), "earlier pipeline audit")
})

test_that("local functions that mask verbs, splices and lazy bindings are left alone", {
  env <- pl_env()
  delayedAssign("lazy", stop("a lazy binding was forced"), assign.env = env)
  path <- pl_script(c(
    "filter <- function(x, ...) x",
    "df <- data.frame(v = 1:3)",
    "same <- filter(df, stop('not forced'))",
    "v <- 4:5",
    "named <- data.frame(v)",
    "parts <- list(df, named)",
    "all <- dplyr::bind_rows(!!!parts)",
    "rm(filter)"
  ))
  on.exit(unlink(path), add = TRUE)
  audit <- suppressMessages(audit_pipeline(path, env = env, open = FALSE, quiet = TRUE))
  expect_identical(env$same, env$df)
  expect_named(env$named, "v")
  expect_identical(env$all$v, 1:5)
  expect_false(any(vapply(audit$nodes, function(n) n$class == "filter", logical(1L))))
  # The spliced list is read without being evaluated again.
  expect_setequal(pl_named(audit, "all")$parents,
                  c(pl_named(audit, "df")$id, pl_named(audit, "named")$id))
})

test_that("each verb of a multi-line pipe gets its own line", {
  audit <- pl_run(c(
    "d <- data.frame(x = 1:6)",
    "out <- d |>",
    "  dplyr::filter(x > 1) |>",
    "  dplyr::mutate(y = x * 2)"
  ))
  lines <- vapply(audit$nodes, function(n) n$line %||% NA_integer_, integer(1L))
  ops <- vapply(audit$nodes, `[[`, character(1L), "op")
  expect_equal(unname(lines[ops == "filter"]), 3L)
  expect_equal(unname(lines[ops == "mutate"]), 4L)
})

test_that("the report path is checked before anything runs", {
  path <- pl_script("x <- 1")
  on.exit(unlink(path), add = TRUE)
  expect_error(audit_pipeline(path, report = path), "html")
  expect_error(audit_pipeline(path, report = file.path(tempdir(), "no-such-dir", "a.html")),
               "does not exist")
  expect_true(pl_clean())
})

# ---- Console messages, set operations, masked stand-ins, lazy tables --------

# What the audit prints while a script runs with `messages = TRUE`.
pl_said <- function(lines, ...) {
  path <- pl_script(lines)
  old <- options(cli.width = 500L)
  on.exit({
    options(old)
    unlink(path)
  }, add = TRUE)
  cli::cli_fmt(suppressWarnings(
    audit_pipeline(path, open = FALSE, quiet = TRUE, messages = TRUE, ...)
  ))
}

test_that("messages report joins, filters and findings as the script runs", {
  said <- pl_said(c(
    "orders <- data.frame(id = 1:6, cust = c('a', 'b', 'b', 'c', 'A ', 'z'), amount = c(1, 2, NA, 4, 5, 6))",
    "custs <- data.frame(cust = c('a', 'b', 'b', 'c'), region = c('N', 'S', 'S', 'E'))",
    "joined <- dplyr::left_join(orders, custs, by = 'cust')",
    "kept <- dplyr::filter(joined, amount > 1)",
    "more <- dplyr::arrange(dplyr::mutate(kept, twice = amount * 2), id)",
    "all <- dplyr::filter(orders, id > 0)"
  ))
  expect_true(pl_clean())

  join <- grep("left_join: 6 rows in, 8 out", said, value = TRUE, fixed = TRUE)
  expect_length(join, 1L)
  expect_match(join, "2 rows added because key values repeat in both tables", fixed = TRUE)
  expect_match(join, "2 rows (33.3%) found no match in `custs`", fixed = TRUE)
  # Each line says where in the script it comes from.
  expect_match(join, "\\.R:3 ")

  # A finding the join line does not state gets a line of its own; one it
  # does state is not repeated.
  expect_true(any(grepl("would match after trimming spaces", said, fixed = TRUE)))
  expect_false(any(grepl("through repeated matches", said, fixed = TRUE)))

  expect_true(any(grepl(
    "filter: dropped 3 of 8 rows (37.5%), 2 because the condition was NA (missing values in `amount`)",
    said, fixed = TRUE
  )))
  expect_true(any(grepl("filter: kept all 6 rows.", said, fixed = TRUE)))
  # Findings about a table name the table.
  expect_true(any(grepl("orders: `cust` has 1 value written more than one way", said, fixed = TRUE)))
  # Steps with nothing to report stay silent.
  expect_false(any(grepl("mutate|arrange", said)))
})

test_that("messages are off unless asked for, and the default follows the console", {
  path <- pl_script(c(
    "d <- data.frame(k = c(1, 2, NA))",
    "e <- dplyr::filter(d, k > 1)"
  ))
  on.exit(unlink(path), add = TRUE)
  expect_length(cli::cli_fmt(audit_pipeline(path, open = FALSE, quiet = TRUE)), 0L)
  expect_true(.pl_messages(NULL, console = TRUE))
  expect_false(.pl_messages(NULL, console = FALSE))
  expect_false(.pl_messages(FALSE, console = TRUE))
  expect_error(audit_pipeline(path, messages = "yes"), "messages")
  expect_true(pl_clean())
})

test_that("every kind of join and filter gets one line that fits what happened", {
  said <- pl_said(c(
    "x <- data.frame(k = c(1, 2, 3, 4), v = 1:4)",
    "y <- data.frame(k = c(1, 2, 2, 9), w = 5:8)",
    "one <- dplyr::left_join(x, data.frame(k = 1:4, z = 4:1), by = 'k')",
    "inner <- dplyr::inner_join(x, y, by = 'k')",
    "right <- dplyr::right_join(x, y, by = 'k')",
    "semi <- dplyr::semi_join(x, y, by = 'k')",
    "anti <- dplyr::anti_join(x, y, by = 'k')",
    "cross <- dplyr::cross_join(x, y)",
    "none <- dplyr::filter(x, v > 10)",
    "apart <- dplyr::inner_join(x, data.frame(k = 7:8, z = 1:2), by = 'k')"
  ))
  has <- function(text) any(grepl(text, said, fixed = TRUE))
  expect_true(has("left_join: 4 rows in, 4 out. Every row matched once."))
  expect_true(has("inner_join: 4 rows in, 3 out. 1 row added because `y` repeats 1 key value; 2 rows (50.0%) found no match in `y` and were dropped."))
  expect_true(has("right_join: 4 rows in, 4 out. 2 rows (50.0%) found no match in `y` and were dropped; 1 row of `y` found no match in `x`."))
  expect_true(has("semi_join: kept 2 of 4 rows, those with a match in `y`."))
  expect_true(has("anti_join: kept 2 of 4 rows, those without a match in `y`."))
  expect_true(has("cross_join: 4 x 4 = 16 rows."))
  expect_true(has("filter: dropped all 4 rows."))
  expect_true(has("inner_join: 4 rows in, 0 out. No key matched."))
})

test_that("set operations on tables are traced and those on vectors are left alone", {
  env <- pl_env()
  path <- pl_script(c(
    "a <- data.frame(k = 1:3)",
    "b <- data.frame(k = 2:5)",
    "u <- dplyr::union(a, b)",
    "i <- dplyr::intersect(a, b)",
    "d <- dplyr::setdiff(a, b)",
    "v <- dplyr::union(1:3, 2:5)"
  ))
  on.exit(unlink(path), add = TRUE)
  audit <- suppressMessages(audit_pipeline(path, env = env, open = FALSE, quiet = TRUE))
  for (name in c("u", "i", "d")) {
    node <- pl_named(audit, name)
    expect_equal(node$class, "setop", info = name)
    expect_equal(node$parents, c(pl_named(audit, "a")$id, pl_named(audit, "b")$id), info = name)
  }
  expect_identical(env$v, 1:5)
  expect_equal(nrow(env$u), 5L)
  expect_length(audit$notes, 0L)
})

test_that("stand-ins pushed down the search path are put back and the gap is reported", {
  attached <- "package:dplyr" %in% search()
  on.exit({
    if ("pl:front" %in% search()) detach("pl:front", character.only = TRUE)
    if (!attached && "package:dplyr" %in% search()) detach("package:dplyr")
  }, add = TRUE)
  audit <- pl_run(c(
    "suppressPackageStartupMessages(library(dplyr))",
    "d <- data.frame(v = c(1, 5, 9))",
    "one <- filter(d, v > 1)",
    # Stands for anything that attaches in front of the audit: attach(), a
    # package that manages the search path, devtools::load_all().
    "attach(list(filter = dplyr::filter), name = 'pl:front', warn.conflicts = FALSE)",
    "two <- filter(d, v > 5)",
    "detach('pl:front')"
  ))
  expect_true(pl_clean())
  expect_equal(pl_named(audit, "one")$op, "filter")
  expect_equal(pl_named(audit, "two")$op, "filter")
  gap <- Filter(function(g) identical(g$kind, "displaced"), audit$coverage)
  expect_length(gap, 1L)
  expect_match(gap[[1L]]$text, "filter", fixed = TRUE)
})

test_that("verbs on tables that are not data frames pass through and are reported as a gap", {
  registerS3method("filter", "pl_lazy_tbl", function(.data, ...) .data,
                   envir = asNamespace("dplyr"))
  env <- pl_env()
  path <- pl_script(c(
    "q <- structure(list(sql = 'select 1'), class = 'pl_lazy_tbl')",
    "q2 <- dplyr::filter(q, a > 1)",
    "d <- dplyr::filter(data.frame(a = 1:3), a > 1)"
  ))
  old <- options(cli.width = 500L)
  on.exit({
    options(old)
    unlink(path)
  }, add = TRUE)
  said <- cli::cli_fmt(
    audit_pipeline(path, env = env, open = FALSE, quiet = TRUE, messages = TRUE)
  )
  audit <- audit_last()
  expect_identical(env$q2, env$q)
  expect_equal(vapply(audit$nodes, `[[`, character(1L), "class"),
               c(n1 = "source", n2 = "filter"))
  gap <- Filter(function(g) identical(g$kind, "foreign"), audit$coverage)
  expect_length(gap, 1L)
  expect_match(gap[[1L]]$text, "pl_lazy_tbl", fixed = TRUE)
  expect_true(any(grepl("filter() worked on a table that is not a data frame (pl_lazy_tbl)",
                        said, fixed = TRUE)))
  expect_length(audit$notes, 0L)
})

test_that("console statements are not labelled with a placeholder file name", {
  expect_identical(.pl_place("<session>", NA_integer_), "")
  expect_identical(.pl_place("<session>", NULL), "")
  expect_identical(.pl_place("clean.R", NA_integer_), "clean.R")
  expect_identical(.pl_place("clean.R", 12L), "clean.R:12")
})

test_that("a statement that would print many lines keeps the most serious and counts the rest", {
  said <- pl_said(c(
    "d <- data.frame(v = 1:4)",
    "for (limit in 11:20) gone <- dplyr::filter(d, v > limit)"
  ))
  expect_equal(sum(grepl("filter: dropped all 4 rows.", said, fixed = TRUE)), 8L)
  expect_true(any(grepl("and 2 more for this statement", said, fixed = TRUE)))
  # Silenced like any other message.
  path <- pl_script(c("d <- data.frame(v = 1:4)", "e <- dplyr::filter(d, v > 2)"))
  on.exit(unlink(path), add = TRUE)
  expect_silent(suppressMessages(
    audit_pipeline(path, open = FALSE, quiet = TRUE, messages = TRUE)
  ))
})

test_that("statements the code checks rely on are recognised", {
  expect_true(.pl_code_matters("set.seed(42)"))
  expect_true(.pl_code_matters("setwd('data')"))
  expect_true(.pl_code_matters("x <- runif(3)"))
  expect_false(.pl_code_matters("x <- 1 + 1"))
  expect_false(.pl_code_matters("y <- 2  # set.seed(1) later"))
  expect_false(.pl_code_matters(NA_character_))
  expect_false(.pl_code_matters(NULL))
})

test_that("steps whose result went into a call that failed are not reported", {
  said <- pl_said(c(
    "d <- data.frame(v = c(1, NA, 3))",
    "res <- tryCatch(dplyr::mutate(dplyr::filter(d, v > 0), w = no_such_thing), error = function(e) NULL)",
    "ok <- dplyr::filter(d, v > 2)"
  ))
  audit <- audit_last()
  filters <- Filter(function(n) identical(n$op, "filter"), audit$nodes)
  expect_length(filters, 2L)
  expect_true(isTRUE(filters[[1L]]$abandoned))
  expect_null(filters[[2L]]$abandoned)
  # One line and one finding: for the filter whose result was kept.
  expect_equal(sum(grepl("filter: dropped", said, fixed = TRUE)), 1L)
  expect_true(any(grepl("filter: dropped 2 of 3 rows", said, fixed = TRUE)))
  expect_equal(sum(pl_codes(audit) == "filter_na"), 1L)
  expect_length(audit$notes, 0L)
})

test_that("a tagged script can ask for messages", {
  path <- pl_script(c(
    "tidyaudit::audit_on(open = FALSE, quiet = TRUE, messages = TRUE)",
    "a <- data.frame(x = c(1, NA, 3))",
    "b <- dplyr::filter(a, x > 0)"
  ))
  old <- options(cli.width = 500L)
  on.exit({
    options(old)
    unlink(path)
  }, add = TRUE)
  said <- cli::cli_fmt(source(path, local = pl_env()))
  expect_true(pl_clean())
  line <- grep("filter: dropped 1 of 3 rows", said, value = TRUE, fixed = TRUE)
  expect_length(line, 1L)
  expect_match(line, "\\.R:3 ")
  expect_match(line, "1 because the condition was NA", fixed = TRUE)
})

test_that("a tracked name that nothing defines fails as it does without the audit", {
  skip_if("package:vroom" %in% search())
  plain <- function(expr) {
    tryCatch(eval(expr, pl_env()), error = function(e) conditionMessage(e))
  }
  env <- pl_env()
  path <- pl_script(c(
    "as_variable <- tryCatch(vroom_write, error = function(e) conditionMessage(e))",
    "as_call <- tryCatch(vroom_write(1), error = function(e) conditionMessage(e))",
    "d <- dplyr::filter(data.frame(v = 1:3), v > 1)"
  ))
  on.exit(unlink(path), add = TRUE)
  audit <- suppressMessages(audit_pipeline(path, env = env, open = FALSE, quiet = TRUE))
  expect_identical(env$as_variable, plain(quote(vroom_write)))
  expect_identical(env$as_call, plain(quote(vroom_write(1))))
  expect_equal(pl_named(audit, "d")$op, "filter")
  expect_true(pl_clean())
})

# ---- Nothing runs twice, nested scripts, failed runs, metadata-only audits --

# A folder whose path can be pasted into script text on any platform.
pl_dir <- function() {
  dir <- normalizePath(tempfile("pl-"), winslash = "/", mustWork = FALSE)
  dir.create(dir)
  dir
}

# Run `lines` in an environment that counts calls in `n`, audited or not.
pl_counted <- function(lines, audited = TRUE, ...) {
  env <- pl_env()
  env$n <- 0L
  path <- pl_script(lines)
  on.exit(unlink(path), add = TRUE)
  if (audited) {
    env$audit <- suppressWarnings(suppressMessages(
      audit_pipeline(path, env = env, open = FALSE, quiet = TRUE, ...)
    ))
  } else {
    suppressWarnings(source(path, local = env))
  }
  env
}

test_that("a condition injected with !! is not evaluated a second time", {
  lines <- c(
    "keep <- function(x) { n <<- n + 1L; x > 1 }",
    "d <- data.frame(x = 1:3)",
    "pred <- rlang::expr(keep(x))",
    "out <- dplyr::filter(d, !!pred)"
  )
  plain <- pl_counted(lines, audited = FALSE)
  env <- pl_counted(lines)
  expect_equal(plain$n, 1L)
  expect_equal(env$n, 1L)
  out <- pl_named(env$audit, "out")
  expect_equal(out$diag$dropped, 1L)
  expect_null(out$diag$na_dropped)
  expect_false(is.null(out$diag$na_unchecked))
  expect_true("filter" %in% vapply(env$audit$coverage, `[[`, character(1L), "kind"))
})

test_that("a function is judged by what it is, not by what it is called", {
  # The user's own between() shares its name with a helper that is safe.
  env <- pl_counted(c(
    "between <- function(x, a, b) { n <<- n + 1L; x >= a & x <= b }",
    "d <- data.frame(x = 1:3)",
    "out <- dplyr::filter(d, between(x, 2, 3))"
  ))
  expect_equal(env$n, 1L)
  expect_null(pl_named(env$audit, "out")$diag$na_dropped)

  # A method of the user's for a basic type would run again through mean().
  env <- pl_counted(c(
    "mean.numeric <- function(x, ...) { n <<- n + 1L; sum(x) / length(x) }",
    "d <- data.frame(x = c(1, 2, 6))",
    "out <- dplyr::filter(d, x > mean(x))"
  ))
  expect_equal(env$n, 1L)
  expect_null(pl_named(env$audit, "out")$diag$na_dropped)

  # A call inside !! would run when the condition is read back.
  env <- pl_counted(c(
    "make <- function() { n <<- n + 1L; rlang::expr(x > 1) }",
    "d <- data.frame(x = 1:3)",
    "out <- dplyr::filter(d, !!make())"
  ))
  expect_equal(env$n, 1L)

  # An active binding is code too.
  env <- pl_counted(c(
    "makeActiveBinding('limit', function() { n <<- n + 1L; 1 }, environment())",
    "d <- data.frame(x = 1:3)",
    "out <- dplyr::filter(d, x > limit)"
  ))
  expect_equal(env$n, 1L)

  # So is whatever picks the column in `.data[[ ]]`, which is evaluated as
  # soon as the condition is read back.
  env <- pl_counted(c(
    "which_col <- function() { n <<- n + 1L; 'x' }",
    "d <- data.frame(x = 1:3)",
    "out <- dplyr::filter(d, .data[[which_col()]] > 1)"
  ))
  expect_equal(env$n, 1L)
  expect_equal(pl_named(env$audit, "out")$diag$na_unchecked, ".data[[")

  # A method the user wrote for a basic type, reached through an operator.
  env <- pl_counted(c(
    "Ops.Date <- function(e1, e2) { n <<- n + 1L; get(.Generic)(unclass(e1), unclass(e2)) }",
    "d <- data.frame(day = as.Date(c('2024-01-01', NA, '2024-03-01')))",
    "out <- dplyr::filter(d, day > as.Date('2024-02-01'))"
  ))
  expect_equal(env$n, 1L)
  expect_equal(pl_named(env$audit, "out")$diag$na_unchecked, "a method defined in the script")
})

test_that("conditions built from safe functions are still checked for NA", {
  audit <- pl_run(c(
    "d <- data.frame(x = c(1, NA, 3, 4), g = c('a', 'b', NA, 'b'),",
    "                day = as.Date(c('2024-01-01', NA, '2024-03-01', '2024-04-01')))",
    "lim <- 2",
    "pick <- function(data, col) dplyr::filter(data, {{ col }} > 1)",
    "a <- dplyr::filter(d, dplyr::between(x, 1, 3))",
    "b <- dplyr::filter(d, g %in% c('a', 'b'), !is.na(x))",
    "c <- dplyr::filter(d, .data$x > lim)",
    "e <- dplyr::filter(d, day >= as.Date('2024-02-01'))",
    "f <- pick(d, x)",
    "sym <- rlang::sym('x')",
    "h <- dplyr::filter(d, !!sym > 1)",
    "col <- 'x'",
    "i <- dplyr::filter(d, .data[[col]] > 1, .data[['x']] < 10)"
  ))
  expect_equal(pl_named(audit, "a")$diag$na_dropped, 1L)
  # `g %in% ...` is never NA, so no row is lost to an NA condition here.
  expect_equal(pl_named(audit, "b")$diag$na_dropped, 0L)
  expect_equal(pl_named(audit, "c")$diag$na_dropped, 1L)
  expect_equal(pl_named(audit, "e")$diag$na_dropped, 1L)
  expect_equal(pl_named(audit, "f")$diag$na_dropped, 1L)
  expect_equal(pl_named(audit, "h")$diag$na_dropped, 1L)
  expect_equal(pl_named(audit, "i")$diag$na_dropped, 1L)
  expect_false("filter" %in% vapply(audit$coverage, `[[`, character(1L), "kind"))
})

test_that("values held in other tables and in the calling environment are read, not run", {
  audit <- pl_run(c(
    "d <- data.frame(id = c(1, 2, NA, 4), x = c(5, NA, 7, 8))",
    "other <- data.frame(id = c(1, 4))",
    "cfg <- list(lim = 6)",
    "lim <- 6",
    "a <- dplyr::filter(d, id %in% other$id, x > cfg$lim)",
    "b <- dplyr::filter(d, x > .env$lim)",
    "c <- dplyr::filter(d, dplyr::case_when(is.na(id) ~ NA, x > lim ~ TRUE, TRUE ~ FALSE))",
    "e <- dplyr::filter(d, ifelse(x > lim, TRUE, NA))"
  ))
  expect_equal(pl_named(audit, "a")$diag$na_dropped, 0L)
  expect_equal(pl_named(audit, "b")$diag$na_dropped, 1L)
  expect_equal(pl_named(audit, "c")$diag$na_dropped, 1L)
  expect_equal(pl_named(audit, "e")$diag$na_dropped, 2L)
  expect_false("filter" %in% vapply(audit$coverage, `[[`, character(1L), "kind"))
})

test_that("each thing that could run code is named when a condition is left alone", {
  why <- function(lines) {
    env <- pl_counted(c("d <- data.frame(x = c(1, NA, 3))", lines))
    expect_equal(env$n, env$expected %||% 1L)
    pl_named(env$audit, "out")$diag$na_unchecked
  }
  one <- "n <<- n + 1L"
  expect_equal(why(c(sprintf("f <- function() { %s; rlang::expr(x > 1) }", one),
                     "out <- dplyr::filter(d, UQ(f()))")), "!!")
  expect_equal(why(c(sprintf("mine <- function(v) { %s; v > 1 }", one),
                     "out <- dplyr::filter(d, dplyr::case_when(mine(x) ~ TRUE, TRUE ~ FALSE))")),
               "mine")
  expect_equal(why(c(sprintf("fs <- list(function(v) { %s; v > 1 })", one),
                     "out <- dplyr::filter(d, fs[[1]](x))")), "a function that is computed")
  expect_equal(why(c(sprintf("makeActiveBinding('lim', function() { %s; 1 }, environment())", one),
                     "out <- dplyr::filter(d, x > lim)")), "`lim`")
  expect_equal(why(c(sprintf("Ops.money <- function(e1, e2) { %s; get(.Generic)(unclass(e1), unclass(e2)) }", one),
                     "d$x <- structure(d$x, class = 'money')",
                     "out <- dplyr::filter(d, x > 1)")), "column `x`")
  expect_equal(why(c(sprintf("tbl <- list(lim = structure(1, class = 'lim')); Ops.lim <- function(e1, e2) { %s; get(.Generic)(unclass(e1), unclass(e2)) }", one),
                     "out <- dplyr::filter(d, x > tbl$lim)")), "`tbl$lim`")
  expect_equal(why(c(sprintf("w <- function(data, ...) dplyr::filter(data, ...); mk <- function() { %s; rlang::expr(x > 1) }", one),
                     "out <- w(d, !!mk())")), "!!")
  # The report says in so many words why each one was left alone.
  env <- pl_counted(c("d <- data.frame(x = c(1, NA, 3))", "keep <- function(v) v > 1",
                      "out <- dplyr::filter(d, keep(x))", "lim <- 1",
                      "makeActiveBinding('act', function() 1, environment())",
                      "two <- dplyr::filter(d, x > act)"))
  gap <- Filter(function(g) identical(g$kind, "filter"), env$audit$coverage)[[1L]]
  expect_match(gap$items[[1L]], "[keep()]", fixed = TRUE)
  expect_match(gap$items[[2L]], "[`act`]", fixed = TRUE)
})

test_that("a path built by the user's own function is not built again", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  env <- pl_counted(c(
    sprintf("path <- function(p) { n <<- n + 1L; file.path('%s', p) }", dir),
    "d <- data.frame(a = 1:3)",
    "write.csv(d, path('x.csv'), row.names = FALSE)",
    "n_write <- n",
    "r <- read.table(path('x.csv'), header = TRUE, sep = ',')",
    "n_read <- n - n_write"
  ))
  expect_equal(env$n_write, 1L)
  expect_equal(env$n_read, 1L)
  expect_equal(vapply(env$audit$io, `[[`, character(1L), "type"), c("write", "read"))

  # A path put together with base functions is still followed.
  env <- pl_counted(c(
    sprintf("dir <- '%s'", dir),
    "d <- data.frame(a = 1:3)",
    "write.csv(d, file.path(dir, paste0('y', '.csv')), row.names = FALSE)",
    "r <- read.table(file.path(dir, 'y.csv'), header = TRUE, sep = ',')"
  ))
  shown <- vapply(env$audit$files, `[[`, character(1L), "display")
  expect_true(all(grepl("y.csv", shown, fixed = TRUE)))
  expect_length(env$audit$files, 1L)
})

test_that("a function handed to a reader is not called again when the file is checked", {
  skip_if_not_installed("readr")
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  csv <- file.path(dir, "z.csv")
  writeLines(c("zip,v", "01234,1", "02139,2"), csv)
  env <- pl_counted(c(
    "fix <- function(nms) { n <<- n + 1L; toupper(nms) }",
    sprintf("d <- readr::read_csv('%s', name_repair = fix, show_col_types = FALSE)", csv)
  ))
  expect_equal(env$n, 1L)
  expect_named(env$d, c("ZIP", "V"))
})

test_that("source() returns what it returns without the audit", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  child <- file.path(dir, "child.R")
  empty <- file.path(dir, "empty.R")
  writeLines(c("x <- 1", "42"), child)
  writeLines("# nothing to run", empty)
  lines <- c(
    sprintf("got <- source('%s')", child),
    sprintf("v <- source('%s')$value", child),
    sprintf("none <- source('%s')", empty)
  )
  plain <- pl_counted(lines, audited = FALSE)
  env <- pl_counted(lines)
  expect_identical(env$v, 42)
  expect_identical(env$got, plain$got)
  expect_identical(env$none, plain$none)
})

test_that("functions defined in an audited script keep or drop their source as usual", {
  old <- options(keep.source = FALSE)
  on.exit(options(old), add = TRUE)
  env <- pl_counted(c("f <- function(x) x  # a comment", "d <- data.frame(a = 1)"))
  expect_null(attr(env$f, "srcref"))
  options(keep.source = TRUE)
  env <- pl_counted(c("f <- function(x) x  # a comment", "d <- data.frame(a = 1)"))
  expect_false(is.null(attr(env$f, "srcref")))
})

test_that("an error in a sourced script that the caller handles does not end the audit", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  bad <- file.path(dir, "bad.R")
  writeLines(c("first <- data.frame(a = 1)", "stop('child fails')", "never <- 1"), bad)

  # Under audit_pipeline()
  env <- pl_counted(c(
    sprintf("r <- tryCatch(source('%s'), error = function(e) 'caught')", bad),
    "d <- data.frame(a = 1:2)",
    "e <- dplyr::filter(d, a > 1)"
  ))
  audit <- env$audit
  expect_identical(env$r, "caught")
  expect_false(audit$failed)
  expect_null(audit$error)
  expect_equal(pl_named(audit, "e")$op, "filter")
  status <- vapply(audit$scripts, `[[`, character(1L), "status")
  expect_equal(unname(status), c("ok", "failed"))
  # Steps after the handled error belong to the script that carried on.
  expect_equal(pl_named(audit, "e")$script, audit$scripts[[1L]]$id)
  expect_false("error" %in% pl_codes(audit))
  caught <- pl_flag(audit, "error_caught")
  expect_match(caught$title, "child fails", fixed = TRUE)
  expect_match(caught$where, "bad.R:2", fixed = TRUE)

  # In a tagged script, whose audit_off() must still find the audit running
  parent <- pl_script(c(
    "tidyaudit::audit_on(open = FALSE, quiet = TRUE)",
    sprintf("r <- tryCatch(source('%s'), error = function(e) 'caught')", bad),
    "d <- data.frame(a = 1:2)",
    "e <- dplyr::filter(d, a > 1)",
    "tidyaudit::audit_off()"
  ), dir)
  env <- pl_env()
  expect_no_error(source(parent, local = env))
  expect_true(pl_clean())
  audit <- audit_last()
  expect_false(audit$failed)
  expect_equal(pl_named(audit, "e")$op, "filter")
  expect_true("error_caught" %in% pl_codes(audit))
})

test_that("a handled error and a later one that stops the run are told apart", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  bad <- file.path(dir, "bad.R")
  syntax <- file.path(dir, "syntax.R")
  writeLines(c("first <- data.frame(a = 1)", "stop('child fails')"), bad)
  writeLines("x <- (1", syntax)
  parent <- pl_script(c(
    sprintf("r <- tryCatch(source('%s'), error = function(e) 'caught')", bad),
    sprintf("p <- tryCatch(source('%s'), error = function(e) 'caught')", syntax),
    "d <- data.frame(a = 1)",
    "stop('parent stops')"
  ), dir)
  expect_error(suppressMessages(audit_pipeline(parent, open = FALSE, quiet = TRUE)),
               "parent stops")
  audit <- audit_last()
  expect_true(audit$failed)
  expect_match(audit$error$message, "parent stops", fixed = TRUE)
  expect_match(audit$error$where, ":4", fixed = TRUE)
  expect_equal(sum(pl_codes(audit) == "error"), 1L)
  caught <- Filter(function(f) f$code == "error_caught", audit$flags)
  expect_length(caught, 2L)
  titles <- vapply(caught, `[[`, character(1L), "title")
  expect_true(any(grepl("syntax.R could not be read as R code", titles, fixed = TRUE)))
  expect_true(any(grepl("bad.R stopped with an error", titles, fixed = TRUE)))
})

test_that("an error nobody handles is reported once, where it happened", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  bad <- file.path(dir, "bad.R")
  writeLines(c("first <- data.frame(a = 1)", "stop('child fails')"), bad)
  parent <- pl_script(sprintf("source('%s')", bad), dir)
  expect_error(
    suppressMessages(audit_pipeline(parent, open = FALSE, quiet = TRUE)),
    "child fails"
  )
  expect_true(pl_clean())
  audit <- audit_last()
  expect_true(audit$failed)
  expect_match(audit$error$message, "child fails", fixed = TRUE)
  expect_match(audit$error$where, "bad.R:2", fixed = TRUE)
  expect_equal(sum(pl_codes(audit) == "error"), 1L)
  expect_false("error_caught" %in% pl_codes(audit))
  expect_true(any(grepl("bad.R:2", cli::cli_fmt(print(audit)), fixed = TRUE)))
})

test_that("a script that cannot be parsed leaves a failed audit, not a clean one", {
  path <- pl_script(c("d <- data.frame(a = 1)", "e <- (d"))
  on.exit(unlink(path), add = TRUE)
  expect_error(suppressMessages(audit_pipeline(path, open = FALSE, quiet = TRUE)))
  expect_true(pl_clean())
  audit <- audit_last()
  expect_true(audit$failed)
  expect_length(audit$scripts, 1L)
  expect_equal(audit$scripts[[1L]]$status, "failed")
  expect_match(audit$error$where, basename(path), fixed = TRUE)
  expect_true("error" %in% pl_codes(audit))
  expect_true(any(grepl("Stopped", cli::cli_fmt(print(audit)), fixed = TRUE)))

  # The scripts before it are still in the audit.
  good <- pl_script("d <- dplyr::filter(data.frame(a = 1:3), a > 1)")
  on.exit(unlink(good), add = TRUE)
  expect_error(suppressMessages(audit_pipeline(c(good, path), open = FALSE, quiet = TRUE)))
  audit <- audit_last()
  expect_true(audit$failed)
  expect_equal(pl_named(audit, "d")$op, "filter")
  expect_equal(unname(vapply(audit$scripts, `[[`, character(1L), "status")), c("ok", "failed"))
})

test_that("audit_on() inside one braced expression records the rest of it and ends with the file", {
  path <- pl_script(c(
    "{",
    "  tidyaudit::audit_on(open = FALSE, quiet = TRUE)",
    "  d <- data.frame(a = c(1, NA, 3))",
    "  e <- dplyr::filter(d, a > 1)",
    "}"
  ))
  on.exit(unlink(path), add = TRUE)
  source(path, local = pl_env())
  expect_true(pl_clean())
  audit <- audit_last()
  expect_equal(pl_named(audit, "e")$op, "filter")
  expect_equal(pl_named(audit, "e")$diag$na_dropped, 1L)
  expect_false(audit$failed)

  # The same when that expression stops with an error.
  path2 <- pl_script(c(
    "{",
    "  tidyaudit::audit_on(open = FALSE, quiet = TRUE)",
    "  d <- data.frame(a = 1:3)",
    "  e <- dplyr::filter(d, a > 1)",
    "  stop('fails in the first expression')",
    "}"
  ))
  on.exit(unlink(path2), add = TRUE)
  expect_error(suppressMessages(source(path2, local = pl_env())), "fails in the first expression")
  expect_true(pl_clean())
  audit <- audit_last()
  expect_true(audit$failed)
  expect_equal(pl_named(audit, "e")$op, "filter")
  expect_true("error" %in% pl_codes(audit))
})

test_that("a tagged script that stops with an error ends as a failed audit", {
  path <- pl_script(c(
    "tidyaudit::audit_on(open = FALSE, quiet = TRUE)",
    "d <- data.frame(a = 1:3)",
    "e <- dplyr::filter(d, a > 1)",
    "stop('fails later')",
    "never <- 1"
  ))
  on.exit(unlink(path), add = TRUE)
  expect_error(suppressMessages(source(path, local = pl_env())), "fails later")
  expect_true(pl_clean())
  audit <- audit_last()
  expect_true(audit$failed)
  expect_match(audit$error$message, "fails later", fixed = TRUE)
  expect_match(audit$error$where, ":4", fixed = TRUE)
  expect_equal(pl_named(audit, "e")$op, "filter")
})

test_that("a trailing comma in a call does not cost the step its diagnostics", {
  audit <- pl_run(c(
    "d <- data.frame(x = c(1, NA, 3), g = c('a', 'b', 'a'))",
    "f <- dplyr::filter(",
    "  d,",
    "  x > 1,",
    ")",
    "sym <- rlang::sym('x')",
    "f2 <- dplyr::filter(d, !!sym > 1, )",
    "m <- dplyr::mutate(d, y = x * 2, )",
    "b <- dplyr::bind_rows(d, d, )",
    "s <- dplyr::summarise(d, total = sum(x), .by = g, )",
    "j <- dplyr::left_join(d, d, by = 'g', relationship = 'many-to-many', )"
  ))
  expect_length(audit$notes, 0L)
  expect_equal(pl_named(audit, "f")$diag$dropped, 2L)
  expect_equal(pl_named(audit, "f")$diag$na_dropped, 1L)
  expect_equal(pl_named(audit, "f2")$diag$na_dropped, 1L)
  expect_equal(pl_named(audit, "f")$label, "filter(x > 1)")
  expect_length(pl_named(audit, "m")$diag$exprs, 1L)
  expect_equal(pl_named(audit, "b")$diag$n_inputs, 2L)
  expect_equal(pl_named(audit, "s")$diag$keys, "g")
  expect_equal(pl_named(audit, "s")$diag$na_results[[1L]]$column, "total")
  expect_equal(pl_named(audit, "j")$diag$declared, "many-to-many")
})

# Run lines with Rscript, with tidyaudit available as it is in this session.
pl_rscript <- function(lines, timeout = 0) {
  ns <- asNamespace("tidyaudit")
  head <- character()
  if (!is.null(ns$.__DEVTOOLS__)) {
    root <- normalizePath(getNamespaceInfo("tidyaudit", "path"), winslash = "/")
    head <- sprintf("suppressMessages(pkgload::load_all('%s', quiet = TRUE))", root)
  }
  path <- pl_script(c(head, lines))
  libs <- Sys.getenv("R_LIBS", unset = NA)
  Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  on.exit({
    unlink(path)
    if (is.na(libs)) Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS = libs)
  }, add = TRUE)
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),
                                  c("--vanilla", shQuote(path)),
                                  stdout = TRUE, stderr = TRUE, timeout = timeout))
  list(status = attr(out, "status") %||% 0L, output = out)
}

test_that("under Rscript a run that fails is reported as failed, and one that ends is not", {
  skip_on_cran()
  skip_if_not_installed("jsonlite")
  if (!is.null(asNamespace("tidyaudit")$.__DEVTOOLS__)) skip_if_not_installed("pkgload")
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  report <- function(name) file.path(dir, name)
  read <- function(name) paste(readLines(report(name), warn = FALSE), collapse = "\n")

  bad <- pl_rscript(c(
    sprintf("tidyaudit::audit_on(report = '%s', quiet = TRUE)", report("bad.html")),
    "d <- data.frame(k = 1:3)",
    "e <- dplyr::filter(d, nope > 1)",
    "never <- 1"
  ))
  expect_equal(bad$status, 1L)
  expect_true(file.exists(report("bad.html")))
  html <- read("bad.html")
  expect_match(html, '"failed":true', fixed = TRUE)
  expect_match(html, '"code":"error"', fixed = TRUE)
  expect_match(html, "nope", fixed = TRUE)

  # An error message seen before, in a try(), is still an error the second time.
  again <- pl_rscript(c(
    sprintf("tidyaudit::audit_on(report = '%s', quiet = TRUE)", report("again.html")),
    "f <- function() stop('same words')",
    "r <- try(f(), silent = TRUE)",
    "f()"
  ))
  expect_equal(again$status, 1L)
  expect_match(read("again.html"), '"failed":true', fixed = TRUE)

  good <- pl_rscript(c(
    sprintf("tidyaudit::audit_on(report = '%s', quiet = TRUE)", report("good.html")),
    "d <- data.frame(k = 1:3)",
    "r <- try(stop('handled'), silent = TRUE)",
    "e <- dplyr::filter(d, k > 1)"
  ))
  expect_equal(good$status, 0L)
  html <- read("good.html")
  expect_match(html, '"failed":false', fixed = TRUE)
  expect_false(grepl('"code":"error"', html, fixed = TRUE))

  # quit() at the end of a script is an ending, not a failure.
  quit <- pl_rscript(c(
    sprintf("tidyaudit::audit_on(report = '%s', quiet = TRUE)", report("quit.html")),
    "d <- dplyr::filter(data.frame(k = 1:3), k > 1)",
    "quit(status = 0)"
  ))
  expect_equal(quit$status, 0L)
  expect_match(read("quit.html"), '"failed":false', fixed = TRUE)
})

test_that("the way a session ends decides whether a script under Rscript failed", {
  on.exit(pl_end(), add = TRUE)
  # What audit_on() sets up under Rscript, without the session it would close.
  begin <- function() {
    s <- tidyaudit:::.pl_start("exit", mode = "tags", env = pl_env(),
                               opts = tidyaudit:::.pl_opts())
    s$quiet <- TRUE
    tidyaudit:::.pl_script_begin(s, "<session>", n_stmts = NA_integer_)
    tidyaudit:::.pl_stmt_begin(s)
    s$callback <- TRUE
    s$watch_exit <- TRUE
    s$errmsg <- geterrmessage()
    tidyaudit:::.pl_watch_exit()
    s
  }
  # R ran `.Last()`: the script reached its end.
  s <- begin()
  expect_true(is.function(get0(".Last", envir = as.environment("tidyaudit:shims"),
                               inherits = FALSE)))
  try(stop("handled along the way"), silent = TRUE)
  tidyaudit:::.pl_last()
  tidyaudit:::.pl_session_exit(s)
  expect_true(pl_clean())
  expect_false(audit_last()$failed)

  # It did not, and there is a new error message: the script was halted.
  s <- begin()
  try(stop("halted here"), silent = TRUE)
  tidyaudit:::.pl_session_exit(s)
  expect_true(pl_clean())
  audit <- audit_last()
  expect_true(audit$failed)
  expect_match(audit$error$message, "halted here", fixed = TRUE)
  expect_true("error" %in% pl_codes(audit))

  # It did not, and nothing says why: still not a run that reached its end.
  s <- begin()
  tidyaudit:::.pl_session_exit(s)
  expect_true(audit_last()$failed)
  expect_match(audit_last()$error$message, "ended before", fixed = TRUE)

  # An error that nothing handled fails the run even when R ran `.Last()`
  # after it, which is where a script's own error option calling quit() leads.
  s <- begin()
  s$watch_errors <- TRUE
  tidyaudit:::.pl_on_error(simpleError("seen as it was raised"))
  tidyaudit:::.pl_quitting(list(status = 0, runLast = TRUE))
  tidyaudit:::.pl_last()
  tidyaudit:::.pl_session_exit(s)
  expect_true(pl_clean())
  audit <- audit_last()
  expect_true(audit$failed)
  expect_match(audit$error$message, "seen as it was raised", fixed = TRUE)

  # A script that leaves with a status other than 0 failed without an error,
  # and the audit says which of the two it was.
  s <- begin()
  tidyaudit:::.pl_quitting(list(status = 3, runLast = TRUE))
  tidyaudit:::.pl_last()
  tidyaudit:::.pl_session_exit(s)
  audit <- audit_last()
  expect_true(audit$failed)
  expect_equal(audit$error$status, 3L)
  expect_equal(pl_flag(audit, "error")$title, "The script ended the session with status 3.")
  expect_false(grepl("Error", pl_flag(audit, "error")$title, fixed = TRUE))

  # A statement that completes after such an error means the script carried
  # on, and the run did not fail; the error is reported all the same.
  s <- begin()
  s$watch_errors <- TRUE
  tidyaudit:::.pl_on_error(simpleError("let through"))
  try(stop("let through"), silent = TRUE)
  tidyaudit:::.pl_task_callback(quote(x <- 1), 1, TRUE, FALSE)
  expect_null(s$top_error)
  tidyaudit:::.pl_last()
  tidyaudit:::.pl_session_exit(s)
  audit <- audit_last()
  expect_false(audit$failed)
  expect_match(pl_flag(audit, "error_caught")$title, "let through", fixed = TRUE)

  # The stand-in for `.Last()` goes with the audit.
  expect_false(exists(".Last", envir = globalenv(), inherits = FALSE))
  expect_null(get0(".Last", envir = globalenv(), mode = "function"))

  # The verdict, from the facts alone.
  verdict <- function(...) {
    facts <- list(closing = TRUE, callback = TRUE, error = NULL, status = NULL,
                  last_ran = FALSE, own_last = FALSE, message = NULL)
    given <- list(...)
    facts[names(given)] <- given
    tidyaudit:::.pl_exit_verdict(facts)
  }
  expect_true(verdict(error = "words", status = 0L, last_ran = TRUE)$failed)
  expect_equal(verdict(error = "words", status = 0L, last_ran = TRUE)$message, "words")
  expect_true(verdict(status = 3L, last_ran = TRUE)$failed)
  expect_match(verdict(status = 3L, last_ran = TRUE)$message, "status 3", fixed = TRUE)
  expect_equal(verdict(status = 3L, last_ran = TRUE)$status, 3L)
  expect_null(verdict(error = "words", status = 3L)$status)
  # quit(runLast = FALSE) with status 0 is an ending, not a halt.
  expect_false(verdict(status = 0L)$failed)
  expect_false(verdict(last_ran = TRUE)$failed)
  expect_true(verdict()$failed)
  # A `.Last()` of the script's own hides the audit's mark: no mark proves
  # nothing then, and only a new error message does.
  expect_false(verdict(own_last = TRUE)$failed)
  expect_true(verdict(own_last = TRUE, message = "new words")$failed)
  # Where the audit runs the statements itself it sees their errors itself.
  expect_false(verdict(callback = FALSE)$failed)
  expect_true(verdict(callback = FALSE, status = 1L)$failed)
  # Where the audit runs the statements, an error noted on the one now
  # running is unhandled unless a statement inside it has failed since.
  flying <- function(error_at, unwound_at = NULL) {
    s <- new.env()
    s$stmt <- "s1"
    s$stmts <- list(s1 = list(error = "noted", error_at = error_at))
    s$unwound_at <- unwound_at
    tidyaudit:::.pl_error_in_flight(s)
  }
  expect_equal(flying(3L), "noted")
  expect_null(flying(3L, unwound_at = 5L))
  expect_equal(flying(7L, unwound_at = 5L), "noted")
  # R reads a status that is not a number as 0.
  expect_equal(tidyaudit:::.pl_exit_status(list(status = "x")), 0L)
  expect_equal(tidyaudit:::.pl_exit_status(list(status = 2)), 2L)
  expect_null(tidyaudit:::.pl_exit_status(NULL))

  # The message R reports is kept without its wrapping, or not at all.
  s <- new.env()
  s$opts <- list(values = TRUE)
  s$errmsg <- geterrmessage()
  expect_null(tidyaudit:::.pl_errmsg_text(s))
  f <- function() stop("plain words")
  try(f(), silent = TRUE)
  expect_equal(tidyaudit:::.pl_errmsg_text(s), "plain words")
  s$opts$values <- FALSE
  expect_match(tidyaudit:::.pl_errmsg_text(s), "withheld", fixed = TRUE)
})

test_that("quit() and q() are followed while an audit runs, and only then", {
  on.exit(pl_end(), add = TRUE)
  env <- pl_env()
  path <- pl_script(c(
    "followed <- c(identical(quit, base::quit), identical(q, base::q),",
    "              identical(quit, get('quit', envir = baseenv())))",
    "shape <- list(names(formals(quit)), formals(q)$status, formals(quit)$runLast)"
  ))
  on.exit(unlink(path), add = TRUE)
  suppressMessages(audit_pipeline(path, env = env, open = FALSE, quiet = TRUE))
  expect_equal(env$followed, c(TRUE, TRUE, FALSE))
  expect_equal(env$shape, list(c("save", "status", "runLast"), 0, TRUE))
  expect_true(evalq(identical(quit, get("quit", envir = baseenv())), env))

  # The stand-in notes how the script means to leave, evaluates each argument
  # once, and forgets the note when the session did not end after all.
  s <- tidyaudit:::.pl_start("quit", mode = "tags", env = pl_env(),
                             opts = tidyaudit:::.pl_opts())
  n <- 0L
  stays <- function(save = "default", status = 0, runLast = TRUE) {
    c(tidyaudit:::.pl$session$exit$status, status)
  }
  shim <- tidyaudit:::.pl_quitter_for("quit", stays)
  expect_equal(shim(status = { n <- n + 1L; 5 }), c(5, 5))
  expect_equal(n, 1L)
  expect_null(s$exit)
  tidyaudit:::.pl_finish(s)
  expect_true(pl_clean())

  # A handler for the whole session is only registered from a statement of
  # its own; under a test there are other handlers in force, and a condition
  # signalled here reaches none of the audit's.
  expect_false(tidyaudit:::.pl_only_ours())
  expect_false(any(tidyaudit:::.pl_watching()))
  expect_false(tidyaudit:::.pl_in_last())
  expect_false(tidyaudit:::.pl_probe())
  tidyaudit:::.pl_on_probe(NULL)
  expect_true(tidyaudit:::.pl$probed)
})

# Everything an audit would put in its report, as one string. Durations, file
# sizes and timestamps are left out: their digits are arbitrary, and now and
# then would spell one of the values a test is looking for.
pl_report_text <- function(audit) {
  data <- tidyaudit:::.pl_report_data(audit)
  data$meta[c("created", "duration", "overhead")] <- NULL
  untimed <- function(items, fields) lapply(items, function(x) x[setdiff(names(x), fields)])
  data$scripts <- untimed(data$scripts, "duration")
  data$statements <- untimed(data$statements, "duration")
  data$nodes <- untimed(data$nodes, "duration")
  data$files <- untimed(data$files, c("size", "mtime"))
  as.character(jsonlite::toJSON(data, auto_unbox = TRUE, null = "null", na = "null",
                                digits = NA, force = TRUE))
}

test_that("with values = FALSE nothing taken from the data reaches the audit", {
  skip_if_not_installed("jsonlite")
  # Fixed names: a random one could spell a marker by accident.
  dir <- file.path(normalizePath(tempdir(), winslash = "/"), "pl-metadata-only")
  unlink(dir, recursive = TRUE)
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  csv <- file.path(dir, "people.csv")
  rds <- file.path(dir, "ref.rds")
  # Every number ends in .123456, so the mean, the total and the quartiles do
  # too (or in a multiple of it): none of them may show up.
  people <- function(first_pay, last_person) {
    utils::write.csv(data.frame(
      patient = c("Zebedee Quux", "Ada Okafor", "ada okafor ", "N/A", "Quuxville Xylo", last_person),
      pay = c(first_pay, 12.123456, 77777.123456, -9999, 31337.123456, 987654.123456),
      born = c("1917-03-08", "1988-01-02", "2077-06-06", "1988-01-02", "1901-01-01", "1999-09-09"),
      v = c("12", "13", "abc77", "15", "16", "17"),
      grp = c("north", "north", "south", "south", "south", "North")
    ), csv, row.names = FALSE)
  }
  saveRDS(data.frame(patient = c("Zebedee Quux", "Kilroy Was"), dept = "Xanadu"), rds)
  lines <- c(
    sprintf("d <- read.csv('%s')", csv),
    sprintf("ref <- readRDS('%s')", rds),
    "d$born <- as.Date(d$born)",
    # The warning names the group, which is a patient.
    "m <- dplyr::mutate(d, n = as.numeric(v), .by = patient)",
    "j <- dplyr::left_join(m, ref, by = 'patient')",
    "k <- dplyr::filter(j, pay > 100)",
    "s <- dplyr::summarise(dplyr::group_by(j, grp), pay = sum(pay), n = dplyr::n())",
    # Values placed in a call by do.call() and by bquote() are data, not code.
    "w <- do.call(dplyr::mutate, list(ref, tag = d$patient[1:2]))",
    "one <- eval(bquote(dplyr::mutate(ref, tag = .(d$patient[[5]]))))",
    "message('note for ', d$patient[[1]])",
    "u <- dplyr::distinct(d, patient, .keep_all = TRUE)"
  )
  script <- file.path(dir, "pipeline.R")
  writeLines(lines, script)
  run <- function(...) {
    suppressWarnings(suppressMessages(
      audit_pipeline(script, open = FALSE, quiet = TRUE, ...)
    ))
  }
  words <- c("Zebedee", "Okafor", "okafor", "Quuxville", "Kilroy", "Xanadu", "Newcomer",
             "abc77", "north", "south", "North",
             "1917-03-08", "2077-06-06", "1901-01-01")
  # Numbers, and the dates as the day counts R stores.
  numbers <- c("123456", "246912", "370368", "493824", "617280", "740736", "9999",
               "555555", "-19292", "39238", "-25202")
  canaries <- c(words, numbers)
  leaked <- function(audit) {
    text <- pl_report_text(audit)
    canaries[vapply(canaries, function(k) grepl(k, text, fixed = TRUE), logical(1L))]
  }

  people(987654.123456, "Ada Okafor")
  first <- run(values = FALSE)
  expect_identical(leaked(first), character())
  expect_false(first$values)

  # A later run against the first, with a new patient and a moved total.
  people(555555.123456, "Newcomer Canary")
  second <- run(values = FALSE, baseline = first)
  expect_identical(leaked(second), character())
  # The same holds when the earlier run did record values.
  people(987654.123456, "Ada Okafor")
  open_first <- run()
  people(555555.123456, "Newcomer Canary")
  third <- run(values = FALSE, baseline = open_first)
  expect_identical(leaked(third), character())

  # And in the file that is written.
  html <- file.path(dir, "audit.html")
  suppressMessages(audit_export(second, html))
  text <- paste(readLines(html, warn = FALSE), collapse = "\n")
  expect_false(any(vapply(words, function(k) grepl(k, text, fixed = TRUE), logical(1L))))

  # What does not depend on values is still there.
  expect_true(all(c("future_date", "na_words", "join_unmatched", "warning") %in%
                    pl_codes(second)))
  # Constants written in the script are code and stay; values put into a call
  # while it ran are not.
  labels <- vapply(second$nodes, function(n) n$label %||% "", character(1L))
  expect_true("filter(pay > 100)" %in% labels)
  expect_true("mutate(tag = `<value>`)" %in% labels)
  expect_equal(pl_named(second, "k")$nrow, 4L)
  # The same pipeline with values does show them: the search above can find them.
  expect_true(all(c("Zebedee", "123456", "2077-06-06", "abc77") %in% leaked(open_first)))
})

test_that("with values = FALSE an error message is withheld too", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  csv <- file.path(dir, "one.csv")
  utils::write.csv(data.frame(patient = "Zebedee Quux"), csv, row.names = FALSE)
  path <- pl_script(c(
    sprintf("d <- read.csv('%s')", csv),
    "stop('no record for ', d$patient)"
  ), dir)
  expect_error(
    suppressMessages(audit_pipeline(path, open = FALSE, quiet = TRUE, values = FALSE)),
    "Zebedee"
  )
  audit <- audit_last()
  expect_true(audit$failed)
  expect_false(grepl("Zebedee", paste(unlist(unclass(audit)), collapse = " "), fixed = TRUE))
  expect_true("error" %in% pl_codes(audit))
  expect_match(audit$error$message, "withheld", fixed = TRUE)
  expect_false(any(grepl("Zebedee", cli::cli_fmt(print(audit)), fixed = TRUE)))

  # With values the message is kept, as before.
  expect_error(suppressMessages(audit_pipeline(path, open = FALSE, quiet = TRUE)), "Zebedee")
  expect_match(audit_last()$error$message, "no record for Zebedee Quux", fixed = TRUE)
})

test_that("a file read and written back in one pipe is seen as overwritten", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  f <- file.path(dir, "data.rds")
  saveRDS(data.frame(k = 1:3), f)
  audit <- pl_run(sprintf("readRDS('%s') |> dplyr::filter(k < 2) |> saveRDS('%s')", f, f))
  expect_equal(vapply(audit$io, `[[`, character(1L), "type"), c("read", "write"))
  expect_true(audit$io[[2L]]$overwrote_input)
  expect_true("raw_overwritten" %in% pl_codes(audit))
  ops <- vapply(audit$nodes, `[[`, character(1L), "op")
  expect_equal(unname(ops), c("readRDS", "filter"))
  expect_identical(readRDS(f), data.frame(k = 1L))
})

test_that("a join that does not match missing keys is not said to match them", {
  lines <- function(extra) c(
    "x <- data.frame(k = c(1, 2, NA), a = 1:3)",
    "y <- data.frame(k = c(1, NA), b = 1:2)",
    sprintf("j <- dplyr::left_join(x, y, by = 'k'%s)", extra)
  )
  never <- pl_run(lines(", na_matches = 'never'"))
  expect_false("join_na_keys" %in% pl_codes(never))
  expect_equal(pl_named(never, "j")$diag$na_matches, "never")
  expect_equal(pl_named(never, "j")$diag$n_only_x, 2L)

  default <- pl_run(lines(""))
  expect_true("join_na_keys" %in% pl_codes(default))
  expect_equal(pl_named(default, "j")$diag$n_only_x, 1L)

  # merge() has its own way of saying so.
  base <- pl_run(c(
    "x <- data.frame(k = c(1, 2, NA), a = 1:3)",
    "y <- data.frame(k = c(1, NA), b = 1:2)",
    "m <- merge(x, y, by = 'k', incomparables = NA)",
    "n <- merge(x, y, by = 'k')"
  ))
  flagged <- vapply(Filter(function(f) f$code == "join_na_keys", base$flags), `[[`,
                    character(1L), "node")
  expect_equal(flagged, pl_named(base, "n")$id)
})

test_that("merge() is labelled by the rows it keeps", {
  audit <- pl_run(c(
    "x <- data.frame(k = 1:3, a = 1:3)",
    "y <- data.frame(k = 2:4, b = 1:3)",
    "l <- merge(x, y, by = 'k', all.x = TRUE)",
    "r <- merge(x, y, by = 'k', all.y = TRUE)",
    "f <- merge(x, y, by = 'k', all = TRUE)",
    "i <- merge(x, y, by = 'k')",
    "b <- merge(x, y, by.x = 'k', by.y = 'k', all.x = TRUE, all.y = FALSE)"
  ))
  type <- function(name) pl_named(audit, name)$diag$type
  expect_equal(type("l"), "merge (left)")
  expect_equal(type("r"), "merge (right)")
  expect_equal(type("f"), "merge (full)")
  expect_equal(type("i"), "merge (inner)")
  expect_equal(type("b"), "merge (left)")
  expect_equal(pl_named(audit, "l")$diag$n_only_x, 1L)
  expect_true("join_unmatched" %in% pl_codes(audit))
})

test_that("a summary column that reuses an input name is a result, not a group", {
  audit <- pl_run(c(
    "d <- data.frame(g = c('a', 'a', 'b', NA), revenue = c(1, NA, 3, 4))",
    "s <- dplyr::summarise(dplyr::group_by(d, g), revenue = sum(revenue))",
    "t <- dplyr::summarise(d, revenue = sum(revenue), .by = g)",
    "u <- dplyr::summarise(d, dplyr::across(revenue, sum), .by = c(g))",
    "n <- dplyr::count(d, g)",
    "all <- dplyr::summarise(d, revenue = sum(revenue))"
  ))
  for (name in c("s", "t", "u")) {
    dg <- pl_named(audit, name)$diag
    expect_equal(dg$keys, "g", info = name)
    expect_equal(vapply(dg$na_results, `[[`, character(1L), "column"), "revenue", info = name)
    expect_equal(vapply(dg$na_keys, `[[`, character(1L), "column"), "g", info = name)
  }
  expect_equal(pl_named(audit, "n")$diag$keys, "g")
  expect_null(pl_named(audit, "n")$diag$na_results)
  expect_length(pl_named(audit, "all")$diag$keys, 0L)
  expect_equal(pl_named(audit, "all")$diag$na_results[[1L]]$column, "revenue")
  flags <- Filter(function(f) f$code == "summary_na", audit$flags)
  expect_setequal(vapply(flags, `[[`, character(1L), "node"),
                  vapply(c("s", "t", "u", "all"), function(nm) pl_named(audit, nm)$id, character(1L)))
  expect_true(all(vapply(Filter(function(f) f$code == "na_group", audit$flags),
                         function(f) identical(unlist(f$columns), "g"), logical(1L))))
})

test_that("each name of a table is checked against its own declared key", {
  audit <- pl_run(c(
    "x <- data.frame(id = 1:3, sku = c('a', 'a', 'b'))",
    "y <- x"
  ), keys = list(x = "id", y = "sku"))
  bad <- Filter(function(f) f$code == "key_invalid", audit$flags)
  expect_length(bad, 1L)
  expect_match(bad[[1L]]$title, "`sku` does not identify the rows of `y`", fixed = TRUE)
  expect_true(pl_named(audit, "x")$key$valid)

  # The other way round, the first name is the one with the problem.
  audit <- pl_run(c(
    "x <- data.frame(id = 1:3, sku = c('a', 'a', 'b'))",
    "y <- x"
  ), keys = list(x = "sku", y = "id"))
  bad <- Filter(function(f) f$code == "key_invalid", audit$flags)
  expect_length(bad, 1L)
  expect_match(bad[[1L]]$title, "rows of `x`", fixed = TRUE)
})

test_that("a table piped into bind_rows() is counted and comes first", {
  audit <- pl_run(c(
    "x <- data.frame(k = c(-1, 1, 2))",
    "a <- data.frame(k = 10)",
    "b <- data.frame(k = 20:21, extra = 'e')",
    "out <- x |> dplyr::filter(k > 0) |> dplyr::bind_rows(a, b)",
    "three <- dplyr::bind_rows(a, dplyr::filter(x, k > 0), dplyr::mutate(b, z = 1))",
    "parts <- rep(list(a), 20)",
    "many <- dplyr::bind_rows(parts)",
    "built <- dplyr::bind_rows(rep(list(a), 20))"
  ))
  out <- pl_named(audit, "out")
  expect_equal(out$diag$n_inputs, 3L)
  expect_equal(out$diag$rows, c(2L, 1L, 2L))
  expect_equal(audit$nodes[[out$parents[[1L]]]]$op, "filter")
  expect_equal(out$parents[2:3], c(pl_named(audit, "a")$id, pl_named(audit, "b")$id))
  expect_equal(out$diag$partial[[1L]]$column, "extra")
  expect_equal(out$diag$partial[[1L]]$missing_from, 2L)

  three <- pl_named(audit, "three")
  expect_equal(three$diag$rows, c(1L, 2L, 2L))
  expect_equal(vapply(three$parents, function(id) audit$nodes[[id]]$op, character(1L),
                      USE.NAMES = FALSE)[2:3], c("filter", "mutate"))
  # More inputs than the graph draws are still all counted.
  many <- pl_named(audit, "many")
  expect_equal(many$diag$n_inputs, 20L)
  expect_equal(sum(many$diag$rows), 20L)
  expect_equal(many$nrow, 20L)
  expect_null(many$diag$unaccounted)
  expect_gt(many$inputs_omitted, 0L)
  # A list put together inside the call cannot be read: said, not guessed.
  built <- pl_named(audit, "built")
  expect_equal(built$diag$unread, 1L)
  expect_equal(built$diag$unaccounted, 20L)

  # Tables that were there before the audit began are inputs in their own
  # right, not something made from the step in the pipe.
  env <- pl_env()
  env$x <- data.frame(k = c(-1, 1, 2))
  env$a <- data.frame(k = 10)
  audit <- suppressMessages(audit_pipeline({
    out <- x |> dplyr::filter(k > 0) |> dplyr::bind_rows(a)
    odd <- dplyr::bind_rows(a, x[x$k > 0, , drop = FALSE])
  }, env = env, open = FALSE, quiet = TRUE))
  out <- pl_named(audit, "out")
  expect_equal(out$diag$rows, c(2L, 1L))
  expect_equal(audit$nodes[[out$parents[[1L]]]]$op, "filter")
  expect_equal(audit$nodes[[out$parents[[2L]]]]$class, "source")
  expect_length(audit$nodes[[out$parents[[2L]]]]$parents, 0L)
  # An input the audit cannot follow is owned up to, with the rows it brought.
  odd <- pl_named(audit, "odd")
  expect_equal(odd$diag$n_inputs, 2L)
  expect_equal(odd$diag$unread, 1L)
  expect_equal(odd$diag$unaccounted, 2L)
})

test_that("a table read from a file descends from the last write, not from every one", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  f <- file.path(dir, "m.rds")
  csv <- file.path(dir, "log.csv")
  audit <- pl_run(c(
    "one <- data.frame(k = c(1, 1))",
    "two <- data.frame(k = 1:2)",
    sprintf("saveRDS(one, '%s')", f),
    sprintf("saveRDS(two, '%s')", f),
    sprintf("back <- readRDS('%s')", f),
    sprintf("write.table(one, '%s', sep = ',', row.names = FALSE)", csv),
    sprintf("write.table(two, '%s', sep = ',', row.names = FALSE, col.names = FALSE, append = TRUE)", csv),
    sprintf("both <- read.csv('%s')", csv)
  ))
  audit$via_file <- tidyaudit:::.pl_via_file(audit)
  from <- function(name) tidyaudit:::.pl_ancestors(audit, pl_named(audit, name)$id)
  one <- pl_named(audit, "one")$id
  two <- pl_named(audit, "two")$id
  expect_equal(audit$via_file[[pl_named(audit, "back")$id]], two)
  expect_false(one %in% from("back"))
  expect_true(all(c(one, two) %in% from("both")))
  expect_length(audit$via_file[[pl_named(audit, "both")$id]], 2L)
  # Appending keeps what was there, so nothing was lost by writing again.
  twice <- Filter(function(f) f$code == "written_twice", audit$flags)
  expect_length(twice, 1L)
  expect_match(twice[[1L]]$title, "m.rds", fixed = TRUE)
  # The repeated rows of `one` never reach `back`.
  out <- Filter(function(o) identical(o$label, "back"), audit$outputs)[[1L]]
  dup <- pl_flag(audit, "duplicate_rows")
  expect_false(dup$id %in% out$flags)
})

test_that("counts taken from a sample of a large column are given as estimates", {
  # Every one of 200,001 rows holds "N/A"; half of them are in the sample.
  all_na <- pl_run("big <- data.frame(v = rep('N/A', 200001L))")
  expect_match(pl_flag(all_na, "na_words")$title, "about 200,000 rows", fixed = TRUE)
  expect_false(grepl("100,000", pl_flag(all_na, "na_words")$title, fixed = TRUE))

  audit <- pl_run(
    "big <- data.frame(v = c(rep('N/A', 100001L), rep('x', 50000L), rep(' y', 50000L)))"
  )
  p <- audit$columns[[pl_named(audit, "big")$cols[[1L]]]]
  expect_true(p$approx)
  flag <- pl_flag(audit, "na_words")
  expect_match(flag$title, "about 100,000 rows", fixed = TRUE)
  expect_false(grepl("in 50,000 rows", flag$title, fixed = TRUE))
  expect_match(pl_flag(audit, "padded")$title, "about 50,000", fixed = TRUE)
  cov <- Filter(function(g) identical(g$kind, "sampled"), audit$coverage)[[1L]]
  expect_match(cov$text, "estimate", fixed = TRUE)
  expect_false(grepl("Counts, ranges and totals are exact", cov$text, fixed = TRUE))

  # A column small enough to read in full is counted exactly, and said so.
  small <- pl_run("few <- data.frame(v = rep(c('N/A', 'x'), 50))")
  expect_match(pl_flag(small, "na_words")$title, "in 50 rows", fixed = TRUE)
  expect_false(grepl("about", pl_flag(small, "na_words")$title, fixed = TRUE))
})

# ---- Where the report goes, inline input, embraced arguments, how a session ends ----

# Evaluate `code` with `dir` as the working directory.
pl_in_dir <- function(dir, code) {
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  force(code)
}

test_that("the report is written where it was asked for, wherever the session ends up", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  dir.create(file.path(dir, "jobs"))
  dir.create(file.path(dir, "data"))
  at <- function(...) file.path(dir, ...)

  # source(chdir = TRUE) is back in the caller's folder by the time the audit
  # of a script without audit_off() ends.
  writeLines("not a report", at("output.html"))
  writeLines(c(
    "tidyaudit::audit_on(report = 'output.html', quiet = TRUE, open = FALSE)",
    "x <- dplyr::filter(data.frame(a = 1:3), a > 1)"
  ), at("jobs", "run.R"))
  pl_in_dir(dir, source(file.path("jobs", "run.R"), chdir = TRUE, local = pl_env()))
  expect_true(pl_clean())
  expect_equal(readLines(at("output.html")), "not a report")
  expect_true(file.exists(at("jobs", "output.html")))
  expect_equal(normalizePath(audit_last()$report), normalizePath(at("jobs", "output.html")))

  # A script that changes directory and stays there.
  writeLines(c("setwd('data')", "x <- dplyr::filter(data.frame(a = 1:3), a > 1)"),
             at("mover.R"))
  audit <- pl_in_dir(dir, suppressMessages(
    audit_pipeline("mover.R", report = "moved.html", open = FALSE, quiet = TRUE,
                   env = pl_env())
  ))
  expect_true(file.exists(at("moved.html")))
  expect_false(file.exists(at("data", "moved.html")))
  expect_equal(normalizePath(audit$report), normalizePath(at("moved.html")))

  # audit_off() called from another folder than audit_on().
  writeLines(c(
    "tidyaudit::audit_on(report = 'tagged.html', quiet = TRUE, open = FALSE)",
    "x <- dplyr::filter(data.frame(a = 1:3), a > 1)",
    "setwd('data')",
    "tidyaudit::audit_off()"
  ), at("tagged.R"))
  pl_in_dir(dir, source("tagged.R", local = pl_env()))
  expect_true(pl_clean())
  expect_true(file.exists(at("tagged.html")))
  expect_false(file.exists(at("data", "tagged.html")))
})

test_that("scripts named by a relative path are found after an earlier one changes directory", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  dir.create(file.path(dir, "data"))
  writeLines(c("setwd('data')", "x <- data.frame(a = 1:3)"), file.path(dir, "one.R"))
  writeLines("y <- dplyr::filter(x, a > 1)", file.path(dir, "two.R"))
  env <- pl_env()
  audit <- pl_in_dir(dir, suppressMessages(
    audit_pipeline(c("one.R", "two.R"), open = FALSE, quiet = TRUE, env = env)
  ))
  expect_true(pl_clean())
  expect_false(audit$failed)
  expect_equal(nrow(env$y), 2L)
  expect_equal(unname(vapply(audit$scripts, `[[`, character(1L), "name")),
               c("one.R", "two.R"))
})

test_that("a script sourced with chdir = TRUE is shown as it was written", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  dir.create(file.path(dir, "jobs"))
  writeLines(c(
    "tidyaudit::audit_on(quiet = TRUE, open = FALSE)",
    "x <- dplyr::filter(data.frame(a = 1:3),   a > 1)"
  ), file.path(dir, "jobs", "run.R"))
  # Without source references R hands over the statements only, so the audit
  # reads the file itself, from a folder source() has already left.
  old <- options(keep.source = FALSE)
  on.exit(options(old), add = TRUE)
  pl_in_dir(dir, source(file.path("jobs", "run.R"), chdir = TRUE, local = pl_env()))
  expect_true(pl_clean())
  audit <- audit_last()
  stmt <- audit$statements[[pl_named(audit, "x")$stmt]]
  expect_equal(stmt$line1, 2L)
  expect_match(stmt$code, "(a = 1:3),   a > 1", fixed = TRUE)
})

test_that("an argument handed on with {{ }} is not evaluated again for what it injects", {
  lines <- c(
    "make_pred <- function() { n <<- n + 1L; quote(x > 1) }",
    "pick <- function(d, p) dplyr::filter(d, {{ p }})",
    "d <- data.frame(x = c(1, 2, NA))",
    "out <- pick(d, !!make_pred())",
    "seen <- dplyr::mutate(out, calls = n)"
  )
  plain <- pl_counted(lines, audited = FALSE)
  env <- pl_counted(lines)
  expect_equal(plain$n, 1L)
  expect_equal(env$n, 1L)
  expect_equal(env$seen$calls, plain$seen$calls)
  out <- pl_named(env$audit, "out")
  expect_equal(out$diag$dropped, 2L)
  expect_null(out$diag$na_dropped)
  expect_equal(out$diag$na_unchecked, "!!")

  # Whatever the route, the audited run calls the function as often as the
  # plain one does.
  same <- function(lines) {
    lines <- c("d <- data.frame(x = c(1, 2, NA))", lines)
    plain <- pl_counted(lines, audited = FALSE)
    audited <- pl_counted(lines)
    expect_equal(plain$n, 1L)
    expect_equal(audited$n, plain$n)
    expect_equal(nrow(audited$out), nrow(plain$out))
    pl_named(audited$audit, "out")$diag$na_unchecked
  }
  # Two helpers deep.
  expect_equal(same(c(
    "mk <- function() { n <<- n + 1L; quote(x > 1) }",
    "inner <- function(d, p) dplyr::filter(d, {{ p }})",
    "outer <- function(d, q) inner(d, {{ q }})",
    "out <- outer(d, !!mk())"
  )), "!!")
  # The argument belongs to the function around the one that filters.
  expect_equal(same(c(
    "mk <- function() { n <<- n + 1L; quote(x > 1) }",
    "pick <- function(d, p) { run <- function() dplyr::filter(d, {{ p }}); run() }",
    "out <- pick(d, !!mk())"
  )), "!!")
  # A column picked by a call, inside an argument that is handed on.
  expect_equal(same(c(
    "col <- function() { n <<- n + 1L; 'x' }",
    "pick <- function(d, p) dplyr::filter(d, {{ p }})",
    "out <- pick(d, .data[[col()]] > 1)"
  )), ".data[[")
  # The operators written as functions.
  expect_equal(same(c(
    "mk <- function() { n <<- n + 1L; 1 }",
    "out <- dplyr::filter(d, x > `!!`(mk()))"
  )), "!!")
  expect_equal(same(c(
    "mk <- function() { n <<- n + 1L; list(quote(x > 1)) }",
    "out <- dplyr::filter(d, `!!!`(mk()))"
  )), "!!")
  # `!!!` asks a vector with a class for its length and its names, which a
  # method of the script's could answer. One without a class is taken apart
  # for free, and a classed value injected whole with `!!` is not asked.
  audit <- pl_run(c(
    "d <- data.frame(x = c(1, 2, NA, 4), day = as.Date('2024-01-01') + c(0, 40, NA, 80))",
    "days <- as.Date(c('2024-01-15', '2024-12-31'))",
    "lims <- c(1, 3)",
    "first <- as.Date('2024-01-15')",
    "a <- dplyr::filter(d, dplyr::between(day, !!!days))",
    "b <- dplyr::filter(d, dplyr::between(x, !!!lims))",
    "c <- dplyr::filter(d, day > !!first)"
  ))
  expect_equal(pl_named(audit, "a")$diag$na_unchecked, "!!")
  expect_equal(pl_named(audit, "b")$diag$na_dropped, 1L)
  expect_equal(pl_named(audit, "c")$diag$na_dropped, 1L)
  env <- new.env()
  env$days <- as.Date("2024-01-15")
  env$lims <- c(1, 3)
  bound <- tidyaudit:::.pl_bound
  expect_true(bound(quote(days), env))
  expect_false(bound(quote(days), env, splice = TRUE))
  expect_true(bound(quote(lims), env, splice = TRUE))
  expect_false(bound(quote(nothing), env))
})

test_that("a value is only worked out again when it is written as plain constants", {
  value <- tidyaudit:::.pl_safe_value
  missing_marker <- function(x) inherits(x, "tidyaudit_missing")
  expect_equal(value(quote(c(1, 2, -3)), globalenv()), c(1, 2, -3))
  expect_equal(value(quote(list("a", 1:3)), globalenv()), list("a", 1:3))
  # An object put into the call could bring a method of the user's for c().
  obj <- structure(list(1), class = "counted")
  expect_true(missing_marker(value(bquote(c(.(obj), 2)), globalenv())))
  expect_true(missing_marker(value(bquote(c(.(c(1, 2)))), globalenv())))
  expect_true(missing_marker(value(quote(c(f(), 2)), globalenv())))
  expect_true(missing_marker(value(quote(c(x, 2)), emptyenv())))
})

test_that("a helper that hands its argument on is still checked for rows lost to NA", {
  audit <- pl_run(c(
    "d <- data.frame(x = c(1, NA, 3, 4))",
    "lim <- 1",
    "pick <- function(data, cond) dplyr::filter(data, {{ cond }})",
    "outer <- function(data, cond) pick(data, {{ cond }})",
    "dots <- function(data, ...) dplyr::filter(data, ...)",
    "a <- pick(d, x > 1)",
    "b <- outer(d, x > 1)",
    "c <- pick(d, x > !!lim)",
    "e <- dots(d, x > !!lim)",
    "f <- outer(d, .data[['x']] > lim)"
  ))
  for (nm in c("a", "b", "c", "e", "f")) {
    expect_equal(pl_named(audit, nm)$diag$na_dropped, 1L, info = nm)
  }
  expect_false("filter" %in% vapply(audit$coverage, `[[`, character(1L), "kind"))
})

test_that("data handed to a reader in the call is not taken for a file path", {
  skip_if_not_installed("jsonlite")
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  csv <- file.path(dir, "people.csv")
  writeLines(c("name,code", "Alba,QZX-71-4409", "Bruno,QZX-82-5510"), csv)
  text <- paste(readLines(csv), collapse = "\n")

  # What a reader was pointed at: only a path or a URL is kept as it is.
  info <- tidyaudit:::.pl_path_info
  for (given in list(I(text), text, I("one line"), charToRaw(text), c("a,b", "1,2\n"))) {
    expect_equal(info(given)[c("display", "kind")],
                 list(display = "<inline data>", kind = "inline"))
    expect_null(info(given)$key)
  }
  expect_equal(info(tidyaudit:::.pl_not_file("command"))$display, "<command>")
  expect_equal(info("")$display, "<console>")
  expect_null(info(stdout())$key)
  expect_equal(info(csv)$kind, "file")
  expect_equal(info(csv)$key, normalizePath(csv, winslash = "/"))
  expect_equal(info("https://example.org/a.csv")$kind, "url")
  # Each one is a source of its own.
  s <- new.env()
  s$files <- list()
  one <- tidyaudit:::.pl_file(s, I(text))
  two <- tidyaudit:::.pl_file(s, I(text))
  expect_false(identical(one$id, two$id))
  expect_false(any(grepl("QZX", c(names(s$files), unlist(s$files)), fixed = TRUE)))
  expect_identical(tidyaudit:::.pl_file(s, csv)$id, tidyaudit:::.pl_file(s, csv)$id)

  # Text given to base readers.
  lines <- c(
    sprintf("text <- paste(readLines('%s'), collapse = '\\n')", csv),
    "a <- utils::read.csv(text = text)",
    "b <- utils::read.table(text = text, sep = ',', header = TRUE)"
  )
  audit <- pl_run(lines, values = FALSE)
  files <- audit$files[c(pl_named(audit, "a")$file, pl_named(audit, "b")$file)]
  expect_equal(unname(vapply(files, `[[`, character(1L), "display")),
               rep("<inline data>", 2L))
  expect_length(unique(names(files)), 2L)
  expect_false(grepl("QZX", pl_report_text(audit), fixed = TRUE))

  # Text given where readr expects a file: `I()`, or anything with a line break.
  skip_if_not_installed("readr")
  lines <- c(
    sprintf("text <- paste(readLines('%s'), collapse = '\\n')", csv),
    "a <- readr::read_csv(I(text), show_col_types = FALSE)",
    "b <- readr::read_csv(text, show_col_types = FALSE)"
  )
  for (values in c(FALSE, TRUE)) {
    audit <- pl_run(lines, values = values)
    files <- audit$files[c(pl_named(audit, "a")$file, pl_named(audit, "b")$file)]
    expect_equal(unname(vapply(files, `[[`, character(1L), "display")),
                 rep("<inline data>", 2L))
    expect_false(any(vapply(files, `[[`, character(1L), "kind") == "file"))
    # Text given twice is two inputs, not one file read twice.
    expect_length(unique(names(files)), 2L)
    held <- unlist(lapply(audit$files, function(f) c(f$key, f$display)))
    expect_false(any(grepl("QZX", held, fixed = TRUE)))
    expect_equal(pl_named(audit, "a")$nrow, 2L)
  }
  report <- pl_report_text(pl_run(lines, values = FALSE))
  expect_false(grepl("QZX", report, fixed = TRUE))
  expect_false(grepl("Alba", report, fixed = TRUE))

  skip_if_not_installed("data.table")
  audit <- pl_run(c(
    sprintf("text <- paste(readLines('%s'), collapse = '\\n')", csv),
    "d <- data.table::fread(text)",
    "e <- data.table::fread(text = text)",
    "f <- data.table::fread(cmd = 'echo a,b')"
  ), values = FALSE)
  expect_equal(pl_named(audit, "d")$nrow, 2L)
  expect_equal(audit$files[[pl_named(audit, "d")$file]]$display, "<inline data>")
  expect_equal(audit$files[[pl_named(audit, "e")$file]]$display, "<inline data>")
  expect_equal(audit$files[[pl_named(audit, "f")$file]]$display, "<command>")
  expect_false(grepl("QZX", pl_report_text(audit), fixed = TRUE))
})

test_that("sources that are not files are never taken for the same file", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  csv <- file.path(dir, "in.csv")
  writeLines(c("a,b", "1,2", "3,4"), csv)
  # Two connections share a class and nothing else; so do two tables printed
  # to the console.
  lines <- c(
    sprintf("a <- utils::read.csv(file('%s'))", csv),
    sprintf("utils::write.csv(a, file('%s'))", file.path(dir, "out.csv")),
    "utils::write.table(a, '')",
    "utils::write.table(a, '')"
  )
  utils::capture.output(audit <- pl_run(lines))
  expect_false(any(c("raw_overwritten", "written_twice") %in% pl_codes(audit)))
  ids <- vapply(audit$files, `[[`, character(1L), "id")
  expect_length(ids, 4L)
  expect_equal(anyDuplicated(ids), 0L)
  expect_equal(unname(vapply(audit$files, `[[`, character(1L), "kind")), rep("other", 4L))
  # A file is still a file: read and then written under one path, it is flagged.
  audit <- pl_run(c(
    sprintf("a <- utils::read.csv('%s')", csv),
    sprintf("utils::write.csv(a, '%s')", csv)
  ))
  expect_true("raw_overwritten" %in% pl_codes(audit))
})

test_that("under Rscript an error fails the run however the session is told to end", {
  skip_on_cran()
  skip_if_not_installed("jsonlite")
  if (!is.null(asNamespace("tidyaudit")$.__DEVTOOLS__)) skip_if_not_installed("pkgload")
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  dir.create(file.path(dir, "sub"))
  report <- function(name) file.path(dir, name)
  # Does the report `name` hold `text`? FALSE when there is no such report.
  says <- function(name, text) {
    file.exists(report(name)) &&
      grepl(text, paste(readLines(report(name), warn = FALSE), collapse = "\n"), fixed = TRUE)
  }
  on <- function(name) sprintf("tidyaudit::audit_on(report = '%s', quiet = TRUE)", report(name))
  step <- "d <- dplyr::filter(data.frame(k = 1:3), k > 1)"

  # The script's own error option ends the session, and R runs `.Last()` on
  # the way out just as it does when a script reaches its end.
  opt <- pl_rscript(c(
    "options(error = function() quit(save = 'no', status = 1))",
    on("opt.html"), step, "stop('fatal words')", "never <- 1"
  ))
  expect_equal(opt$status, 1L)
  expect_true(says("opt.html", '"failed":true'))
  expect_true(says("opt.html", '"code":"error"'))
  expect_true(says("opt.html", "fatal words"))

  # The option written as an expression, quit() called by its full name, and
  # a status of 0: an error that nothing handled fails the run all the same.
  expr <- pl_rscript(c(
    "options(error = quote(base::q(save = 'no', status = 0)))",
    on("expr.html"), "x <- 1 + 'a'"
  ))
  expect_equal(expr$status, 0L)
  expect_true(says("expr.html", '"failed":true'))
  expect_true(says("expr.html", "non-numeric argument"))

  # A `.Last()` of the script's own takes the place of the audit's, and the
  # words of the error were seen before in a try().
  own <- pl_rscript(c(
    ".Last <- function() invisible(NULL)",
    on("own.html"),
    "f <- function() stop('same words')",
    "r <- try(f(), silent = TRUE)",
    "f()"
  ))
  expect_equal(own$status, 1L)
  expect_true(says("own.html", '"failed":true'))
  expect_true(says("own.html", "same words"))

  # The same `.Last()` in a script that reaches its end.
  fine <- pl_rscript(c(
    ".Last <- function() invisible(NULL)",
    on("fine.html"), "r <- try(stop('handled'), silent = TRUE)", step
  ))
  expect_equal(fine$status, 0L)
  expect_true(says("fine.html", '"failed":false'))
  expect_false(says("fine.html", '"code":"error"'))

  # A script that ends the session with a status other than 0 says it failed.
  status <- pl_rscript(c(
    on("status.html"), step, "if (nrow(d) < 5) quit(save = 'no', status = 3)"
  ))
  expect_equal(status$status, 3L)
  expect_true(says("status.html", '"failed":true'))
  expect_true(says("status.html", "The script ended the session with status 3."))
  expect_true(says("status.html", '"status":3'))
  expect_false(says("status.html", "Error: The script"))

  # One that ends it with 0 did not, even without `.Last()` being run.
  left <- pl_rscript(c(
    on("left.html"), step, "quit(save = 'no', status = 0, runLast = FALSE)", "never <- 1"
  ))
  expect_equal(left$status, 0L)
  expect_true(says("left.html", '"failed":false'))

  # An error option that lets the script carry on: the run ends well, and the
  # error that nothing handled is reported.
  carry <- pl_rscript(c(
    "options(error = expression(NULL))",
    on("carry.html"), "stop('skipped words')", step
  ))
  expect_equal(carry$status, 0L)
  expect_true(says("carry.html", '"failed":false'))
  expect_true(says("carry.html", '"code":"error_caught"'))
  expect_true(says("carry.html", "skipped words"))

  # audit_on() where no handler for the session can be registered: a halt is
  # still told from an ending by `.Last()`.
  inner <- pl_rscript(c(
    sprintf("suppressMessages(%s)", on("inner.html")), step, "stop('inner words')"
  ))
  expect_equal(inner$status, 1L)
  expect_true(says("inner.html", '"failed":true'))
  expect_true(says("inner.html", "inner words"))

  # The report goes where it was asked for when the script moves elsewhere,
  # and the handlers of the session are as the script left them.
  tidy <- pl_rscript(c(
    sprintf("setwd('%s')", dir),
    "globalCallingHandlers(error = function(e) NULL)",
    "tidyaudit::audit_on(report = 'here.html', quiet = TRUE)",
    step,
    "setwd('sub')",
    "tidyaudit::audit_off()",
    "cat('handlers left:', length(globalCallingHandlers()), '\\n')"
  ))
  expect_equal(tidy$status, 0L)
  expect_true(file.exists(report("here.html")))
  expect_false(file.exists(file.path(dir, "sub", "here.html")))
  expect_true(any(grepl("handlers left: 1", tidy$output, fixed = TRUE)))
})

test_that("a session that ends inside an audited script still leaves its audit", {
  skip_on_cran()
  skip_if_not_installed("jsonlite")
  if (!is.null(asNamespace("tidyaudit")$.__DEVTOOLS__)) skip_if_not_installed("pkgload")
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  report <- function(name) file.path(dir, name)
  says <- function(name, text) {
    file.exists(report(name)) &&
      grepl(text, paste(readLines(report(name), warn = FALSE), collapse = "\n"), fixed = TRUE)
  }
  script <- function(name, lines) {
    writeLines(lines, file.path(dir, name))
    file.path(dir, name)
  }
  quits <- "options(error = function() quit(save = 'no', status = 1))"
  step <- "d <- dplyr::filter(data.frame(k = 1:3), k > 1)"
  pipeline <- function(path, name) {
    sprintf("tidyaudit::audit_pipeline('%s', report = '%s', quiet = TRUE)", path, report(name))
  }

  # audit_pipeline() never gets to finish: the error option ends the session.
  steps <- script("steps.R", c(step, "stop('inside words')"))
  run <- pl_rscript(c(quits, pipeline(steps, "steps.html")))
  expect_equal(run$status, 1L)
  expect_true(says("steps.html", '"failed":true'))
  expect_true(says("steps.html", "inside words"))

  # Nor does source(), for a script that audits itself.
  tagged <- script("tagged.R", c(
    sprintf("tidyaudit::audit_on(report = '%s', quiet = TRUE)", report("tagged.html")),
    step, "stop('sourced words')"
  ))
  run <- pl_rscript(c(quits, sprintf("source('%s')", tagged)))
  expect_equal(run$status, 1L)
  expect_true(says("tagged.html", '"failed":true'))
  expect_true(says("tagged.html", "sourced words"))

  # A script that ends the session on purpose, with nothing wrong, after an
  # error in a script it sourced and handled.
  script("child.R", c("x <- 1", "stop('child words')"))
  early <- script("early.R", c(
    step,
    sprintf("{ tryCatch(source('%s'), error = function(e) NULL); quit(save = 'no', status = 0) }",
            file.path(dir, "child.R")),
    "never <- 1"
  ))
  run <- pl_rscript(pipeline(early, "early.html"))
  expect_equal(run$status, 0L)
  expect_true(says("early.html", '"failed":false'))
  expect_true(says("early.html", '"code":"error_caught"'))
  expect_true(says("early.html", "child words"))

  # One that ends it with a status other than 0, after an error it handled:
  # the status is what ended the run, and the error is a finding.
  bad <- script("bad.R", c(
    step,
    sprintf("{ tryCatch(source('%s'), error = function(e) NULL); quit(save = 'no', status = 2) }",
            file.path(dir, "child.R"))
  ))
  run <- pl_rscript(pipeline(bad, "bad.html"))
  expect_equal(run$status, 2L)
  expect_true(says("bad.html", '"failed":true'))
  expect_true(says("bad.html", "The script ended the session with status 2."))
  expect_true(says("bad.html", '"code":"error_caught"'))
})

# ---- Files the report must not replace, conditions read back, audits the script ends ----

test_that("the report is never written over a script or a file of the pipeline", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  at <- function(...) file.path(dir, ...)
  code <- "x <- dplyr::filter(data.frame(a = 1:3), a > 1)"
  writeLines(code, at("job.R"))
  run <- function(script, report) {
    suppressMessages(audit_pipeline(at(script), report = at(report), open = FALSE,
                                    quiet = TRUE, env = pl_env()))
  }
  same <- tidyaudit:::.pl_same_file
  expect_true(same(at("job.R"), at("job.R")))
  expect_false(same(at("job.R"), at("not-there.html")))
  expect_false(same(at("job.R"), dir))
  # A copy is another file, however alike.
  file.copy(at("job.R"), at("copy.html"), copy.date = TRUE)
  expect_false(same(at("job.R"), at("copy.html")))

  # A second name for the script. Nothing in the path of a hard link says so.
  if (isTRUE(suppressWarnings(file.link(at("job.R"), at("hard.html"))))) {
    expect_true(same(at("job.R"), at("hard.html")))
    expect_error(run("job.R", "hard.html"), "must not be one of the scripts")
    expect_equal(readLines(at("job.R")), code)
    expect_true(pl_clean())
  }

  made <- isTRUE(suppressWarnings(file.symlink(at("job.R"), at("soft.html"))))
  skip_if_not(made, "symbolic links cannot be made here")
  # A link to the script, and one that leads to it through another.
  file.symlink(at("soft.html"), at("chain.html"))
  expect_true(same(at("job.R"), at("soft.html")))
  expect_error(run("job.R", "soft.html"), "must not be one of the scripts")
  expect_error(run("job.R", "chain.html"), "must not be one of the scripts")
  expect_equal(readLines(at("job.R")), code)
  expect_true(pl_clean())

  # A script that the first one sources and a file it reads are only known
  # once the pipeline has run, so the question is asked again at the end.
  writeLines("y <- data.frame(b = 1:2)", at("child.R"))
  writeLines(c("a,b", "1,2"), at("in.csv"))
  writeLines(c(sprintf("source('%s')", at("child.R")),
               sprintf("z <- utils::read.csv('%s')", at("in.csv"))), at("main.R"))
  file.symlink(at("child.R"), at("to-child.html"))
  file.symlink(at("in.csv"), at("to-data.html"))
  for (report in c("to-child.html", "to-data.html")) {
    expect_warning(audit <- run("main.R", report), "would replace it")
    expect_null(audit$report)
    expect_false(audit$failed)
    expect_equal(pl_named(audit, "z")$nrow, 1L)
  }
  expect_equal(readLines(at("child.R")), "y <- data.frame(b = 1:2)")
  expect_equal(readLines(at("in.csv")), c("a,b", "1,2"))

  # A link the pipeline makes while it runs.
  writeLines(c(code, sprintf("file.symlink('%s', '%s')", at("late.R"), at("late.html"))),
             at("late.R"))
  expect_warning(audit <- run("late.R", "late.html"), "would replace it")
  expect_equal(readLines(at("late.R"))[[1L]], code)

  # Writing the report again later is held to the same rule. What the audit
  # keeps for it, where each script is on this machine, stays out of the
  # report.
  expect_error(audit_export(audit, at("late.R")), "would replace it")
  expect_error(audit_export(audit, at("late.html")), "would replace it")
  expect_equal(readLines(at("late.R"))[[1L]], code)
  expect_equal(audit$scripts[[1L]]$full, normalizePath(at("late.R"), winslash = "/"))
  expect_false(grepl('"full"', pl_report_text(audit), fixed = TRUE))

  # A report of its own is written, and written over the one from the last run.
  run("job.R", "fine.html")
  audit <- run("job.R", "fine.html")
  expect_equal(normalizePath(audit$report), normalizePath(at("fine.html")))
  expect_match(readLines(at("fine.html"), n = 1L), "DOCTYPE", fixed = TRUE)
})

test_that("reading a condition back runs none of what is injected into it", {
  # `!!!` takes everything the parser put after it, operators included: the
  # whole of `preds %then% build` is its operand, and runs when it is captured.
  lines <- c(
    "`%then%` <- function(lhs, f) f(lhs)",
    "build <- function(p) { n <<- n + 1L; p }",
    "preds <- list(quote(x > 1))",
    "d <- data.frame(x = c(1, 2, NA))",
    "out <- dplyr::filter(d, !!!preds %then% build)",
    "seen <- dplyr::mutate(out, calls = n)"
  )
  plain <- pl_counted(lines, audited = FALSE)
  env <- pl_counted(lines)
  expect_equal(plain$n, 1L)
  expect_equal(env$n, 1L)
  expect_equal(env$seen$calls, plain$seen$calls)
  expect_equal(pl_named(env$audit, "out")$diag$na_unchecked, "!!")
  expect_null(pl_named(env$audit, "out")$diag$na_dropped)

  # Whatever is injected and however, the function runs as often as it does
  # without the audit.
  same <- function(condition, setup = NULL) {
    lines <- c("d <- data.frame(x = c(1, 2, NA))",
               "tick <- function(v) { n <<- n + 1L; v }",
               "v <- 1", "lst <- list(quote(x > 1))", setup,
               sprintf("out <- dplyr::filter(d, %s)", condition))
    plain <- pl_counted(lines, audited = FALSE)
    audited <- pl_counted(lines)
    expect_equal(audited$n, plain$n, info = condition)
    expect_equal(nrow(audited$out), nrow(plain$out), info = condition)
    pl_named(audited$audit, "out")$diag
  }
  expect_equal(same("!!!lst[tick(1)]")$na_unchecked, "!!")
  expect_equal(same("!!!c(lst, tick(list()))")$na_unchecked, "!!")
  expect_equal(same("x > !!v ^ tick(1)")$na_unchecked, "!!")
  expect_equal(same("x > !!-tick(-1)")$na_unchecked, "!!")
  expect_equal(same("x > (!!v)[tick(1)]")$na_unchecked, "tick")
  expect_equal(same("x > !!c(v)[tick(1)]")$na_unchecked, "!!")
  expect_equal(same("x > !!v + tick(0)")$na_unchecked, "tick")
  expect_equal(same("dplyr::between(x, !!!c(v, tick(3)))")$na_unchecked, "!!")
  expect_equal(same("x > !!v %in% tick(1)", "`%in%` <- function(a, b) a")$na_unchecked, "%in%")
  # What is injected is a variable that holds a value: checked, and right.
  expect_equal(same("x > !!v")$na_dropped, 1L)
  expect_equal(same("!!!lst")$na_dropped, 1L)
  expect_equal(same("dplyr::between(x, !!!lims)", "lims <- c(2, 3)")$na_dropped, 1L)
  expect_equal(same("!!col > v", "col <- quote(x)")$na_dropped, 1L)
})

test_that("conditions worked out by hand are the ones rlang captures", {
  d <- data.frame(x = c(1, 2, NA, 4), y = c("a", NA, "c", "d"))
  n <- 0L
  tick <- function(v) {
    n <<- n + 1L
    v
  }
  v <- 2
  s <- quote(x)
  cl <- quote(x > 1)
  q <- rlang::quo(x > 1)
  nm <- "x"
  lst <- list(quote(x > 1), quote(x < 4))
  lims <- c(1, 3)
  as_written <- function(...) rlang::enquos0(...)
  as_run <- function(...) rlang::enquos(...)
  both <- function(text) {
    here <- environment(as_written)
    n <<- 0L
    mine <- tidyaudit:::.pl_conditions(eval(parse(text = sprintf("as_written(%s)", text))[[1L]], here))
    list(mine = mine, ran = n,
         theirs = function() eval(parse(text = sprintf("as_run(%s)", text))[[1L]], here))
  }
  value <- function(quo) {
    tryCatch(suppressWarnings(rlang::eval_tidy(quo, d)), error = function(e) "error")
  }

  # Forms the audit works out: nothing runs, and the result is rlang's.
  worked <- c(
    "x > 1", "x > !!v", "!!s > 1", "!!s > !!v", "!!q", "!!cl", "!!cl & !is.na(y)",
    "(!!s) > 1", "!!s + v * 2 > 3", "!!s * 2 + v > 3", "!!s %in% c(1, 2)",
    "!!s:4 > 2", "!!s > v + 1", "!!s == !!v | is.na(!!s)", ".data[[nm]] > 1",
    ".data[[!!nm]] > v", ".data[[s]] > 1", ".data[['x']] > !!v", "!!!lst",
    "dplyr::between(x, !!!lims)", "dplyr::between(!!s, !!!lims)", "x %in% c(!!!lims, 4)",
    "ifelse(!!s > 1, TRUE, NA)", "!!s > 1 & (function(z) z > !!v)(x)",
    "x > !!v + 1", "x > !!v * 2 - 1", "x == !!v %% 3", "x > 2^!!v", "x[!!v > 1] > 1",
    "(!!s > 1) & !(!!s > 3)", "x > -!!v"
  )
  for (text in worked) {
    got <- both(text)
    expect_null(got$mine$why, info = text)
    expect_equal(got$ran, 0L, info = text)
    theirs <- got$theirs()
    expect_length(got$mine$quos, length(theirs))
    for (i in seq_along(theirs)) {
      expect_identical(value(got$mine$quos[[i]]), value(theirs[[i]]), info = text)
    }
  }

  # Forms it leaves alone, without running anything to find out.
  left <- c(
    "x > !!tick(1)", "!!!tick(lst)", "!!!lst[tick(1)]", "x > !!v ^ tick(1)",
    "x > !!v[[tick(1)]]", "x > !!-tick(1)", "x > UQ(v)", "x > `!!`(v)",
    "c(`!!!`(lims))", ".data[[tick('x')]] > 1", ".data[[cl]] > 1", "x > !!nothing",
    "x > {{ nothing }}", "x > !!(v)", "x > !!!lims", "'{nm}' := x > 1",
    # rlang reads these with `!!` bound as tightly as a unary minus, which
    # moves the operators around it.
    "-!!v < x", "2 * !!v + x > 1", "x + !!v > 3", "x %in% !!v + 1", "2^!!v > x"
  )
  for (text in left) {
    got <- both(text)
    expect_false(is.null(got$mine$why), info = text)
    expect_equal(got$ran, 0L, info = text)
  }

  # An argument handed on with {{ }}, by one function and by two.
  pick <- function(p) tidyaudit:::.pl_conditions(rlang::enquos0({{ p }}))
  pick_run <- function(p) as_run({{ p }})
  outer <- function(p2) pick({{ p2 }})
  outer_run <- function(p2) pick_run({{ p2 }})
  # (An expectation captures its own arguments, and with them whatever they
  # inject, so each of these is worked out before it is looked at.)
  one <- pick(x > !!v)
  one_run <- pick_run(x > !!v)
  two <- outer(!!s > 1 & .data[[nm]] < 4)
  two_run <- outer_run(!!s > 1 & .data[[nm]] < 4)
  expect_null(one$why)
  expect_identical(value(one$quos[[1L]]), value(one_run[[1L]]))
  expect_null(two$why)
  expect_identical(value(two$quos[[1L]]), value(two_run[[1L]]))
  n <- 0L
  injected <- pick(x > !!tick(1))
  picked <- outer(.data[[tick("x")]] > 1)
  expect_equal(injected$why, "!!")
  expect_equal(picked$why, ".data[[")
  expect_equal(n, 0L)
  # A value is taken as it is; a quosure brings its own environment.
  held <- function() {
    p <- rlang::quo(x > 1)
    tidyaudit:::.pl_conditions(rlang::enquos0({{ p }}))
  }
  expect_identical(value(held()$quos[[1L]]), value(q))
  forced <- function(p) {
    force(p)
    tidyaudit:::.pl_conditions(rlang::enquos0(x > {{ p }}))
  }
  after <- forced(tick(1))
  expect_identical(value(after$quos[[1L]]), d$x > 1)
})

test_that("a condition that cannot be worked out again is not counted", {
  # The rows the conditions keep must be the rows the filter kept.
  audit <- pl_run(c(
    "d <- data.frame(x = c(1, 2, NA, 4))",
    "a <- dplyr::filter(d, x > 1)"
  ))
  expect_equal(pl_named(audit, "a")$diag$na_dropped, 1L)
  # A grouped table is filtered group by group, and worked out the same way.
  audit <- pl_run(c(
    "d <- data.frame(g = c('a', 'a', 'b', 'b'), x = c(1, NA, 3, 5))",
    "a <- dplyr::filter(dplyr::group_by(d, g), x >= mean(x, na.rm = TRUE))"
  ))
  expect_equal(pl_named(audit, "a")$diag$na_dropped, 1L)
  expect_equal(pl_named(audit, "a")$nrow, 2L)
})

test_that("an audit the script ends itself still knows how the run is going", {
  on.exit(pl_end(), add = TRUE)
  begin <- function() {
    s <- tidyaudit:::.pl_start("off", mode = "tags", env = pl_env(),
                               opts = tidyaudit:::.pl_opts())
    s$quiet <- TRUE
    tidyaudit:::.pl_script_begin(s, "<session>", n_stmts = NA_integer_)
    tidyaudit:::.pl_stmt_begin(s)
    s$callback <- TRUE
    s$errmsg <- geterrmessage()
    s
  }
  # audit_off() called from the script's error option: the error that brought
  # it there has not been handled.
  s <- begin()
  s$watch_errors <- TRUE
  tidyaudit:::.pl_on_error(simpleError("fatal words"))
  audit <- audit_off()
  expect_true(pl_clean())
  expect_true(audit$failed)
  expect_match(audit$error$message, "fatal words", fixed = TRUE)
  expect_true("error" %in% pl_codes(audit))

  # audit_off() called from `.Last()` after quit(status = 5).
  s <- begin()
  tidyaudit:::.pl_quitting(list(status = 5, runLast = TRUE))
  audit <- audit_off()
  expect_true(audit$failed)
  expect_equal(audit$error$status, 5L)
  expect_match(audit$error$message, "status 5", fixed = TRUE)

  # After quit(status = 0), and in the ordinary way: nothing is wrong.
  s <- begin()
  tidyaudit:::.pl_quitting(list(status = 0, runLast = TRUE))
  expect_false(audit_off()$failed)
  s <- begin()
  try(stop("handled long ago"), silent = TRUE)
  audit <- audit_off()
  expect_false(audit$failed)
  expect_null(audit$error)

  # Ending the audit says nothing about `.Last()`: that is for a session that
  # closes with the audit still running.
  facts <- list(closing = FALSE, callback = TRUE, error = NULL, status = NULL,
                last_ran = FALSE, own_last = FALSE, message = "new words")
  expect_false(tidyaudit:::.pl_exit_verdict(facts)$failed)
  facts$error <- "words"
  expect_true(tidyaudit:::.pl_exit_verdict(facts)$failed)

  # A script that cannot be parsed is where its error began, for as long as
  # it is open: R runs the error option before anything unwinds.
  flying <- function(open) {
    s <- new.env()
    s$fault <- list(stmt = NULL, script = "p2", message = "unexpected end of input")
    s$script <- if (open) "p2" else "p1"
    tidyaudit:::.pl_error_in_flight(s)
  }
  expect_equal(flying(open = TRUE), "unexpected end of input")
  expect_null(flying(open = FALSE))
})

test_that("a child script that does not parse is handled, or stops the run, like any other", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  bad <- file.path(dir, "bad.R")
  writeLines("x <- {", bad)
  # Handled by the caller, which then fails for a reason of its own: the
  # run stopped at that second error, and the first is a finding.
  main <- pl_script(c(
    "d <- data.frame(a = 1:3)",
    sprintf("{ tryCatch(source('%s'), error = function(e) NULL); stop('a later error') }", bad)
  ))
  on.exit(unlink(main), add = TRUE)
  expect_error(suppressMessages(audit_pipeline(main, open = FALSE, quiet = TRUE)),
               "a later error")
  audit <- audit_last()
  expect_true(audit$failed)
  expect_match(audit$error$message, "a later error", fixed = TRUE)
  expect_match(audit$error$where, basename(main), fixed = TRUE)
  expect_match(pl_flag(audit, "error_caught")$title, "could not be read as R code", fixed = TRUE)

  # Not handled: the run stopped where the script could not be read.
  main2 <- pl_script(c("d <- data.frame(a = 1:3)", sprintf("source('%s')", bad)))
  on.exit(unlink(main2), add = TRUE)
  expect_error(suppressMessages(audit_pipeline(main2, open = FALSE, quiet = TRUE)))
  audit <- audit_last()
  expect_true(audit$failed)
  expect_match(audit$error$where, "bad.R", fixed = TRUE)
  expect_false("error_caught" %in% pl_codes(audit))
})

test_that("under Rscript an audit ended on the way out of a failing run says so", {
  skip_on_cran()
  skip_if_not_installed("jsonlite")
  if (!is.null(asNamespace("tidyaudit")$.__DEVTOOLS__)) skip_if_not_installed("pkgload")
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  report <- function(name) file.path(dir, name)
  says <- function(name, text) {
    file.exists(report(name)) &&
      grepl(text, paste(readLines(report(name), warn = FALSE), collapse = "\n"), fixed = TRUE)
  }
  on <- function(name) sprintf("tidyaudit::audit_on(report = '%s', quiet = TRUE)", report(name))
  step <- "d <- dplyr::filter(data.frame(k = 1:3), k > 1)"

  # The error option ends the audit itself, then the session.
  opt <- pl_rscript(c(
    "options(error = function() { tidyaudit::audit_off(); quit(save = 'no', status = 1) })",
    on("opt.html"), step, "stop('fatal words')"
  ))
  expect_equal(opt$status, 1L)
  expect_true(says("opt.html", '"failed":true'))
  expect_true(says("opt.html", '"code":"error"'))
  expect_true(says("opt.html", "fatal words"))

  # The option written as an expression, for an error R raises itself: no
  # call of the script's is under way then. Ending the audit there must not
  # get in the way of what the option does next.
  expr <- pl_rscript(c(
    "options(error = quote({tidyaudit::audit_off(); q(save = 'no', status = 1)}))",
    on("expr.html"), step, "x <- 1 + 'a'", "cat('the script went on\\n')"
  ))
  expect_equal(expr$status, 1L)
  expect_false(any(grepl("went on|wrapup", expr$output)))
  expect_true(says("expr.html", '"failed":true'))
  expect_true(says("expr.html", "non-numeric argument"))

  # `.Last()` ends the audit, after the script has left with a status.
  last <- pl_rscript(c(
    ".Last <- function() tidyaudit::audit_off()",
    on("last.html"), step, "quit(save = 'no', status = 5)"
  ))
  expect_equal(last$status, 5L)
  expect_true(says("last.html", '"failed":true'))
  expect_true(says("last.html", "status 5"))

  # audit_off() itself as `.Last()`, in a script that reaches its end, and
  # in one that leaves from inside tryCatch(): the status is the script's.
  fine <- pl_rscript(c(".Last <- tidyaudit::audit_off", on("fine.html"), step))
  expect_equal(fine$status, 0L)
  expect_true(says("fine.html", '"failed":false'))
  expect_false(says("fine.html", '"code":"error"'))
  inside <- pl_rscript(c(
    ".Last <- tidyaudit::audit_off", on("inside.html"), step,
    "tryCatch(quit(save = 'no', status = 6), error = function(e) NULL)"
  ))
  expect_equal(inside$status, 6L)
  expect_true(says("inside.html", "status 6"))

  # A script that cannot be parsed, and an error option that leaves quietly:
  # q() ends the session with status 0, and nothing carried on.
  bad <- file.path(dir, "bad.R")
  writeLines("x <- {", bad)
  parse <- pl_rscript(c(
    "options(error = q)",
    sprintf("tidyaudit::audit_pipeline('%s', report = '%s', quiet = TRUE)", bad,
            report("parse.html"))
  ))
  expect_equal(parse$status, 0L)
  expect_true(says("parse.html", '"failed":true'))
  expect_true(says("parse.html", '"code":"error"'))
  expect_false(says("parse.html", '"code":"error_caught"'))

  # The one braced expression of a sourced script that audits itself: what is
  # left of it after audit_on() runs unseen, and an error in it is told by
  # the message R reports.
  block <- file.path(dir, "block.R")
  writeLines(c("{", on("block.html"), step, "stop('block words')", "}"), block)
  rest <- pl_rscript(c("options(error = q)", sprintf("source('%s')", block)))
  expect_equal(rest$status, 0L)
  expect_true(says("block.html", '"failed":true'))
  expect_true(says("block.html", "block words"))
})


# ---- What a plain run shows: source(), condition calls, attach messages, methods, re-reads ----

test_that("source() takes its arguments the way base R's does", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  child <- file.path(dir, "child.R")
  writeLines(c("x <- 41", "x + 1"), child)
  lines <- c(
    # Expressions handed over directly, with no file at all.
    "a <- source(exprs = quote(1 + 1))$value",
    # The fourth argument of source() is `print.eval`, not `chdir`.
    sprintf("b <- utils::capture.output(source('%s', FALSE, FALSE, TRUE))", child),
    # An argument the audit does not handle itself is passed on, not dropped.
    sprintf("c <- utils::capture.output(source('%s', print.eval = TRUE))", child),
    "wrong <- tryCatch(source('nowhere.R', local = 'yes'), error = function(e) conditionMessage(e))"
  )
  plain <- pl_counted(lines, audited = FALSE)
  env <- pl_counted(lines)
  expect_identical(env$a, 2)
  expect_identical(env$b, "[1] 42")
  expect_identical(env$c, "[1] 42")
  for (nm in c("a", "b", "c", "wrong")) expect_identical(env[[nm]], plain[[nm]])
  expect_false(isTRUE(env$audit$failed))

  # A script sourced the ordinary way is still audited statement by statement.
  env <- pl_counted(c(
    sprintf("child <- '%s'", child),
    "source(child, local = TRUE)",
    "d <- data.frame(k = x)"
  ))
  expect_equal(env$x, 41)
  expect_length(env$audit$scripts, 2L)
})

test_that("a sourced script can ask which file it is", {
  skip_on_cran()
  if (!is.null(asNamespace("tidyaudit")$.__DEVTOOLS__)) skip_if_not_installed("pkgload")
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  who <- file.path(dir, "who.R")
  master <- file.path(dir, "master.R")
  writeLines("cat('I am', basename(sys.frame(1)$ofile), '\\n')", who)
  writeLines(sprintf("source('%s')", who), master)

  # At the top of a session, the first frame is the call to source() itself.
  tagged <- pl_rscript(c(
    "tidyaudit::audit_on(open = FALSE, quiet = TRUE)",
    sprintf("source('%s')", who)
  ))
  expect_equal(tagged$status, 0L)
  expect_true(any(grepl("I am who.R", tagged$output, fixed = TRUE)))

  # audit_pipeline() stands where source('master.R') would.
  run <- pl_rscript(sprintf(
    "a <- tidyaudit::audit_pipeline('%s', open = FALSE, quiet = TRUE)", master
  ))
  expect_equal(run$status, 0L)
  expect_true(any(grepl("I am master.R", run$output, fixed = TRUE)))
})

test_that("warnings and errors of a reader or writer name the call as it was written", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  txt <- file.path(dir, "t.txt")
  rds <- file.path(dir, "x.rds")
  cat("a b\n1 2", file = txt)   # no final line break: read.table() warns
  lines <- c(
    sprintf("w <- tryCatch(read.table('%s', header = TRUE), warning = function(w) conditionCall(w))", txt),
    "e <- tryCatch(saveRDS(1, file = 3), error = function(e) conditionCall(e))",
    # How many calls stand between the statement and the warning.
    "depth <- local({",
    "  d0 <- sys.nframe()",
    "  d <- NA",
    sprintf("  withCallingHandlers(read.table('%s', header = TRUE), warning = function(w) {", txt),
    "    d <<- sys.nframe() - d0",
    "    invokeRestart('muffleWarning')",
    "  })",
    "  d",
    "})",
    sprintf("saveRDS(data.frame(a = 1:2), '%s')", rds),
    sprintf("back <- readRDS('%s')", rds),
    sprintf("tab <- suppressWarnings(read.table('%s', header = TRUE))", txt)
  )
  plain <- pl_counted(lines, audited = FALSE)
  env <- pl_counted(lines)
  expect_identical(env$w, plain$w)
  expect_identical(env$e, plain$e)
  expect_identical(env$depth, plain$depth)
  expect_identical(as.character(env$w[[1L]]), "read.table")

  # Their own exit handlers leave the audit's in place: every call is recorded.
  ops <- vapply(env$audit$io, `[[`, character(1L), "op")
  expect_equal(sum(ops == "saveRDS"), 1L)
  expect_equal(sum(ops == "readRDS"), 1L)
  expect_equal(sum(ops == "read.table"), 2L)
  files <- vapply(env$audit$files, `[[`, character(1L), "display")
  expect_setequal(files, c(txt, rds))
  expect_identical(env$back, plain$back)
  expect_true(pl_clean())
})

test_that("a method registered for a basic type is code of the user's too", {
  table <- asNamespace("stats")[[".__S3MethodsTable__."]]
  skip_if(exists("median.difftime", envir = table, inherits = FALSE))
  on.exit({
    if (exists("median.difftime", envir = table, inherits = FALSE)) {
      rm(list = "median.difftime", envir = table)
    }
  }, add = TRUE)
  # Defined under another name and registered, so no `median.difftime` is to
  # be found by looking through the script's variables.
  env <- pl_counted(c(
    "middle <- function(x, ...) { n <<- n + 1L; stats::median(unclass(x), na.rm = TRUE) }",
    "registerS3method('median', 'difftime', middle)",
    "d <- data.frame(gap = as.difftime(c(1, 5, NA, 9), units = 'days'))",
    "out <- dplyr::filter(d, as.numeric(gap) > median(gap))"
  ))
  expect_equal(nrow(env$out), 1L)
  expect_equal(env$n, 1L)
  expect_equal(pl_named(env$audit, "out")$diag$na_unchecked, "a method defined in the script")
})

test_that("a statement that warns thousands of times keeps a bounded record", {
  lines <- c(
    "for (i in 1:3000) warning('same words')",
    "for (i in 1:300) warning(paste('row', i))",
    "for (i in 1:50) message('progress ', i)",
    "d <- data.frame(x = c('1', 'a', 'b'))",
    "out <- transform(d, y = vapply(x, function(v) as.numeric(v), 0))"
  )
  audit <- pl_run(lines)
  st <- unname(audit$statements)
  expect_identical(st[[1L]]$warnings, "same words")
  expect_equal(st[[1L]]$n_warnings, 3000L)
  expect_lte(length(st[[2L]]$warnings), 100L)
  expect_equal(st[[2L]]$n_warnings, 300L)
  # Messages are the script's own output, and nothing reads them back.
  expect_null(st[[3L]]$messages)
  titles <- vapply(Filter(function(f) identical(f$code, "warning"), audit$flags),
                   `[[`, character(1L), "title")
  expect_true("1 warning: same words" %in% titles)
  expect_true(any(grepl("^More than 100 different warnings: row 1$", titles)))
  expect_identical(pl_named(audit, "out")$warnings, "NAs introduced by coercion")

  # Without their text all warnings look alike, and every one is counted.
  audit <- pl_run(lines[1:2], values = FALSE)
  titles <- vapply(Filter(function(f) identical(f$code, "warning"), audit$flags),
                   `[[`, character(1L), "title")
  expect_true(any(startsWith(titles, "3000 warnings ")))
  expect_true(any(startsWith(titles, "300 warnings ")))
})

test_that("a package attached behind the audit's back announces itself as usual", {
  skip_on_cran()
  if (!is.null(asNamespace("tidyaudit")$.__DEVTOOLS__)) skip_if_not_installed("pkgload")
  # pacman::p_load(), librarian::shelf() and their like call library() from
  # inside their own namespace, where the audit's stand-in is not seen.
  attach <- c(
    "loader <- function(pkg) library(pkg, character.only = TRUE)",
    "environment(loader) <- asNamespace('stats')",
    "loader('dplyr')"
  )
  plain <- pl_rscript(c(attach, "cat('done\\n')"))
  audited <- pl_rscript(c(
    "tidyaudit::audit_on(open = FALSE, quiet = TRUE)",
    attach,
    "cat('done\\n')",
    "kept <- filter(data.frame(x = c(1, NA, 3)), x > 1)",
    "a <- tidyaudit::audit_off()",
    "cat('steps:', vapply(a$nodes, function(n) n$op, ''), '\\n')"
  ))
  expect_equal(audited$status, 0L)
  expect_false(any(grepl("tidyaudit:shims", audited$output, fixed = TRUE)))
  announced <- function(out) out[seq_len(match("done", out))]
  expect_identical(announced(audited$output), announced(plain$output))
  expect_true(any(grepl("package:stats", plain$output, fixed = TRUE)))
  # The verbs of the package are followed from that statement on.
  expect_true(any(grepl("^steps: .*filter", audited$output)))
})

test_that("read.table() called directly is checked for what type guessing cost", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  csv <- file.path(dir, "z.csv")
  writeLines(c("zip,v", "00123,1", "04567,2"), csv)
  audit <- pl_run(c(
    sprintf("f <- '%s'", csv),
    "a <- read.table(f, header = TRUE, sep = ',')",
    "b <- read.table(f, TRUE, ',', row.names = NULL)",
    "comma <- function() ','",
    "c <- read.table(f, header = TRUE, sep = comma())",
    "d <- read.csv(f)"
  ))
  lost <- function(name) {
    vapply(pl_named(audit, name)$diag$lost_zeros, `[[`, character(1L), "column")
  }
  expect_identical(lost("a"), "zip")
  expect_identical(lost("b"), "zip")
  expect_identical(lost("d"), "zip")
  # An argument written as a call is not worked out a second time, so that
  # file is not read again.
  expect_length(lost("c"), 0L)
  expect_length(audit$notes, 0L)
})

test_that("a writer that converts its input as it goes is still seen to write it", {
  skip_if_not_installed("arrow")
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  out <- function(name) file.path(dir, name)
  # arrow's writers replace their `x` with a Table before they return.
  audit <- pl_run(c(
    "d <- data.frame(id = 1:4, v = c(1, 5, NA, 9))",
    sprintf("arrow::write_parquet(d, '%s')", out("named.parquet")),
    sprintf("d |> dplyr::filter(v > 2) |> arrow::write_feather('%s')", out("piped.feather")),
    # What reaches the writer here is not the table a verb returned.
    sprintf("arrow::write_parquet(utils::head(dplyr::filter(d, v > 2), 1), '%s')", out("other.parquet")),
    sprintf("saveRDS(dplyr::filter(d, v > 2)$v, '%s')", out("column.rds")),
    sprintf("back <- arrow::read_parquet('%s')", out("named.parquet"))
  ))
  writes <- Filter(function(io) identical(io$type, "write"), audit$io)
  expect_equal(vapply(writes, `[[`, character(1L), "op"), c("write_parquet", "write_feather"))
  expect_equal(vapply(writes, `[[`, numeric(1L), "nrow"), c(4, 2))
  expect_equal(writes[[1L]]$node, pl_named(audit, "d")$id)
  expect_equal(audit$nodes[[writes[[2L]]$node]]$op, "filter")
  # The file read back descends from the table that was written to it.
  expect_equal(pl_named(audit, "back")$file, writes[[1L]]$file)
  expect_true(all(file.exists(out(c("named.parquet", "piped.feather", "other.parquet")))))
})

test_that("a verb reached through a helper is labelled with what it was given", {
  audit <- pl_run(c(
    "d <- data.frame(x = c(1, 2, NA, 4), g = c('a', 'b', 'a', 'b'))",
    "keep <- function(data, ...) dplyr::filter(data, ...)",
    "through <- function(data, ...) keep(data, ...)",
    "one <- keep(d, x > 1)",
    "two <- through(d, x > 1, g == 'a')"
  ))
  expect_equal(pl_named(audit, "one")$label, "filter(x > 1)")
  expect_equal(pl_named(audit, "one")$diag$na_dropped, 1L)
  expect_equal(pl_named(audit, "two")$label, "filter(x > 1, g == \"a\")")
})

test_that("an audit that cannot start leaves nothing behind", {
  on.exit(pl_end(), add = TRUE)
  local_mocked_bindings(.pl_script_begin = function(...) stop("no script"),
                        .package = "tidyaudit")
  expect_error(audit_on(open = FALSE, quiet = TRUE), "no script")
  expect_true(pl_clean())
  expect_false("tidyaudit-pipeline" %in% getTaskCallbackNames())
  expect_error(audit_off(), "No pipeline audit is running")
})

test_that("the time the audit reports for itself includes putting the result together", {
  local_mocked_bindings(.pl_flags = function(x) {
    Sys.sleep(0.3)
    list()
  }, .package = "tidyaudit")
  audit <- pl_run("d <- data.frame(a = 1)")
  expect_gte(audit$overhead, 0.3)
  expect_gte(audit$duration, audit$overhead)
})


# ---- Scripts and scopes the audit must not lose, and reading again without running or waiting ----

test_that("a script handed on to source() is a script of the pipeline all the same", {
  dir <- pl_dir()
  on.exit({
    unlink(dir, recursive = TRUE)
    suppressWarnings(rm(list = c("pl_probe_x", "pl_probe_y"), envir = globalenv()))
  }, add = TRUE)
  at <- function(...) file.path(dir, ...)
  run <- function(script, report = NULL, ...) {
    suppressMessages(audit_pipeline(at(script), report = if (!is.null(report)) at(report),
                                    open = FALSE, quiet = TRUE, env = pl_env(), ...))
  }
  writeLines("y <- data.frame(b = 1:2)", at("child.R"))
  # Arguments the audit hands on to source(): a fourth one, and one by name.
  # And source() by its full name, which is the same function.
  writeLines(sprintf("source('%s', TRUE, FALSE, FALSE)", at("child.R")), at("fourth.R"))
  writeLines(sprintf("source('%s', encoding = 'UTF-8')", at("child.R")), at("named.R"))
  writeLines(sprintf("base::source('%s')", at("child.R")), at("spelled.R"))
  writeLines(sprintf("base::source('%s', print.eval = FALSE)", at("child.R")), at("both.R"))
  for (script in c("fourth.R", "named.R", "spelled.R", "both.R")) {
    audit <- run(script)
    full <- unlist(lapply(audit$scripts, `[[`, "full"), use.names = FALSE)
    expect_true(normalizePath(at("child.R"), winslash = "/") %in% full)
    expect_false(audit$failed)
  }

  # It runs where the scripts of the pipeline run, not in the global
  # environment, whatever else the call says.
  assign("pl_probe_x", 1000, envir = globalenv())
  writeLines("pl_probe_y <- pl_probe_x + 1", at("adds.R"))
  writeLines(c("pl_probe_x <- 10",
               sprintf("source('%s', encoding = 'UTF-8')", at("adds.R")),
               sprintf("source('%s', print.eval = FALSE)", at("adds.R")),
               sprintf("base::source('%s')", at("adds.R"))), at("scoped.R"))
  env <- pl_env()
  suppressMessages(audit_pipeline(at("scoped.R"), env = env, open = FALSE, quiet = TRUE))
  expect_equal(env$pl_probe_y, 11)
  expect_false(exists("pl_probe_y", envir = globalenv(), inherits = FALSE))
  expect_equal(get("pl_probe_x", envir = globalenv()), 1000)

  # An argument source() never looks at is not evaluated here either.
  writeLines(sprintf("source('%s', max.deparse.length = stop('never asked for'))", at("child.R")),
             at("lazy.R"))
  expect_false(run("lazy.R")$failed)

  # So the report is not written over it, under whatever name.
  made <- isTRUE(suppressWarnings(file.symlink(at("child.R"), at("to-child.html"))))
  skip_if_not(made, "symbolic links cannot be made here")
  for (script in c("fourth.R", "named.R", "spelled.R", "both.R")) {
    expect_warning(audit <- run(script, "to-child.html"), "would replace it")
    expect_null(audit$report)
    expect_equal(readLines(at("child.R")), "y <- data.frame(b = 1:2)")
  }
})

test_that("the report replaces nothing but an earlier report", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  at <- function(...) file.path(dir, ...)
  writeLines("x <- dplyr::filter(data.frame(a = 1:3), a > 1)", at("job.R"))
  run <- function(script, report) {
    suppressMessages(audit_pipeline(at(script), report = at(report), open = FALSE,
                                    quiet = TRUE, env = pl_env()))
  }
  # Somebody's page.
  writeLines("<html><body>my notes</body></html>", at("notes.html"))
  expect_warning(audit <- run("job.R", "notes.html"), "is not an audit report")
  expect_null(audit$report)
  expect_equal(readLines(at("notes.html")), "<html><body>my notes</body></html>")
  expect_error(audit_export(audit, at("notes.html")), "would replace it")

  # An empty file, and the report of an earlier run, are replaced.
  file.create(at("empty.html"))
  expect_match(readLines(run("job.R", "empty.html")$report, n = 1L), "DOCTYPE", fixed = TRUE)
  expect_match(readLines(run("job.R", "empty.html")$report, n = 1L), "DOCTYPE", fixed = TRUE)

  # Asked of the path itself.
  may <- tidyaudit:::.pl_replaceable
  expect_true(may(at("not-there.html")))
  expect_true(may(at("empty.html")))
  expect_false(may(at("notes.html")))
  expect_false(may(at("job.R")))
  expect_false(may(dir))

  # A script run by means the audit does not follow is not known to be one,
  # and is still not replaced.
  writeLines("z <- 1", at("unseen.R"))
  writeLines(sprintf("sys.source('%s', envir = environment())", at("unseen.R")), at("main.R"))
  made <- isTRUE(suppressWarnings(file.symlink(at("unseen.R"), at("to-unseen.html"))))
  skip_if_not(made, "symbolic links cannot be made here")
  # A link is judged by the file behind it, whatever size the link reports.
  file.symlink(at("empty.html"), at("to-report.html"))
  file.symlink(at("to-unseen.html"), at("chain.html"))
  expect_false(may(at("to-unseen.html")))
  expect_false(may(at("chain.html")))
  expect_true(may(at("to-report.html")))
  expect_warning(audit <- run("main.R", "to-unseen.html"), "would replace it")
  expect_warning(audit <- run("main.R", "chain.html"), "would replace it")
  expect_equal(readLines(at("unseen.R")), "z <- 1")
  expect_match(readLines(run("job.R", "to-report.html")$report, n = 1L), "DOCTYPE", fixed = TRUE)
  expect_equal(readLines(at("unseen.R")), "z <- 1")
})

test_that("an argument handed on through `...` is read where it was written", {
  dir <- pl_dir()
  on.exit({
    unlink(dir, recursive = TRUE)
    suppressWarnings(rm(list = c("pl_probe_path", "pl_probe_key"), envir = globalenv()))
  }, add = TRUE)
  csv <- file.path(dir, "codes.csv")
  writeLines(c("zip,v", "00123,1", "04567,2"), csv)
  # Variables of the session that share a name with a helper's argument.
  assign("pl_probe_path", "PL-PROBE-NOT-A-PATH", envir = globalenv())
  assign("pl_probe_key", "other", envir = globalenv())
  lines <- c(
    "readit <- function(...) read.table(..., header = TRUE, sep = ',')",
    "loadit <- function(pl_probe_path) readit(pl_probe_path)",
    sprintf("codes <- loadit('%s')", csv),
    "d1 <- data.frame(k = 1:3, other = c(1, 1, 2))",
    "d2 <- data.frame(k = c(1, 2, 2), other = c(1, 1, 9), w = 1)",
    "joiner <- function(a, b, ...) merge(a, b, ...)",
    "joined <- (function(pl_probe_key) joiner(d1, d2, by = pl_probe_key))('k')",
    "a <- data.frame(k = 1:5)",
    "b <- data.frame(k = 1:7)",
    "p <- data.frame(k = 1)",
    "q <- data.frame(k = 2:3)",
    "stack <- function(...) dplyr::bind_rows(...)",
    "both <- (function(a, b) stack(a, b))(p, q)"
  )
  for (values in c(TRUE, FALSE)) {
    audit <- pl_run(lines, values = values)
    text <- pl_report_text(audit)
    expect_false(grepl("PL-PROBE-NOT-A-PATH", text, fixed = TRUE))
    shown <- vapply(audit$files, `[[`, character(1L), "display")
    expect_false(any(grepl("PL-PROBE", shown, fixed = TRUE)))
    # The keys of the merge are the ones it was given, not the session's.
    expect_equal(pl_named(audit, "joined")$diag$by_x, "k")
    # The tables bound are the ones handed down, not their namesakes.
    both <- pl_named(audit, "both")
    expect_equal(both$parents, c(pl_named(audit, "p")$id, pl_named(audit, "q")$id))
    expect_equal(both$diag$rows, c(1L, 2L))
  }
  # The label still shows what the helper was given.
  expect_match(pl_named(audit, "both")$label, "bind_rows(a, b)", fixed = TRUE)
})

test_that("a table named in an expression is found where the expression was written", {
  audit <- pl_run(c(
    "ref <- data.frame(k = 1:3, r = 1)",
    "other <- data.frame(k = 1:3, o = 2)",
    "d <- data.frame(k = 1:3)",
    # The helper's argument shares its name with a table of the script.
    "f <- function(ref) dplyr::left_join(d, utils::head(ref, 2), by = 'k')",
    "out <- f(other)"
  ))
  out <- pl_named(audit, "out")
  right <- audit$nodes[[out$parents[[2L]]]]
  expect_equal(right$parents, pl_named(audit, "other")$id)
  expect_false(pl_named(audit, "ref")$id %in% right$parents)
})

test_that("looking for registered methods runs nothing and fetches nothing", {
  table <- asNamespace("stats")[[".__S3MethodsTable__."]]
  skip_if(exists("median.difftime", envir = table, inherits = FALSE))
  drop <- function() {
    if (exists("median.difftime", envir = table, inherits = FALSE)) {
      rm(list = "median.difftime", envir = table)
    }
  }
  on.exit(drop(), add = TRUE)
  checked <- c("d <- data.frame(x = c(1, NA, 3))", "out <- dplyr::filter(d, x > 1)")

  # A method R has not fetched yet stays unfetched, and code waiting in such
  # a binding is not run to find out whose it is.
  env <- pl_counted(c(
    "delayedAssign('median.difftime', { n <- n + 1L; function(x, ...) 5 },",
    "              assign.env = asNamespace('stats')[['.__S3MethodsTable__.']])",
    checked
  ))
  expect_equal(env$n, 0L)
  expect_true(rlang::env_binding_are_lazy(table, "median.difftime"))
  expect_equal(pl_named(env$audit, "out")$diag$na_unchecked, "a method defined in the script")
  drop()

  # Registered by the name of a function of the script: R keeps that as a
  # promise too.
  env <- pl_counted(c(
    "middle <- function(x, ...) { n <<- n + 1L; stats::median(unclass(x), na.rm = TRUE) }",
    "registerS3method('median', 'difftime', 'middle')",
    "d <- data.frame(gap = as.difftime(c(1, 5, NA, 9), units = 'days'))",
    "out <- dplyr::filter(d, as.numeric(gap) > median(gap))"
  ))
  expect_equal(env$n, 1L)
  expect_equal(pl_named(env$audit, "out")$diag$na_unchecked, "a method defined in the script")
  drop()

  # Without any of that, the check is made, and what it left unfetched in
  # the tables is still unfetched.
  waiting <- function() {
    sum(vapply(loadedNamespaces(), function(pkg) {
      tbl <- asNamespace(pkg)[[".__S3MethodsTable__."]]
      if (is.environment(tbl)) sum(rlang::env_binding_are_lazy(tbl)) else 0L
    }, numeric(1L)))
  }
  before <- waiting()
  audit <- pl_run(checked)
  expect_equal(pl_named(audit, "out")$diag$na_dropped, 1L)
  expect_equal(waiting(), before)
  expect_length(audit$notes, 0L)
})

test_that("the first filter of a fresh session is checked like any other", {
  skip_on_cran()
  if (!is.null(asNamespace("tidyaudit")$.__DEVTOOLS__)) skip_if_not_installed("pkgload")
  fresh <- pl_rscript(c(
    "tidyaudit::audit_on(open = FALSE, quiet = TRUE)",
    "d <- data.frame(x = c(1, NA, 3))",
    "k <- dplyr::filter(d, x > 1)",
    "a <- tidyaudit::audit_off()",
    "step <- Filter(function(n) identical(n$op, 'filter'), a$nodes)[[1L]]",
    "cat('lost to NA:', step$diag$na_dropped, '\\n')",
    "cat('notes:', length(a$notes), '\\n')"
  ))
  expect_equal(fresh$status, 0L)
  expect_true(any(grepl("lost to NA: 1", fresh$output, fixed = TRUE)))
  expect_true(any(grepl("notes: 0", fresh$output, fixed = TRUE)))
})

test_that("reading a file again evaluates nothing it was given", {
  dir <- pl_dir()
  on.exit({
    unlink(dir, recursive = TRUE)
    options(pl.probe = NULL)
  }, add = TRUE)
  two <- file.path(dir, "two.txt")
  csv <- file.path(dir, "two.csv")
  writeLines(c("1 2", "3 4"), two)
  writeLines(c("a,b", "1,2"), csv)
  options(pl.probe = NULL)
  lines <- c(
    # A call held as data: read.table() takes its two parts for two names.
    "cn <- quote(options(pl.probe = 1))",
    sprintf("d <- read.table('%s', col.names = cn)", two),
    sprintf("e <- read.csv('%s', col.names = cn)", csv),
    "seen <- getOption('pl.probe')"
  )
  plain <- pl_counted(lines, audited = FALSE)
  expect_null(getOption("pl.probe"))
  env <- pl_counted(lines)
  expect_null(getOption("pl.probe"))
  expect_null(env$seen)
  expect_identical(names(env$d), names(plain$d))
  expect_identical(names(env$e), names(plain$e))
  expect_length(env$audit$notes, 0L)
})

test_that("a file is read again only as far as it was read the first time", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  csv <- file.path(dir, "codes.csv")
  writeLines(c("zip,v", "11111,1", "00123,2", "04567,3"), csv)
  audit <- pl_run(c(
    sprintf("f <- '%s'", csv),
    "one <- read.csv(f, nrows = 1)",
    "tab <- read.table(f, header = TRUE, sep = ',', nrows = 1)",
    "all <- read.csv(f)"
  ))
  lost <- function(name) length(pl_named(audit, name)$diag$lost_zeros)
  # The rows with leading zeros were never read into these tables.
  expect_equal(lost("one"), 0L)
  expect_equal(lost("tab"), 0L)
  expect_equal(lost("all"), 1L)
  shown <- Filter(function(f) !identical(f$table, "all"), audit$flags)
  expect_false(any(grepl("00123", unlist(shown), fixed = TRUE)))

  # readr keeps leading zeros as text; what it loses is digits.
  skip_if_not_installed("readr")
  ids <- file.path(dir, "ids.csv")
  writeLines(c("id,v", "1,1", "12345678901234567890,2", "98765432109876543210,3"), ids)
  audit <- pl_run(c(
    sprintf("f <- '%s'", ids),
    "first <- readr::read_csv(f, n_max = 1, show_col_types = FALSE)",
    "whole <- readr::read_csv(f, show_col_types = FALSE)"
  ))
  long <- function(name) length(pl_named(audit, name)$diag$big_ints)
  expect_equal(long("first"), 0L)
  expect_equal(long("whole"), 1L)
  shown <- Filter(function(f) !identical(f$table, "whole"), audit$flags)
  expect_false(any(grepl("1234567890", unlist(shown), fixed = TRUE)))
})

test_that("column types given to read.csv() are types that were declared", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  csv <- file.path(dir, "codes.csv")
  writeLines(c("zip,v", "00123,1"), csv)
  audit <- pl_run(c(
    sprintf("f <- '%s'", csv),
    "guessed <- read.csv(f)",
    # read.csv() hands `colClasses` on to read.table() in `...`.
    "named <- read.csv(f, colClasses = c(zip = 'character'))",
    "text <- read.delim(f, sep = ',', colClasses = 'character')",
    "pick <- function() 'character'",
    "called <- read.csv(f, colClasses = pick())",
    "direct <- read.table(f, header = TRUE, sep = ',', colClasses = 'character')"
  ))
  guessed <- vapply(Filter(function(f) identical(f$code, "types_guessed"), audit$flags),
                    `[[`, character(1L), "table")
  expect_identical(guessed, "guessed")
  expect_true(pl_named(audit, "named")$diag$types_declared)
  expect_true(pl_named(audit, "called")$diag$types_declared)
  expect_identical(pl_named(audit, "named")$nrow, 1L)
})

test_that("only a file that stays where it is counts as one to read again", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  regular <- tidyaudit:::.pl_regular_file
  full <- file.path(dir, "full.csv")
  empty <- file.path(dir, "empty.csv")
  writeLines("a,b", full)
  file.create(empty)
  expect_true(regular(full))
  expect_false(regular(empty))
  expect_false(regular(dir))
  expect_false(regular(file.path(dir, "not-there.csv")))
  expect_false(regular(NA_character_))

  skip_on_os("windows")
  pipe <- file.path(dir, "pipe.csv")
  skip_if_not(identical(suppressWarnings(system2("mkfifo", shQuote(pipe))), 0L),
              "named pipes cannot be made here")
  expect_false(regular(pipe))
  # Nor is one opened to compare it with another file: that would wait for
  # somebody to write to it.
  expect_false(tidyaudit:::.pl_same_file(pipe, empty))
})

test_that("a pipe is read once: as a table, and as a script", {
  skip_on_cran()
  skip_on_os("windows")
  if (!is.null(asNamespace("tidyaudit")$.__DEVTOOLS__)) skip_if_not_installed("pkgload")
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  data <- file.path(dir, "data.csv")
  code <- file.path(dir, "code.R")
  skip_if_not(identical(suppressWarnings(system2("mkfifo", shQuote(data))), 0L),
              "named pipes cannot be made here")
  system2("mkfifo", shQuote(code))
  feed <- function(text, into) {
    sprintf("system(\"printf '%s' > '%s' &\")", text, into)
  }
  # Whoever wrote to the pipe has gone by the time the table is back, so
  # reading it a second time would wait for ever.
  table <- pl_rscript(c(
    "tidyaudit::audit_on(open = FALSE, quiet = TRUE)",
    feed("zip,v\\\\n00123,1\\\\n04567,2\\\\n", data),
    sprintf("d <- suppressWarnings(read.csv('%s'))", data),
    "a <- tidyaudit::audit_off()",
    "cat('rows:', nrow(d), 'steps:', length(a$nodes), '\\n')"
  ), timeout = 60)
  expect_equal(table$status, 0L)
  expect_true(any(grepl("rows: 2 steps: 1", table$output, fixed = TRUE)))

  script <- pl_rscript(c(
    feed("x <- dplyr::filter(data.frame(a = 1:3), a > 1)\\\\n", code),
    sprintf("a <- suppressWarnings(tidyaudit::audit_pipeline('%s', open = FALSE, quiet = TRUE))", code),
    "cat('statements:', length(a$statements), 'failed:', a$failed, '\\n')"
  ), timeout = 60)
  expect_equal(script$status, 0L)
  expect_true(any(grepl("statements: 1 failed: FALSE", script$output, fixed = TRUE)))
})

test_that("a page is not a report for having a part of the same name", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  at <- function(...) file.path(dir, ...)
  writeLines("x <- dplyr::filter(data.frame(a = 1:3), a > 1)", at("job.R"))
  run <- function(report) {
    suppressMessages(audit_pipeline(at("job.R"), report = at(report), open = FALSE,
                                    quiet = TRUE, env = pl_env()))
  }
  may <- tidyaudit:::.pl_replaceable
  pages <- list(
    # What pandoc makes of a heading that reads "Pipeline data".
    c("<html><body>", "<h2 id=\"pipeline-data\">Pipeline data</h2>", "<p>notes</p>",
      "</body></html>"),
    # A page that keeps data of its own under that name.
    c("<html><body>",
      "<script type=\"application/json\" id=\"pipeline-data\">{\"rows\":3}</script>",
      "</body></html>"),
    # A page about tidyaudit.
    c("<html><head><meta name=\"generator\" content=\"pandoc\"></head><body>",
      "<h2 id=\"pipeline-data\">tidyaudit pipeline audit</h2>", "</body></html>")
  )
  for (page in pages) {
    writeLines(page, at("page.html"))
    expect_false(may(at("page.html")))
    expect_warning(audit <- run("page.html"), "is not an audit report")
    expect_null(audit$report)
    expect_error(audit_export(audit, at("page.html")), "would replace it")
    expect_equal(readLines(at("page.html")), page)
  }
  # A report says what wrote it, and is replaced by the next one.
  expect_true(may(run("report.html")$report))
  expect_match(readLines(run("report.html")$report, n = 1L), "DOCTYPE", fixed = TRUE)
  expect_true(may(audit_export(audit, at("again.html"))))
})

test_that("source() works out where a script is to run only once", {
  dir <- pl_dir()
  on.exit({
    pl_end()
    unlink(dir, recursive = TRUE)
    suppressWarnings(rm(list = "pl_probe_y", envir = globalenv()))
  }, add = TRUE)
  child <- file.path(dir, "child.R")
  writeLines("pl_probe_y <- 5", child)
  # FALSE the first time it is asked, TRUE ever after.
  lines <- function(call) c(
    "n <- 0L",
    "dest <- function() { n <<- n + 1L; n > 1L }",
    "tidyaudit::audit_on(open = FALSE, quiet = TRUE)",
    sprintf(call, child),
    "tidyaudit::audit_off()"
  )
  for (call in c("source('%s', local = dest(), encoding = 'UTF-8')",
                 "source('%s', dest(), print.eval = FALSE)",
                 "base::source('%s', local = dest())")) {
    suppressWarnings(rm(list = "pl_probe_y", envir = globalenv()))
    env <- pl_env()
    path <- pl_script(lines(call))
    suppressMessages(source(path, local = env))
    unlink(path)
    expect_equal(env$n, 1L)
    # `local = FALSE` is the global environment.
    expect_equal(get0("pl_probe_y", envir = globalenv(), inherits = FALSE), 5)
    expect_false(exists("pl_probe_y", envir = env, inherits = FALSE))
  }
})

test_that("an argument with a class of its own is asked nothing", {
  dir <- pl_dir()
  methods <- c("is.na.schema", "is.na.place", "length.place")
  on.exit({
    unlink(dir, recursive = TRUE)
    suppressWarnings(rm(list = methods, envir = globalenv()))
  }, add = TRUE)
  csv <- file.path(dir, "codes.csv")
  writeLines(c("zip,v", "00123,1"), csv)
  writeLines("sourced <- TRUE", file.path(dir, "child.R"))
  lines <- c(
    # Methods anybody can reach, as the ones typed at the console are.
    "method <- function(name, value) assign(name, function(x) { n <<- n + 1L; value }, envir = globalenv())",
    "method('is.na.schema', c(FALSE, FALSE))",
    "method('is.na.place', FALSE)",
    "method('length.place', 1L)",
    "types <- structure(c('character', 'numeric'), class = 'schema')",
    sprintf("f <- structure('%s', class = 'place')", csv),
    "d <- read.csv(unclass(f), colClasses = types)",
    "e <- read.table(unclass(f), header = TRUE, sep = ',', colClasses = types)",
    "g <- read.csv(f)",
    sprintf("write.csv(g, structure('%s', class = 'place'), row.names = FALSE)",
            file.path(dir, "copy.csv"))
  )
  plain <- pl_counted(lines, audited = FALSE)
  env <- pl_counted(lines)
  expect_false(env$audit$failed)
  expect_equal(env$n, plain$n)
  expect_identical(env$d, plain$d)
  expect_identical(env$d$zip, "00123")
  expect_true(pl_named(env$audit, "d")$diag$types_declared)
  expect_true(pl_named(env$audit, "e")$diag$types_declared)

  # source() asks the length of what it is given. The audit runs the script
  # itself, and asks nothing.
  lines <- c(lines[1:4],
             sprintf("source(structure('%s', class = 'place'))", file.path(dir, "child.R")))
  plain <- pl_counted(lines, audited = FALSE)
  env <- pl_counted(lines)
  expect_lte(env$n, plain$n)
  expect_true(env$sourced)
  expect_identical(unname(env$audit$scripts)[[2L]]$name, "child.R")
})

test_that("a method that is not plainly a package's is not run a second time", {
  table <- asNamespace("stats")[[".__S3MethodsTable__."]]
  skip_if(exists("median.difftime", envir = table, inherits = FALSE))
  dir <- pl_dir()
  forget <- function() {
    if (exists("median.difftime", envir = table, inherits = FALSE)) {
      rm(list = "median.difftime", envir = table)
    }
  }
  on.exit({
    forget()
    unlink(dir, recursive = TRUE)
  }, add = TRUE)
  code <- file.path(dir, "methods.R")
  writeLines(c(
    "calls <- 0L",
    "median.difftime <- function(x, na.rm = FALSE, ...) {",
    "  calls <<- calls + 1L",
    "  stats::median(unclass(x), na.rm = TRUE)",
    "}"
  ), code)
  runs <- list(
    # An environment that leads to no script and to no package.
    c("iso <- new.env(parent = baseenv())",
      "registerS3method('median', 'difftime', iso$median.difftime)"),
    # One that leads to a package, and is not the package.
    c("iso <- new.env(parent = asNamespace('stats'))",
      "registerS3method('median', 'difftime', iso$median.difftime)"),
    # Registered by name: fetched from `iso` the first time it is called.
    c("iso <- new.env(parent = asNamespace('stats'))",
      "registerS3method('median', 'difftime', 'median.difftime', envir = iso)")
  )
  filtered <- c(
    "d <- data.frame(gap = as.difftime(c(1, 5, NA, 9), units = 'days'))",
    "out <- dplyr::filter(d, as.numeric(gap) > median(gap))"
  )
  for (run in runs) {
    env <- pl_counted(c(run[[1L]], sprintf("sys.source('%s', envir = iso)", code),
                        run[[2L]], filtered))
    forget()
    expect_equal(nrow(env$out), 1L)
    expect_equal(env$iso$calls, 1L)
    expect_equal(pl_named(env$audit, "out")$diag$na_unchecked,
                 "a method defined in the script")
  }
})

# The profile of one column, with the audit's usual settings unless told otherwise.
pl_profile_of <- function(x, ...) {
  opts <- utils::modifyList(tidyaudit:::.pl_default_opts(), list(...))
  tidyaudit:::.pl_profile_column(x, opts)
}

test_that("the counts of a numeric column are what counting gives", {
  cases <- list(
    prices = c(1.5, 2, 10), zero = c(0, 1, 2), below = c(-3, -1), around = c(-1, 0, 1),
    minus_zero = c(-0, 2), endless = c(1, Inf), bottomless = c(-Inf, 5), both = c(-Inf, 0, Inf),
    undefined = c(1, NaN, 3), absent = c(1, NA, 3), neither = c(NaN, NA, -2, 0),
    whole = c(1, 2, 3), ints = c(1L, NA, 3L), int_zero = c(0L, 5L), int_below = c(-2L, -1L),
    huge = c(2^60, 1), named = c(a = 0.5, b = 2), one = 7
  )
  # A class changes nothing of what is counted.
  cases$classed <- structure(c(0, -1, NA, 2.5), class = "pl_probe_number")
  for (name in names(cases)) {
    x <- cases[[name]]
    v <- as.numeric(unclass(x)[!is.na(unclass(x))])
    for (sampled in c(FALSE, TRUE)) {
      p <- if (sampled) pl_profile_of(x, sample_above = 1L, sample_size = 2L) else pl_profile_of(x)
      expect_identical(p$n_na, sum(is.na(unclass(x))), label = paste(name, "n_na"))
      expect_identical(p$n_zero, sum(v == 0), label = paste(name, "n_zero"))
      expect_identical(p$n_neg, sum(v < 0), label = paste(name, "n_neg"))
      expect_identical(p$n_inf, sum(is.infinite(v)), label = paste(name, "n_inf"))
      expect_identical(p$n_nan, sum(is.nan(unclass(x))), label = paste(name, "n_nan"))
      expect_identical(p$min, min(v), label = paste(name, "min"))
      expect_identical(p$max, max(v), label = paste(name, "max"))
      if (!sampled && any(is.finite(v))) {
        fin <- v[is.finite(v)]
        expect_identical(p$whole, all(fin == floor(fin)), label = paste(name, "whole"))
        expect_identical(p$median, stats::median(fin), label = paste(name, "median"))
      }
    }
  }
  expect_true(pl_profile_of(c(2^60, 1))$inexact)
  expect_false(pl_profile_of(c(7L, 9L))$inexact)

  # A column with a class is asked what it was always asked and nothing more:
  # its answers are methods, and a script can write those. This class keeps
  # itself through everything, down to the range of its values.
  calls <- character()
  note <- function(what) calls <<- c(calls, what)
  methods <- list(
    as.double.pl_kept = function(x, ...) {
      note("as.double")
      x
    },
    `[[.pl_kept` = function(x, i) {
      note("[[")
      unclass(x)[[i]]
    },
    `[.pl_kept` = function(x, i) {
      note("[")
      structure(unclass(x)[i], class = "pl_kept")
    },
    Summary.pl_kept = function(..., na.rm = FALSE) {
      note(.Generic)
      out <- do.call(.Generic, c(lapply(list(...), unclass), na.rm = na.rm))
      structure(out, class = "pl_kept")
    },
    Ops.pl_kept = function(e1, e2) {
      note(.Generic)
      do.call(.Generic, list(unclass(e1), unclass(e2)))
    }
  )
  for (name in names(methods)) assign(name, methods[[name]], envir = globalenv())
  on.exit(rm(list = names(methods), envir = globalenv()), add = TRUE)
  kept <- structure(c(3, 0, -1, NA, 2.5), class = "pl_kept")
  p <- pl_profile_of(kept)
  expect_identical(c(p$n_zero, p$n_neg, p$n_inf), c(1L, 1L, 0L))
  expect_identical(as.vector(table(calls)[c("[", "[[", "as.double", "range")]), c(8L, 8L, 2L, 1L))
  calls <- character()
  pl_profile_of(kept, values = FALSE)
  expect_identical(as.vector(table(calls)[c("[", "[[", "as.double", "range")]), c(8L, 3L, 2L, 1L))
})

test_that("the counts of a text column are what counting gives", {
  text <- c("", " ", "\t", " \n", "\r\n", "\f", "a", " a ", "b\t", "NA", "n/a ", " N/A", "NA\n",
            "null", "Unknown", "undefinedx", "na na", "caf\u00e9", "12", " 7", "2024-01-05")
  # Twice each, and one of them three times, so that counts are not all one.
  x <- c(text, text, "NA", NA)
  for (p in list(pl_profile_of(x), pl_profile_of(factor(x)))) {
    expect_identical(p$n_na, 1L)
    expect_equal(p$n_distinct, length(text))
    expect_equal(p$n_empty, 2)
    # Nothing but what trimws() takes off: a form feed is not that.
    expect_equal(p$n_blank, 8)
    expect_equal(p$n_padded, 2 * sum(grepl("^[[:space:]]|[[:space:]]$", text, perl = TRUE)))
    # "NA", "n/a ", " N/A", "NA\n", "null" and "Unknown".
    expect_equal(p$n_na_like, 13)
    expect_identical(p$na_like$values[[1L]], "NA")
    expect_equal(p$na_like$counts[[1L]], 3)
  }
  # The same answers by the route taken when there are too many values to
  # look for variants among them.
  for (variants in c(0L, 5L)) {
    q <- pl_profile_of(x, max_variants = variants)
    p <- pl_profile_of(x)
    expect_identical(q[c("n_blank", "n_na_like", "na_like", "n_padded", "n_empty")],
                     p[c("n_blank", "n_na_like", "na_like", "n_padded", "n_empty")])
    expect_null(q$n_variant_groups)
  }
  # And by the route for text R does not read without complaint.
  latin <- "caf\xe9"
  Encoding(latin) <- "latin1"
  expect_equal(pl_profile_of(c(x, latin, " ", "N/A"), max_variants = 0L)$n_na_like, 14)

  # A missing value among the levels of a factor is a value like the others,
  # and has no length to speak of.
  with_na <- pl_profile_of(addNA(factor(c("a", NA, "b ", "a"))), max_variants = 0L, values = FALSE)
  expect_identical(with_na[c("kind", "n_na", "n_distinct")], list(kind = "chr", n_na = 0L, n_distinct = 3L))

  # Text of great length is read the long way, with whatever shares its
  # column: a pattern can give up on it, and R says so with a warning.
  asked <- 0L
  word <- tidyaudit:::.pl_na_word
  testthat::local_mocked_bindings(
    .pl_long_text = 40,
    .pl_na_word = function(x) {
      asked <<- asked + 1L
      word(x)
    },
    .package = "tidyaudit"
  )
  short <- pl_profile_of(c("a", "N/A", " ", strrep("x", 39)), max_variants = 0L)
  expect_identical(asked, 1L)
  long <- pl_profile_of(c("a", "N/A", " ", strrep("x", 40)), max_variants = 0L)
  expect_identical(asked, 1L)
  expect_identical(long[c("n_blank", "n_na_like", "n_padded")], short[c("n_blank", "n_na_like", "n_padded")])
})

test_that("a word for a missing value is told from its lower case alone only when that is safe", {
  word <- tidyaudit:::.pl_na_word
  by_definition <- function(x) tidyaudit:::.pl_normalize(x) %in% tidyaudit:::.pl_na_words
  words <- tidyaudit:::.pl_na_words
  latin <- c("\xa0", "\xe9")
  Encoding(latin) <- "latin1"
  # Every ASCII character and some white space from beyond it, at either end
  # of each word and inside it. What counts as white space is the platform's
  # to say, so the two are compared, not written down.
  marks <- c(vapply(1:127, function(i) rawToChar(as.raw(i)), ""), "\u00a0", "\u0085", "\u2003",
             "\u3000", "\u00e9", "\u212a", latin)
  stems <- c(words, toupper(words), "x", "", "undefinedx", "nil nil")
  values <- unique(c(
    stems, outer(marks, stems, paste0), outer(stems, marks, paste0),
    paste0("un", marks, "known"), paste0(" ", stems, " "), strrep("a", 1:12), NA
  ))
  expect_identical(word(values), by_definition(values))
  expect_true(all(word(c("NA", "n/a", "#N/A", "Undefined", "--", "?"))))
  expect_false(any(word(c("NA NA", "nax", "undefined!", "", "a", NA))))
  # One at a time and in other company: what R does with a string can depend
  # on the strings next to it.
  expect_identical(vapply(values[1:400], word, logical(1L), USE.NAMES = FALSE),
                   by_definition(values)[1:400])
  expect_identical(word(rev(values)), rev(by_definition(values)))
  expect_identical(word(character()), logical())
})

test_that("a column carried over from an input keeps the input's profile", {
  audit <- pl_run(c(
    "a <- data.frame(id = 1:4, x = c(1, NA, 3, 4), s = c('p', 'q', 'r', 's'))",
    "b <- dplyr::mutate(a, y = x * 2)",
    "renamed <- dplyr::rename(b, z = s)",
    "side <- dplyr::bind_cols(a, data.frame(w = 4:1))",
    "fewer <- dplyr::filter(a, id > 1)",
    "twice <- dplyr::bind_cols(a, dplyr::select(a, again = x))"
  ))
  ids <- function(name) {
    node <- pl_named(audit, name)
    stats::setNames(node$cols, node$col_names)
  }
  expect_identical(ids("b")[c("id", "x", "s")], ids("a"))
  expect_identical(ids("renamed")[["z"]], ids("a")[["s"]])
  expect_identical(ids("side")[c("id", "x", "s")], ids("a"))
  # One vector under two names is one profile.
  expect_identical(ids("twice")[["again"]], ids("a")[["x"]])
  # With other rows every vector is another vector.
  expect_false(any(ids("fewer") %in% ids("a")))
  expect_identical(pl_named(audit, "b")$n_na, 2)
})

# A made-up lineage: tables by name, each with the tables it was made from.
pl_lineage_of <- function(parents, io = list()) {
  nodes <- lapply(names(parents), function(id) list(id = id, parents = parents[[id]]))
  names(nodes) <- names(parents)
  x <- list(nodes = nodes, io = io)
  x$via_file <- tidyaudit:::.pl_via_file(x)
  x
}

test_that("what lies upstream of a table is listed nearest first, each table once", {
  walk <- tidyaudit:::.pl_ancestors
  x <- pl_lineage_of(
    list(a = character(), b = "a", c = "a", d = c("b", "c"), e = "d", f = c("e", "b"),
         lone = character(), back = "f", twice = c("a", "a"), lost = c("gone", "a")),
    io = list(list(type = "write", file = "f1", node = "c"),
              list(type = "read", file = "f1", node = "back"),
              list(type = "write", file = "f1", node = "lone", append = TRUE),
              list(type = "read", file = "f1", node = "e"))
  )
  expect_identical(walk(x, "a"), character())
  expect_identical(walk(x, "d"), c("b", "c", "a"))
  # `e` was read from a file that `c` wrote and `lone` added to.
  expect_identical(walk(x, "e"), c("d", "c", "lone", "b", "a"))
  expect_identical(walk(x, "f"), c("e", "b", "d", "c", "lone", "a"))
  expect_identical(walk(x, "back"), c("f", "c", "e", "b", "a", "d", "lone"))
  expect_identical(walk(x, "twice"), "a")
  # A table the audit no longer has is named and leads nowhere.
  expect_identical(walk(x, "lost"), c("gone", "a"))
  expect_identical(walk(x, "nowhere"), character())

  # The same from a running session, which keeps its tables in an environment.
  live <- x
  live$nodes <- list2env(x$nodes)
  for (id in names(x$nodes)) expect_identical(walk(live, id), walk(x, id))

  # And a lineage that leads back to itself ends.
  loop <- pl_lineage_of(list(p = "r", q = "p", r = "q"))
  expect_identical(walk(loop, "p"), c("r", "q", "p"))
})

test_that("a lineage put together from the inputs' lineages is the lineage that is walked", {
  walk <- tidyaudit:::.pl_ancestors
  above <- tidyaudit:::.pl_upstream
  set.seed(4)
  for (trial in 1:40) {
    ids <- paste0("t", 1:30)
    parents <- lapply(seq_along(ids), function(k) {
      pool <- if (trial %% 4 == 0) ids else ids[seq_len(k - 1L)]
      if (length(pool)) sample(pool, min(length(pool), sample(0:3, 1L))) else character()
    })
    names(parents) <- ids
    x <- pl_lineage_of(parents)
    same <- function(a, b) expect_identical(sort(a), sort(b))
    # Without a record every answer is walked.
    same(above(x, "t30"), walk(x, "t30"))
    # With one, in any order of asking, and whether or not walking is allowed.
    x$lineage <- tidyaudit:::.pl_lineage()
    for (id in sample(ids)) {
      got <- above(x, id, walk = trial %% 2 == 0)
      if (!is.null(got)) same(got, walk(x, id))
    }
    for (id in ids) same(above(x, id), walk(x, id))
  }
  # A record that is full starts again, and the answers stay the same.
  testthat::local_mocked_bindings(.pl_lineage_max = 40, .package = "tidyaudit")
  x <- pl_lineage_of(stats::setNames(c(list(character()), as.list(paste0("s", 1:59))), paste0("s", 1:60)))
  x$lineage <- tidyaudit:::.pl_lineage()
  for (id in names(x$nodes)) expect_setequal(above(x, id), walk(x, id))
  expect_lte(x$lineage$held, 40 + 60)
  expect_lt(length(ls(x$lineage$sets)), 60L)
})

test_that("a problem is reported where it first appears in a lineage, and again in another", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  mid <- file.path(dir, "mid.csv")
  audit <- pl_run(c(
    "raw <- data.frame(id = 1:8, k = rep(c('a', 'b ', 'c', 'N/A'), 2), v = c(1, 2, NA, 4, 5, 6, 7, 8))",
    "step1 <- dplyr::mutate(raw, v = v * 2)",
    "step2 <- dplyr::filter(step1, id > 1)",
    "other <- data.frame(id = 1:4, k = c('x', 'y ', 'z', 'n/a'))",
    "joined <- dplyr::inner_join(step2, other, by = 'id')",
    "both <- dplyr::bind_rows(step2, other)",
    "relabelled <- dplyr::mutate(step2, k = toupper(k))",
    sprintf("write.csv(step2, '%s', row.names = FALSE)", mid),
    sprintf("again <- read.csv('%s')", mid),
    "later <- dplyr::filter(again, id > 2)",
    "twin <- data.frame(k = c(' p', 'q'), k = c('r ', 's'), check.names = FALSE)",
    "bare <- data.frame(a = 1:3, b = c(1, Inf, 2), c = c(NaN, 1, 2))",
    "names(bare) <- NULL",
    "part <- bare[1:2, ]"
  ))
  where <- function(code, column = "k") {
    hits <- Filter(function(f) identical(f$code, code) && column %in% f$columns, audit$flags)
    vapply(hits, `[[`, character(1L), "table")
  }
  # Reported at `raw`, and not at the steps that carry `k` along. Reported
  # again at `other`, which nothing links to `raw`. Not at the table read
  # back from the file `step2` was written to.
  expect_identical(where("padded"), c("raw", "other", "twin", "twin"))
  expect_identical(where("na_words"), c("raw", "other"))
  # Upper case is another column of text, with the same spaces: nothing new.
  expect_false("relabelled" %in% where("padded"))
  # The join has both lineages behind it, and its columns have new names.
  expect_identical(where("padded", "k.x"), "joined")
  expect_identical(where("padded", "k.y"), "joined")
  # Columns without names all answer to the same name, the empty one: the
  # table is checked like any other.
  expect_identical(where("infinite", "b"), "bare")
  expect_identical(where("infinite", ""), "bare (v2)")
  expect_identical(where("nan", ""), "bare (v2)")
  expect_length(audit$notes, 0L)
})

test_that("the lineage of a long pipeline is not walked again for every table", {
  walks <- 0L
  walk <- tidyaudit:::.pl_ancestors
  testthat::local_mocked_bindings(
    .pl_ancestors = function(x, id) {
      walks <<- walks + 1L
      walk(x, id)
    },
    .package = "tidyaudit"
  )
  steps <- 60L
  lines <- c("d <- data.frame(id = 1:8, k = rep(c('a', 'b ', 'c', 'N/A'), 2), v = 1)",
             sprintf("d <- dplyr::mutate(d, v = v + %d)", seq_len(steps)),
             "out <- dplyr::filter(d, id > 2)")
  audit <- pl_run(lines)
  # Every step carries a column whose problems were reported at the start, and
  # has to know that the start is upstream of it.
  expect_identical(sum(pl_codes(audit) == "padded"), 1L)
  expect_gte(length(audit$nodes), steps)
  # One walk for the one table the pipeline ends in, when its outputs are
  # listed; none for the rules.
  expect_lte(walks, 2L)
  # Reporting as the script runs asks statement by statement, and walks once
  # for each.
  walks <- 0L
  said <- pl_said(lines)
  expect_lte(walks, steps + 4L)
  expect_identical(sum(grepl("spells out missing values as text", said, fixed = TRUE)), 1L)
})

test_that("a list is keyed only when an environment finds what the list finds", {
  keyed <- tidyaudit:::.pl_keyed
  plain <- list(c1 = 1, c2 = "two", c10 = NULL)
  expect_true(is.environment(keyed(plain)))
  expect_identical(keyed(plain)[["c2"]], "two")
  expect_null(keyed(plain)[["c3"]])
  expect_null(keyed(plain)[[NA_character_]])
  for (odd in list(list(), list(1, 2), list(a = 1, a = 2), stats::setNames(list(1, 2), c("a", "")),
                   stats::setNames(list(1, 2), c("a", NA)), list(a = 1, `NA` = 2))) {
    expect_identical(keyed(odd), odd)
  }
  env <- new.env()
  expect_identical(keyed(env), env)
})

test_that("rows lost to NA are counted the same whatever the conditions carry along", {
  lines <- c(
    "d <- data.frame(id = 1:12, a = c(1, NA, 3, 4, NA, 6, 7, 8, NA, 10, 11, 12),",
    "                b = c(NA, 1, 1, 0, 0, NA, 1, 1, 1, 0, NA, 1))",
    # A column that carries names hands them on to every condition on it.
    "d$tagged <- stats::setNames(d$a, letters[1:12])",
    "one <- dplyr::filter(d, a > 3)",
    "two <- dplyr::filter(d, a > 3, b == 1)",
    "three <- dplyr::filter(d, a > 3, b == 1, id != 8)",
    "named <- dplyr::filter(d, tagged > 3, b == 1)",
    "mixed <- dplyr::filter(d, tagged > 3, id != 8, b == 1)",
    "whole <- dplyr::filter(d, id > 6)"
  )
  env <- pl_counted(lines)
  d <- env$d
  # By the definition: no condition FALSE, and one of them missing.
  lost <- function(...) {
    m <- cbind(...)
    sum(rowSums(is.na(m)) > 0 & rowSums(!m, na.rm = TRUE) == 0)
  }
  got <- function(name) pl_named(env$audit, name)$diag$na_dropped
  expect_identical(got("one"), lost(d$a > 3))
  expect_identical(got("two"), lost(d$a > 3, d$b == 1))
  expect_identical(got("two"), 4L)
  expect_identical(got("three"), lost(d$a > 3, d$b == 1, d$id != 8))
  expect_identical(got("named"), got("two"))
  expect_identical(got("mixed"), got("three"))
  expect_identical(got("whole"), 0L)
  expect_identical(nrow(env$two), 3L)
  for (name in c("one", "two", "three", "named", "mixed", "whole")) {
    expect_null(pl_named(env$audit, name)$diag$na_unchecked, label = name)
  }
})

test_that("the cells a mutate changed are counted the same for every kind of column", {
  lines <- c(
    "d <- data.frame(id = 1:8)",
    "d$num <- c(1, 2, NA, NA, 5, NaN, 7, 8)",
    "d$chr <- c('a', 'b', NA, NA, 'e', 'f', 'g', 'h')",
    "d$fct <- factor(c('x', 'y', NA, NA, 'x', 'y', 'x', 'y'))",
    "d$day <- as.Date('2024-01-01') + c(0, 1, NA, NA, 4, 5, 6, 7)",
    "d$tag <- stats::setNames(c(1, 2, NA, NA, 5, 6, 7, 8), letters[1:8])",
    "d$int <- c(1L, 2L, NA, NA, 5L, 6L, 7L, 8L)",
    # Rows 1 and 7 change, row 3 is filled in, row 5 goes missing, row 4 stays
    # missing, the others stay as they are.
    "altered <- function(v, other) { v[c(1, 7)] <- other; v[3] <- other[1]; v[5] <- NA; v }",
    "m <- dplyr::mutate(d, num = altered(num, c(10, 70)), chr = altered(chr, c('A', 'G')),",
    "                   fct = altered(fct, factor(c('y', 'y'), levels = c('x', 'y'))),",
    "                   day = altered(day, as.Date(c('2030-01-01', '2030-01-02'))),",
    "                   tag = altered(tag, c(10, 70)), int = altered(int, c(10, 70)))"
  )
  env <- pl_counted(lines)
  changed <- pl_named(env$audit, "m")$diag$modified
  names(changed) <- vapply(changed, `[[`, character(1L), "column")
  for (col in c("num", "chr", "fct", "day", "tag", "int")) {
    a <- env$d[[col]]
    b <- env$m[[col]]
    if (is.factor(a)) {
      a <- as.character(a)
      b <- as.character(b)
    }
    # By the definition: not equal, and not missing on both sides.
    same <- unname(as.vector(a == b))
    by_hand <- sum(!(is.na(a) & is.na(b)) & !(same %in% TRUE))
    expect_identical(changed[[col]]$n_changed, by_hand, label = col)
    expect_identical(changed[[col]]$na_new, 1L, label = col)
    expect_identical(changed[[col]]$na_filled, 1L, label = col)
  }
  # Two changed, one filled in, one lost; NaN is missing on both sides.
  expect_identical(changed$num$n_changed, 4L)
  expect_identical(changed$fct$n_changed, 4L)
})

# ---- Warnings of the audit's own, missing values among levels, tables without column names ----

# What a call warns about, as whoever made the call hears it.
pl_heard <- function(expr) {
  texts <- character()
  withCallingHandlers(expr, warning = function(w) {
    texts <<- c(texts, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  texts
}

test_that("what the audit's own code warns about is not a warning of the script", {
  warned <- function(audit) {
    vapply(unname(audit$statements), function(st) length(st$warnings), integer(1L))
  }
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  child <- file.path(dir, "child.R")
  writeLines("h <- data.frame(z = c('u', 'v'))", child)
  lines <- function(text) c(
    sprintf("d <- data.frame(x = c(%s, 'b', ' c '), y = 1:3)", text),
    "e <- dplyr::filter(d, y < 3)",
    # A handler the script sets up is for what the script's own calls raise.
    "f <- tryCatch(dplyr::filter(d, y < 2), warning = function(w) 'a warning')",
    # A warning of the script's, raised inside a tracked call.
    "g <- transform(d, n = as.numeric(x))",
    sprintf("source('%s')", child)
  )
  run <- function(lines, ...) {
    env <- pl_env()
    path <- pl_script(lines)
    on.exit(unlink(path), add = TRUE)
    said <- cli::cli_fmt(
      raised <- pl_heard(audit <- audit_pipeline(path, env = env, open = FALSE, quiet = TRUE, ...))
    )
    list(audit = audit, raised = raised, said = said, f = env$f)
  }

  # Text that is not valid in its encoding: R warns whoever matches a pattern
  # against it, which the audit does to profile the column and the script
  # never does.
  odd <- lines("'a\\xff'")
  plain <- pl_counted(odd, audited = FALSE)
  got <- run(odd)
  expect_identical(got$raised, "NAs introduced by coercion")
  expect_identical(got$f, plain$f)
  expect_identical(warned(got$audit), c(0L, 0L, 0L, 1L, 0L, 0L))
  expect_equal(sum(pl_codes(got$audit) == "warning"), 1L)
  expect_identical(pl_named(got$audit, "g")$warnings, "NAs introduced by coercion")
  expect_true(pl_clean())

  # The same for anything the audit's own code warns about, wherever it does:
  # while a call is recorded, when a statement is gone over at its end, in a
  # script run from another, in the lines for the console, and when the audit
  # is put together after the last statement.
  profile <- tidyaudit:::.pl_profile_column
  say <- tidyaudit:::.pl_say_filter
  examined <- tidyaudit:::.pl_examined
  testthat::local_mocked_bindings(
    .pl_profile_column = function(x, opts) {
      warning("the audit's own, about ", length(x), " values")
      profile(x, opts)
    },
    .pl_say_filter = function(node) {
      warning("the audit's own, about a line")
      say(node)
    },
    .pl_examined = function(x) {
      warning("the audit's own, about the run")
      examined(x)
    },
    .package = "tidyaudit"
  )
  usual <- lines("'a'")
  plain <- pl_counted(usual, audited = FALSE)
  got <- run(usual, messages = TRUE)
  expect_identical(got$raised, "NAs introduced by coercion")
  expect_identical(got$f, plain$f)
  expect_identical(warned(got$audit), c(0L, 0L, 0L, 1L, 0L, 0L))
  expect_identical(unname(got$audit$statements)[[4L]]$n_warnings, 1L)
  expect_equal(sum(pl_codes(got$audit) == "warning"), 1L)
  expect_identical(pl_named(got$audit, "g")$warnings, "NAs introduced by coercion")
  # Every step is recorded all the same, and every line is said.
  expect_equal(pl_named(got$audit, "e")$diag$n_out, 2L)
  expect_equal(pl_named(got$audit, "h")$nrow, 2L)
  expect_equal(sum(grepl("filter: dropped", got$said, fixed = TRUE)), 2L)

  # It is kept as a note of the audit's, each different one once.
  notes <- got$audit$notes
  expect_true(any(grepl("the audit's own, about 3 values", notes, fixed = TRUE)))
  expect_true(any(grepl("the audit's own, about 2 values", notes, fixed = TRUE)))
  expect_true(any(grepl("the audit's own, about a line", notes, fixed = TRUE)))
  expect_true(any(grepl("the audit's own, about the run", notes, fixed = TRUE)))
  expect_gt(length(got$audit$examined), 0L)
  expect_identical(anyDuplicated(notes), 0L)
  expect_false(any(grepl("could not|failed", notes)))
  expect_true("internal" %in% vapply(got$audit$coverage, `[[`, character(1L), "kind"))
  # Without values the note says where, and not what: a warning can quote data.
  bare <- run(usual, values = FALSE)
  expect_identical(bare$raised, "NAs introduced by coercion")
  expect_gt(length(bare$audit$notes), 0L)
  expect_false(any(grepl("the audit's own", bare$audit$notes, fixed = TRUE)))

  # A session that turns warnings into errors stops for the script's warnings
  # and for no other.
  path <- pl_script(usual[1:3])
  on.exit(unlink(path), add = TRUE)
  env <- pl_env()
  old <- options(warn = 2)
  on.exit(options(old), add = TRUE)
  strict <- audit_pipeline(path, env = env, open = FALSE, quiet = TRUE)
  options(old)
  expect_false(strict$failed)
  expect_identical(env$f, plain$f)
  expect_equal(pl_named(strict, "e")$diag$n_out, 2L)
  expect_false(any(grepl("could not|failed", strict$notes)))
  expect_true(pl_clean())
})

test_that("a factor with NA among its levels is a text column like any other", {
  f <- addNA(factor(c("a", NA, "b ", "a", NA, "", "12", "N/A", "12")))
  counts <- c("n_na", "n_distinct", "n_empty", "n_padded", "n_blank", "num_share", "n_na_like",
              "date_share", "n_variant_groups")
  for (values in c(TRUE, FALSE)) {
    for (variants in c(5000L, 0L)) {
      p <- pl_profile_of(f, values = values, max_variants = variants)
      label <- sprintf("values = %s, max_variants = %d", values, variants)
      expect_identical(p$kind, "chr", label = label)
      expect_false(anyNA(unlist(p[counts])), label = label)
      # The missing level is a value, counted among the values. It is not an
      # empty string, nor padded, nor a word that stands for a missing value.
      expect_identical(p$n_na, 0L, label = label)
      expect_equal(p$n_distinct, 6, label = label)
      expect_equal(p$n_empty, 1, label = label)
      expect_equal(p$n_padded, 1, label = label)
      expect_equal(p$n_blank, 0, label = label)
      expect_equal(p$n_na_like, 1, label = label)
      expect_equal(p$date_share, 0, label = label)
      # And no more in the way of a number than the empty string is: "",
      # "12" twice and the two rows of the missing level, of nine.
      expect_equal(p$num_share, 5 / 9, label = label)
    }
  }
  # With values it is among the levels and the most frequent values.
  p <- pl_profile_of(f)
  expect_true(anyNA(p$levels))
  expect_setequal(p$top$values[1:3], c("a", "12", NA))
  expect_equal(p$top$counts[1:3], c(2, 2, 2))
  # Numbers but for one value: the missing level is not that value.
  nearly <- pl_profile_of(addNA(factor(c(1:19, "x", NA)[c(1:20, 1:20, 21)])))
  expect_equal(nearly$num_share, 39 / 41)
  expect_identical(nearly$not_numeric, "x")
  whole <- pl_profile_of(addNA(factor(c(1:19, NA))))
  expect_equal(whole$num_share, 1)
  expect_null(whole$not_numeric)

  # A column too long to read in full, with nothing but missing values among
  # the rows that are read, has no value to take a share of.
  sparse <- c(NA, "a", rep(NA, 7))
  for (values in c(TRUE, FALSE)) {
    p <- pl_profile_of(sparse, values = values, sample_above = 5L, sample_size = 2L)
    expect_identical(p[c("kind", "n_na", "n_distinct")], list(kind = "chr", n_na = 8L, n_distinct = 0L))
  }

  # In an audit the column costs nothing its neighbours have to say, with
  # values and without.
  lines <- c(
    "d <- data.frame(row = 1:6, f = addNA(factor(c('a', NA, 'b', 'a', NA, 'b'))),",
    "                k = c('p', 'q ', 'r', 'N/A', 's', 't'))",
    "e <- dplyr::filter(d, row > 2)"
  )
  with <- pl_run(lines)
  without <- pl_run(lines, values = FALSE)
  about <- function(audit) {
    vapply(audit$flags, function(f) paste(f$code, f$table, f$columns), character(1L))
  }
  expect_setequal(about(with), c("na_words d k", "padded d k"))
  expect_identical(about(without), about(with))
  for (audit in list(with, without)) {
    expect_length(audit$notes, 0L)
    node <- pl_named(audit, "d")
    p <- audit$columns[[node$cols[[match("f", node$col_names)]]]]
    expect_identical(p[c("type", "kind", "n_na")], list(type = "factor", kind = "chr", n_na = 0L))
  }
  expect_match(pl_flag(with, "na_words")$title, "\"N/A\" (1)", fixed = TRUE)
  expect_identical(pl_flag(without, "na_words")$title,
                   "`k` spells out missing values as text in 1 row")
})

test_that("no rule depends on a count being there", {
  audit <- pl_run(c(
    "raw <- data.frame(order_id = c(1:21, 21), ref_key = c(sprintf('k%02d', 1:21), 'k21'),",
    "                  note = c('ok', 'OK ', '', ' ', 'N/A', 'null', rep('fine', 16)),",
    "                  qty = c(as.character(1:20), '21 ', 'many'),",
    "                  day = c(rep('2024-01-05', 21), '2024-02-28'),",
    "                  pay = c(-99, seq(10, 200, by = 10), 9999), debt = c(-5, 1:21),",
    "                  ratio = c(1, Inf, NaN, 4:22), big = c(2^60, 2^61, 3:22), same = 1, gone = NA,",
    "                  seen = as.Date('2024-01-01') + c(-90000, 90000, 1:20))",
    "kept <- dplyr::filter(raw, pay > 100)",
    "by_note <- dplyr::count(raw, note)",
    "fewer <- dplyr::distinct(raw, ref_key, .keep_all = TRUE)"
  ))
  expect_length(audit$notes, 0L)
  found <- pl_codes(audit)
  # Each of these is raised from a count in the profile of a column.
  counted <- c("near_unique", "category_variants", "split_groups", "padded", "na_words",
               "empty_strings", "text_number", "text_date", "sentinel", "negatives", "infinite",
               "nan", "constant", "all_missing", "future_date", "ancient_date")
  expect_true(all(counted %in% found))

  # The rules read a finished audit, so they can be run again on one whose
  # profiles lack a count: each count in turn, in every column that has it,
  # and then all of them at once.
  rules <- function(audit) {
    tryCatch(pl_codes(list(flags = tidyaudit:::.pl_flags(audit))), error = function(e) NULL)
  }
  expect_identical(rules(audit), found)
  fields <- unique(unlist(lapply(audit$columns, function(p) {
    names(p)[vapply(p, function(v) is.numeric(v) && length(v) == 1L, logical(1L))]
  })))
  expect_true(all(c("n_na", "n_distinct", "n_empty", "n_blank", "n_padded", "n_na_like", "num_share",
                    "date_share", "n_variant_groups", "n_neg", "n_zero", "n_inf", "n_nan",
                    "n_future", "n_ancient", "min", "max") %in% fields))
  without <- function(lacking) {
    out <- audit
    out$columns <- lapply(audit$columns, function(p) {
      for (field in intersect(lacking, names(p))) p[[field]] <- p[[field]][NA]
      p
    })
    out
  }
  for (field in fields) {
    codes <- rules(without(field))
    expect_false(is.null(codes), label = paste("the rules failing without", field))
    # A count that is not known raises nothing, and costs no finding that is
    # raised from something else.
    expect_true(all(setdiff(found, codes) %in% counted), label = paste("what is found without", field))
  }
  codes <- rules(without(fields))
  expect_false(is.null(codes))
  expect_true(all(c("filter_most", "distinct_arbitrary", "inexact_number") %in% codes))
})

test_that("a table without column names is spoken of like any other", {
  lines <- function(rename) c(
    "bare <- data.frame(a = 1:6, b = c(1, Inf, 2, NaN, 5, 6))",
    rename,
    "part <- bare[1:4, ]"
  )
  about <- function(audit) {
    vapply(audit$flags, function(f) {
      paste(c(f$code, f$table, f$title, f$columns), collapse = " | ")
    }, character(1L))
  }
  # What is said, without the place in the script it is said of.
  spoken <- function(said) sub("^(.) .*\\.R:[0-9]+ +", "\\1 ", said)

  said <- pl_said(lines("names(bare) <- NULL"))
  audit <- audit_last()
  expect_length(audit$notes, 0L)
  expect_null(pl_named(audit, "part")$col_names)
  expect_identical(pl_codes(audit), c("infinite", "nan", "infinite", "nan"))
  expect_true(all(vapply(audit$flags, function(f) length(f$title) == 1L && !is.na(f$title),
                         logical(1L))))
  # A line for each finding of each statement: about the table as it was
  # made, and again once its columns can no longer be told by name from the
  # ones before. Nothing new is found in the rows taken from it.
  expect_length(said, 4L)
  expect_identical(spoken(said)[1:2],
                   c("! bare: `b` has 1 infinite value", "! bare: `b` has 1 NaN value"))
  expect_true(all(startsWith(spoken(said), "! bare: ")))
  expect_equal(sum(grepl("has 1 infinite value", said, fixed = TRUE)), 2L)
  expect_equal(sum(grepl("has 1 NaN value", said, fixed = TRUE)), 2L)
  expect_equal(sum(grepl("\\.R:2 ", said)), 2L)

  # A column without a name is spoken of as one whose name is empty.
  empty <- pl_said(lines("names(bare) <- c('', '')"))
  expect_identical(spoken(said), spoken(empty))
  expect_identical(about(audit), about(audit_last()))
  expect_length(audit_last()$notes, 0L)

  # One column and no name, in a table that comes into the pipeline that way.
  said <- pl_said("lone <- stats::setNames(data.frame(v = c(1, Inf, 3)), NULL)")
  audit <- audit_last()
  expect_length(audit$notes, 0L)
  # It is also said to have a column without a name, which is not said aloud.
  expect_identical(pl_codes(audit), c("infinite", "unnamed_columns"))
  expect_identical(pl_flag(audit, "infinite")$title, "`` has 1 infinite value")
  expect_identical(spoken(said), "! lone: `` has 1 infinite value")
  expect_true(pl_clean())
})

# ---- Warnings a reader puts off, text that is not valid, what was left after the three defects ----

test_that("a warning a reader puts off until the data is read still reaches the script", {
  # A reader that parses a column only when it is first read gives its warning
  # about values it could not parse then, once, to whoever reads first. Under
  # the audit that is the audit. The warning is the script's all the same.
  issue <- structure(class = c("vroom_parse_issue", "warning", "condition"),
                     list(message = "One or more parsing issues", call = NULL))
  told <- FALSE
  profile <- tidyaudit:::.pl_profile_column
  testthat::local_mocked_bindings(
    .pl_profile_column = function(x, opts) {
      if (!told) {
        told <<- TRUE
        warning(issue)
      }
      profile(x, opts)
    },
    .package = "tidyaudit"
  )
  lines <- c(
    "kept <- tryCatch(nrow(dplyr::filter(d, v > 12)), warning = function(w) 'rejected')",
    "again <- tryCatch(nrow(dplyr::filter(d, v > 12)), warning = function(w) 'rejected')"
  )
  run <- function(...) {
    told <<- FALSE
    env <- pl_env()
    env$d <- data.frame(v = c(12, NA, 23))
    path <- pl_script(lines)
    on.exit(unlink(path), add = TRUE)
    raised <- pl_heard(audit <- audit_pipeline(path, env = env, open = FALSE, quiet = TRUE, ...))
    list(audit = audit, raised = raised, kept = env$kept, again = env$again)
  }
  got <- run()
  # The handler the script set up hears it, the first time and only then.
  expect_identical(got$kept, "rejected")
  expect_identical(got$again, 1L)
  expect_identical(got$raised, character())
  # It is not a note of the audit's, and the call it came out of is recorded
  # in full: it is handed on when the audit's own work is done.
  expect_length(got$audit$notes, 0L)
  filters <- Filter(function(n) identical(n$op, "filter"), got$audit$nodes)
  expect_length(filters, 2L)
  expect_equal(filters[[1L]]$diag$n_out, 1L)

  # With nothing set up to hear it, it is a warning of the statement, as it
  # would be without the audit.
  lines <- "kept <- nrow(dplyr::filter(d, v > 12))"
  got <- run()
  expect_identical(got$raised, "One or more parsing issues")
  expect_identical(got$kept, 1L)
  expect_identical(unname(got$audit$statements)[[1L]]$warnings, "One or more parsing issues")
  expect_length(got$audit$notes, 0L)
  # Read first when a statement is gone over at its end, it reaches whoever
  # runs the script.
  lines <- c("e <- d[1:2, , drop = FALSE]", "n <- nrow(e)")
  got <- run()
  expect_identical(got$raised, "One or more parsing issues")
  expect_length(got$audit$notes, 0L)
  expect_true(pl_clean())
})

test_that("a lazy reader's parsing issue rejects the data with the audit as without", {
  skip_if_not_installed("readr")
  read <- function(lazy) {
    sprintf("readr::read_csv(I('v\\n12\\nbad\\n23\\n'), col_types = 'd', lazy = %s)", lazy)
  }
  for (lazy in c(TRUE, FALSE)) {
    lines <- c(
      "total <- tryCatch(",
      sprintf("  sum(%s$v, na.rm = TRUE),", read(lazy)),
      "  warning = function(w) 'rejected'",
      ")",
      # The same reader with nothing set up to hear it.
      sprintf("loose <- %s", read(lazy)),
      "kept <- sum(loose$v, na.rm = TRUE)"
    )
    label <- paste("lazy =", lazy)
    path <- pl_script(lines)
    plain <- pl_env()
    heard_plain <- pl_heard(source(path, local = plain))
    env <- pl_env()
    heard <- pl_heard(audit <- audit_pipeline(path, env = env, open = FALSE, quiet = TRUE))
    expect_identical(env$total, plain$total, label = label)
    expect_identical(env$kept, plain$kept, label = label)
    expect_identical(heard, heard_plain, label = label)
    expect_length(audit$notes, 0L)
    expect_true(pl_clean())

    # Started from inside the script.
    tagged <- pl_script(c("tidyaudit::audit_on(open = FALSE, quiet = TRUE)", lines,
                          "tidyaudit::audit_off()"))
    env <- pl_env()
    heard <- pl_heard(source(tagged, local = env))
    expect_identical(env$total, plain$total, label = label)
    expect_identical(env$kept, plain$kept, label = label)
    expect_identical(heard, heard_plain, label = label)
    expect_length(audit_last()$notes, 0L)
    expect_true(pl_clean())
    unlink(c(path, tagged))
    # What makes this a test: this reader does reject the row when it is read.
    if (lazy) expect_identical(plain$total, "rejected")
  }
})

test_that("text that is not valid in its encoding costs the audit neither its findings nor its report", {
  # A byte that is no character where every text is UTF-8: a file in Latin-1,
  # read without saying so. Elsewhere any byte is a character.
  skip_if_not(isTRUE(l10n_info()[["UTF-8"]]), "this session takes any byte for a character")
  failed <- function(audit) grep("failed|could not", audit$notes, value = TRUE)
  audits <- list()
  usual <- c("d <- data.frame(id = c(1, 1, 2), k = c('a', 'b ', 'N/A'))", "e <- dplyr::filter(d, id > 1)")

  # In the name of a column of a table that comes into the pipeline.
  env <- pl_env()
  env$d <- data.frame(id = c(1, 1, 2), k = c("a", "b ", "N/A"))
  names(env$d)[1L] <- "id\xff"
  path <- pl_script(c("e <- dplyr::filter(d, k != 'a')", "g <- transform(e, z = 1)"))
  said <- cli::cli_fmt(audits$name <- audit_pipeline(path, env = env, open = FALSE, quiet = TRUE,
                                                     messages = TRUE))
  unlink(path)
  expect_identical(failed(audits$name), character())
  expect_true(all(c("na_words", "padded") %in% pl_codes(audits$name)))
  # The name is kept as the table has it, and written out where it is shown.
  expect_identical(pl_named(audits$name, "e")$col_names, c("id\xff", "k"))
  shown <- unlist(lapply(audits$name$flags, function(f) c(f$title, f$detail, f$columns)))
  expect_true(all(validEnc(shown)))
  expect_true(any(grepl("filter: dropped 1 of 3 rows", said, fixed = TRUE)))
  expect_true(any(grepl("spells out missing values as text", said, fixed = TRUE)))

  # In a comment inside a statement.
  path <- tempfile("pl-", fileext = ".R")
  writeLines(c("d <- data.frame(id = c(1, 1, 2),  # caf\xe9", "                k = c('a', 'b ', 'N/A'))",
               usual[[2L]]), path, useBytes = TRUE)
  said <- cli::cli_fmt(audits$code <- audit_pipeline(path, env = pl_env(), open = FALSE, quiet = TRUE,
                                                     messages = TRUE))
  unlink(path)
  expect_identical(failed(audits$code), character())
  expect_true(all(c("na_words", "padded", "filter_most") %in% pl_codes(audits$code)))
  code <- unname(audits$code$statements)[[1L]]$code
  expect_true(validEnc(code))
  expect_match(code, "# caf<e9>", fixed = TRUE)
  expect_true(any(grepl("filter: dropped 2 of 3 rows", said, fixed = TRUE)))

  # In what a warning says. The script's own warning is left as it is.
  lines <- c(usual, "warning('caf\\xe9')")
  path <- pl_script(lines)
  raised <- pl_heard(audits$warning <- audit_pipeline(path, env = pl_env(), open = FALSE, quiet = TRUE))
  unlink(path)
  expect_identical(raised, "caf\xe9")
  expect_identical(failed(audits$warning), character())
  expect_identical(unname(audits$warning$statements)[[3L]]$warnings, "caf<e9>")
  expect_identical(pl_flag(audits$warning, "warning")$title, "1 warning: caf<e9>")
  expect_true("na_words" %in% pl_codes(audits$warning))

  # In what the error that stops the run says.
  path <- pl_script(c(usual, "stop('caf\\xe9 again')"))
  expect_error(suppressMessages(audit_pipeline(path, env = pl_env(), open = FALSE, quiet = TRUE)))
  unlink(path)
  audits$error <- audit_last()
  expect_true(audits$error$failed)
  expect_identical(failed(audits$error), character())
  expect_identical(pl_flag(audits$error, "error")$title, "Error: caf<e9> again")
  expect_true("na_words" %in% pl_codes(audits$error))

  # In the values of a key.
  audits$key <- pl_run(c(
    "x <- data.frame(k = c('a\\xff', 'b', 'c'), v = 1:3)",
    "y <- data.frame(k = c('b', 'c', 'd'), w = 1:3)",
    "j <- dplyr::left_join(x, y, by = 'k')"
  ))
  expect_identical(failed(audits$key), character())
  expect_equal(pl_named(audits$key, "j")$diag$n_only_x, 1L)
  expect_identical(pl_named(audits$key, "j")$diag$only_x, "\"a<ff>\"")
  expect_true("join_unmatched" %in% pl_codes(audits$key))
  expect_true(pl_clean())

  # Every one of them prints, and goes into a report that is valid text.
  skip_if_not_installed("jsonlite")
  for (name in names(audits)) {
    expect_true(any(grepl("Pipeline audit", cli::cli_fmt(print(audits[[name]])), fixed = TRUE)),
                label = name)
    out <- tempfile(fileext = ".html")
    written <- tryCatch(audit_export(audits[[name]], out), error = function(e) conditionMessage(e))
    expect_identical(written, normalizePath(out, winslash = "/", mustWork = FALSE), label = name)
    if (file.exists(out)) expect_true(all(validUTF8(readLines(out, warn = FALSE))), label = name)
    unlink(out)
  }
})

test_that("a column that cannot be read in full says what is known of it", {
  # The profile of a column whose values cannot be taken out fails. Its
  # missing values can still be counted.
  methods <- list(
    `[.pl_stubborn` = function(x, i) stop("no taking out"),
    `[.pl_mute` = function(x, i) stop("no taking out"),
    is.na.pl_mute = function(x) stop("no saying")
  )
  for (name in names(methods)) assign(name, methods[[name]], envir = globalenv())
  on.exit(rm(list = names(methods), envir = globalenv()), add = TRUE)
  table <- function(shift = 0) {
    env <- pl_env()
    env$d <- data.frame(row = 1:6 + shift, k = c("p", "q ", "r", "N/A", "s", "t"))
    env$d$odd <- structure(c("a", NA, "b", "a", NA, "b"), class = "pl_stubborn")
    env$d$mute <- structure(c("a", NA, "b", "a", NA, "b"), class = "pl_mute")
    env
  }
  lines <- "e <- transform(d, z = row * 2)"
  first <- pl_run(lines, env = table())
  node <- pl_named(first, "d")
  profile <- function(column) first$columns[[node$cols[[match(column, node$col_names)]]]]
  expect_identical(profile("odd")[c("kind", "n_na")], list(kind = "other", n_na = 2L))
  expect_identical(profile("mute")[c("kind", "n_na")], list(kind = "other", n_na = NA_integer_))
  # A total with a count missing from it is not known either: it is not the
  # total of the counts there are.
  expect_identical(node$n_na, NA_real_)
  expect_identical(pl_named(first, "e")$changes$n_na, c(NA_real_, NA_real_))
  expect_true(all(c("na_words", "padded") %in% pl_codes(first)))

  # A missing count that is not known is no change since an earlier run, and
  # does not stop the two from being compared.
  second <- pl_run(lines, env = table(shift = 100), baseline = first)
  expect_length(second$notes, 0L)
  expect_false(is.null(second$drift))
  compared <- Filter(function(t) identical(t$status, "compared"), second$drift$tables)
  expect_gt(length(compared), 0L)
  expect_true(all(vapply(compared, function(t) !length(t$missing), logical(1L))))

  # Nothing read is nothing found: no share of the values is a number or a
  # date when none of the rows that were read holds a value.
  sparse <- pl_profile_of(c(NA, "a", rep(NA, 7)), sample_above = 5L, sample_size = 2L)
  expect_identical(sparse[c("n_distinct", "num_share", "date_share")],
                   list(n_distinct = 0L, num_share = 0, date_share = 0))
})

test_that("columns without a name are reported as such, however the table lacks them", {
  audit <- pl_run(c(
    "bare <- stats::setNames(data.frame(a = 1:3, b = 4:6), NULL)",
    "blank <- stats::setNames(data.frame(a = 1:3, b = 4:6), c('', ''))",
    "half <- stats::setNames(data.frame(a = 1:3, b = 4:6), c('a', NA))",
    "auto <- stats::setNames(data.frame(a = 1:3, b = 4:6), c('...1', 'b'))",
    "named <- data.frame(a = 1:3, A = 4:6)"
  ))
  expect_length(audit$notes, 0L)
  titles <- function(code) {
    vapply(Filter(function(f) identical(f$code, code), audit$flags), `[[`, character(1L), "title")
  }
  expect_setequal(titles("unnamed_columns"), c(
    "`bare` has 2 columns without a name",
    "`blank` has 2 columns without a name",
    "`half` has 1 column without a name",
    "`auto` has 1 column without a name: `...1`"
  ))
  # Having no name is not having a name that differs from another by its case.
  expect_identical(titles("similar_names"), "Column names differ only by case or spacing: `a`, `A`")
})

test_that("the audit's own code stays behind its boundary wherever a script meets it", {
  # Standing in for a function the script looks up, putting the stand-ins
  # back when a package is attached, and reading a script that another runs.
  owner <- tidyaudit:::.pl_owner
  attach_shims <- tidyaudit:::.pl_attach_shims
  srcref_text <- tidyaudit:::.pl_srcref_text
  attached <- 0L
  testthat::local_mocked_bindings(
    .pl_owner = function(name, fn) {
      if (identical(name, "filter")) warning("the audit's own, about a stand-in")
      owner(name, fn)
    },
    .pl_attach_shims = function() {
      attached <<- attached + 1L
      # The first time is the audit starting, before any of the script.
      if (attached > 1L) warning("the audit's own, about the search path")
      attach_shims()
    },
    .pl_srcref_text = function(srcrefs, n, parsed = NULL) {
      if (n == 1L) warning("the audit's own, about a script")
      srcref_text(srcrefs, n, parsed)
    },
    .package = "tidyaudit"
  )
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  child <- file.path(dir, "child.R")
  writeLines("h <- data.frame(z = 1:2)", child)
  lines <- c(
    "library(stats)",
    "d <- data.frame(x = 1:3)",
    "e <- dplyr::filter(d, x > 1)",
    "f <- tryCatch(dplyr::filter(d, x > 2), warning = function(w) 'a warning')",
    sprintf("source('%s')", child)
  )
  plain <- pl_counted(lines, audited = FALSE)
  env <- pl_env()
  path <- pl_script(lines)
  on.exit(unlink(path), add = TRUE)
  raised <- pl_heard(audit <- audit_pipeline(path, env = env, open = FALSE, quiet = TRUE))
  expect_identical(raised, character())
  expect_identical(env$f, plain$f)
  expect_true(all(vapply(audit$statements, function(st) !length(st$warnings), logical(1L))))
  expect_false("warning" %in% pl_codes(audit))
  for (about in c("a stand-in", "the search path", "a script")) {
    expect_true(any(grepl(paste("the audit's own, about", about), audit$notes, fixed = TRUE)),
                label = about)
  }
  expect_identical(anyDuplicated(audit$notes), 0L)
  expect_equal(pl_named(audit, "e")$diag$n_out, 2L)
  expect_equal(pl_named(audit, "h")$nrow, 2L)
  expect_true(pl_clean())
})

test_that("a stage that fails while the audit is put together costs the others nothing", {
  testthat::local_mocked_bindings(
    .pl_outputs = function(x) stop("no outputs today"),
    .package = "tidyaudit"
  )
  lines <- c("d <- data.frame(k = c(1, 2, NA))", "e <- dplyr::filter(d, k > 1)")
  audit <- pl_run(lines)
  expect_identical(audit$notes, "output summary failed: no outputs today")
  expect_identical(audit$outputs, list())
  expect_true("filter_na" %in% pl_codes(audit))
  expect_true("internal" %in% vapply(audit$coverage, `[[`, character(1L), "kind"))
  # What it failed on is data, for all the audit knows.
  expect_identical(pl_run(lines, values = FALSE)$notes, "output summary failed")
})

# ---- Columns still on file, an audit that always ends, names kept as they are ----

# Runs a script in a session that turns warnings into errors: as it is
# ("plain"), under audit_pipeline() ("pipeline"), or between audit_on() and
# audit_off() ("tagged"). Returns whether it stopped, what it left in `total`,
# what the reader says of each column of `d` once it has run (which are in
# memory, which still on file), and the audit. `before` is run first, as what
# the session did before the script, and before any audit began.
pl_strict_run <- function(lines, how, ..., before = NULL) {
  env <- pl_env()
  lines <- c(lines, "state <- if (exists('d')) utils::capture.output(vroom::vroom_str(d)) else NULL")
  if (identical(how, "tagged")) {
    lines <- c("tidyaudit::audit_on(open = FALSE, quiet = TRUE)", lines, "tidyaudit::audit_off()")
  }
  path <- pl_script(lines)
  old <- options(warn = 2)
  on.exit({
    options(old)
    unlink(path)
    pl_end()
  }, add = TRUE)
  if (length(before)) eval(parse(text = before), env)
  failed <- tryCatch({
    if (identical(how, "pipeline")) {
      audit_pipeline(path, env = env, open = FALSE, quiet = TRUE, ...)
    } else {
      source(path, local = env)
    }
    NULL
  }, error = function(e) conditionMessage(e))
  list(failed = failed, total = env$total, state = env$state,
       audit = if (identical(how, "plain")) NULL else audit_last())
}

# The profile the audit holds of one column of the table that goes by `table`.
pl_column <- function(audit, table, column) {
  node <- pl_named(audit, table)
  audit$columns[[node$cols[[match(column, node$col_names)]]]]
}

test_that("a column still on file is left there for the script to read", {
  skip_if_not_installed("readr")
  # A reader that parses a column only when it is asked for a value gives its
  # warning about what it cannot parse then, once. Whether and when that
  # happens is the script's doing: the audit reads no column that is still on
  # file. Every case runs in a session that turns warnings into errors, where
  # a column read by the audit alone stops the script.
  both <- "readr::read_csv(I('good,bad\\n12,4\\n23,oops\\n'), col_types = 'dd', lazy = TRUE)"
  one <- "readr::read_csv(I('v\\n12\\nbad\\n23\\n'), col_types = 'd', lazy = TRUE)"
  cases <- list(
    # Only the column that parses is ever read.
    unused = sprintf("total <- sum(%s$good)", both),
    # Read in one statement, used in another that is ready for the warning.
    later = c(sprintf("d <- %s", one),
              "total <- tryCatch(sum(d$v, na.rm = TRUE), warning = function(w) 'rejected')"),
    # Verbs that carry the unread column along, change it, or sit next to it.
    carried = c(
      sprintf("d <- %s", both),
      # A filter reads the rows it keeps, of every column: here the one row
      # whose `bad` parses.
      "kept <- dplyr::filter(d, good < 20)",
      "over <- dplyr::mutate(d, bad = 0)",
      "twice <- dplyr::mutate(d, good = good * 2)",
      "first <- dplyr::distinct(d, good, .keep_all = TRUE)",
      "joined <- dplyr::left_join(d, data.frame(good = 12, z = 1), by = 'good')",
      "picked <- dplyr::select(d, bad, good)",
      "alias <- d",
      "total <- c(nrow(kept), sum(over$bad), sum(twice$good), nrow(first), nrow(joined), ncol(picked))"
    )
  )
  run <- pl_strict_run
  for (name in names(cases)) {
    plain <- run(cases[[name]], "plain")
    expect_null(plain$failed, label = paste(name, "plain"))
    for (how in c("pipeline", "tagged")) {
      label <- paste(name, how)
      got <- run(cases[[name]], how)
      expect_null(got$failed, label = label)
      expect_identical(got$total, plain$total, label = label)
      # The audit read nothing the script did not: the same columns are in
      # memory, and the same still on file.
      expect_identical(got$state, plain$state, label = label)
      expect_length(got$audit$notes, 0L)
      expect_true(pl_clean())
    }
  }
  expect_identical(run(cases$unused, "plain")$total, 35)
  expect_identical(run(cases$later, "plain")$total, "rejected")
  # The reader's parsing problems are reported as far as the reader has met
  # them, which is as far as the script has read: none of a column nothing
  # read, and the one the script was warned of.
  expect_false("parse_problems" %in% pl_codes(run(cases$unused, "pipeline")$audit))
  for (how in c("pipeline", "tagged")) {
    met <- pl_flag(run(cases$later, how)$audit, "parse_problems")
    expect_match(met$title, "reported at least 1 parsing problem", fixed = TRUE, label = how)
    expect_match(met$detail, "read lazily", fixed = TRUE, label = how)
  }

  # What the audit says of such a table: the type of a column it did not read
  # and nothing else, and that it was not read.
  audit <- run(cases$carried, "pipeline", keys = list(d = "bad", kept = "good"))$audit
  expect_length(audit$notes, 0L)
  profile <- function(table, column) {
    node <- pl_named(audit, table)
    audit$columns[[node$cols[[match(column, node$col_names)]]]]
  }
  expect_identical(profile("d", "bad"), list(type = "numeric", kind = "unread", why = "file"))
  # `good` was on file when `d` was read, and in memory once the script had
  # doubled it: it is examined then, for the step that read it.
  expect_identical(profile("d", "good")[c("kind", "n_na", "sum")],
                   list(kind = "num", n_na = 0L, sum = 35))
  # What a verb returns in memory is examined: the rows a filter kept, a
  # column the script made, whatever it replaced.
  expect_identical(profile("kept", "good")[c("kind", "n_na")], list(kind = "num", n_na = 0L))
  expect_identical(profile("kept", "bad")$kind, "num")
  expect_identical(profile("over", "bad")$kind, "num")
  expect_identical(profile("twice", "good")$kind, "num")
  # A column carried along unread stays unread, under whatever name.
  for (table in c("twice", "first", "joined", "picked")) {
    expect_identical(profile(table, "bad")$kind, "unread", label = table)
  }
  # A column the script only read is the column it was: every step that
  # carries it shares what was found of it, and none is said to have changed
  # it.
  expect_identical(profile("picked", "good"), profile("d", "good"))
  expect_identical(pl_named(audit, "picked")$changes$modified, character())
  expect_identical(pl_named(audit, "over")$changes$modified, "bad")
  # The join compared `good`, which is in memory by then, and is checked.
  expect_identical(pl_named(audit, "joined")$diag$relation, "one-to-one")
  expect_null(pl_named(audit, "d")$dup_rows)
  # A declared key is checked where its column is in memory, and not where it
  # is still on file.
  expect_true(pl_named(audit, "kept")$key$valid)
  expect_null(pl_named(audit, "d")$key)
  expect_false("key_invalid" %in% pl_codes(audit))
  gaps <- Filter(function(g) identical(g$kind, "unread"), audit$coverage)
  expect_length(gaps, 1L)
  expect_match(gaps[[1L]]$text, "still on file", fixed = TRUE)
  expect_match(gaps[[1L]]$text, "did not read", fixed = TRUE)
  expect_true(any(grepl("`d`: `bad`", gaps[[1L]]$items, fixed = TRUE)))
  expect_false(any(grepl("`good`", gaps[[1L]]$items, fixed = TRUE)))
  keys <- Filter(function(g) identical(g$kind, "unread_keys"), audit$coverage)
  expect_length(keys, 1L)
  expect_true(any(grepl("`d`", keys[[1L]]$items, fixed = TRUE)))
  skip_if_not_installed("jsonlite")
  out <- tempfile(fileext = ".html")
  on.exit(unlink(out), add = TRUE)
  expect_identical(audit_export(audit, out), normalizePath(out, winslash = "/"))
})

test_that("an audit ends, and leaves nothing behind, whatever its last step meets", {
  after <- function() {
    clean <- pl_clean()
    pl_end()
    another <- tryCatch({
      pl_run("i <- 1")
      TRUE
    }, error = function(e) conditionMessage(e))
    list(clean = clean, another = another)
  }

  # Going over the last statement fails outright.
  testthat::local_mocked_bindings(
    .pl_tag_rest_end = function(s) stop("nothing closes today"),
    .package = "tidyaudit"
  )
  lines <- c("d <- data.frame(k = c(1, 2, NA))", "e <- dplyr::filter(d, k > 1)")
  audit <- tryCatch(pl_run(lines), error = function(e) conditionMessage(e))
  last <- audit_last()
  left <- after()
  expect_true(left$clean)
  expect_true(left$another)
  # The audit of everything up to there is still handed over.
  expect_s3_class(audit, "pipeline_audit")
  expect_true("filter_na" %in% pl_codes(audit))
  expect_identical(audit$notes, "closing the audit failed: nothing closes today")
  expect_identical(last, audit)

  # audit_off() cannot work out how the run is going: it fails, and the
  # audit is over all the same.
  testthat::local_mocked_bindings(
    .pl_exit_verdict = function(f) stop("no verdict today"),
    .package = "tidyaudit"
  )
  job <- function() {
    audit_on(open = FALSE, quiet = TRUE)
    d <- data.frame(k = 1:3)
    audit_off()
  }
  expect_error(job(), "no verdict today")
  left <- after()
  expect_true(left$clean)
  expect_true(left$another)
})

test_that("an audit ended by its script leaves nothing behind when a warning is owed", {
  # A warning the script is owed (see the test of a reader's warning above) is
  # raised while the audit goes over the last statement, in a session that
  # turns warnings into errors.
  issue <- structure(class = c("vroom_parse_issue", "warning", "condition"),
                     list(message = "One or more parsing issues", call = NULL))
  profile <- tidyaudit:::.pl_profile_column
  testthat::local_mocked_bindings(
    .pl_profile_column = function(x, opts) {
      warning(issue)
      profile(x, opts)
    },
    .package = "tidyaudit"
  )
  job <- function() {
    audit_on(name = "ended by the script", open = FALSE, quiet = TRUE)
    d <- data.frame(v = c(12, NA, 23))
    audit_off()
    nrow(d)
  }
  old <- options(warn = 2)
  on.exit({
    options(old)
    pl_end()
  }, add = TRUE)
  out <- tryCatch(job(), error = function(e) conditionMessage(e))
  options(old)
  # The script hears what it is owed, as the error this session makes of it,
  # once the audit has ended and handed over its result.
  expect_match(out, "One or more parsing issues", fixed = TRUE)
  expect_true(pl_clean())
  expect_identical(audit_last()$name, "ended by the script")
  expect_equal(pl_named(audit_last(), "d")$nrow, 3L)
  expect_true(isTRUE(audit_last()$delivered))
  expect_s3_class(pl_run("i <- 1"), "pipeline_audit")
})

test_that("a table read lazily and never used does not stop audit_off()", {
  skip_if_not_installed("readr")
  env <- pl_env()
  path <- pl_script("incoming <- readr::read_csv(I('v\\n12\\nbad\\n23\\n'), col_types = 'd', lazy = TRUE)")
  source(path, local = env)
  unlink(path)
  job <- function() {
    audit_on(open = FALSE, quiet = TRUE)
    d <- env$incoming
    audit_off()
    nrow(d)
  }
  old <- options(warn = 2)
  on.exit({
    options(old)
    pl_end()
  }, add = TRUE)
  out <- tryCatch(job(), error = function(e) conditionMessage(e))
  options(old)
  expect_identical(out, 3L)
  expect_true(pl_clean())
  expect_length(audit_last()$notes, 0L)
  expect_s3_class(pl_run("i <- 1"), "pipeline_audit")
})

test_that("a column whose name is not valid text is still found by its name", {
  skip_if_not(isTRUE(l10n_info()[["UTF-8"]]), "this session takes any byte for a character")
  lines <- function(name) c(
    "d <- data.frame(id = 1:3, amount = c('10', 'oops', '20'))",
    sprintf("names(d)[2] <- '%s'", name),
    "parsed <- suppressWarnings(dplyr::mutate(d, dplyr::across(2, as.numeric)))",
    # A total that moves because a join repeats rows.
    "pay <- stats::setNames(data.frame(k = c(1, 1, 2), v = c(10, 10, 30)), c('k', names(d)[2]))",
    "more <- dplyr::left_join(pay, data.frame(k = c(2, 2), z = 1:2), by = 'k')"
  )
  about <- function(audit) vapply(audit$flags, function(f) paste(f$severity, f$code), character(1L))
  for (values in c(TRUE, FALSE)) {
    odd <- pl_run(lines("amount\\xe9"), values = values)
    usual <- pl_run(lines("amount_e"), values = values)
    # Everything found for a name that is valid text is found for this one.
    expect_identical(about(odd), about(usual))
    expect_true("high coercion_na" %in% about(odd))
    expect_length(odd$notes, 0L)
    changed <- pl_named(odd, "parsed")$diag$modified
    expect_length(changed, 1L)
    expect_identical(changed[[1L]]$na_new, 1L)
    expect_identical(changed[[1L]]$n_changed, pl_named(usual, "parsed")$diag$modified[[1L]]$n_changed)
    # Totals are only kept with values.
    expect_length(pl_named(odd, "more")$diag$sums, if (values) 1L else 0L)
    # The record keeps the name as the table has it. Where it is shown, the
    # byte that is no character is written out.
    expect_identical(pl_named(odd, "parsed")$col_names, c("id", "amount\xe9"))
    expect_identical(changed[[1L]]$column, "amount\xe9")
    flag <- pl_flag(odd, "coercion_na")
    expect_match(flag$title, "of `amount<e9>` became NA", fixed = TRUE)
    expect_identical(flag$columns, "amount<e9>")
    if (values) {
      expect_match(pl_flag(odd, "join_row_growth")$detail, "sum of `amount<e9>`", fixed = TRUE)
    }
    shown <- unlist(lapply(odd$flags, function(f) c(f$title, f$detail, f$columns)))
    expect_true(all(validEnc(shown)))
  }
  said <- pl_said(lines("amount\\xe9"))
  expect_true(any(grepl("of `amount<e9>` became NA", said, fixed = TRUE)))
  expect_length(audit_last()$notes, 0L)
  skip_if_not_installed("jsonlite")
  out <- tempfile(fileext = ".html")
  on.exit(unlink(out), add = TRUE)
  expect_identical(audit_export(audit_last(), out), normalizePath(out, winslash = "/"))
  expect_true(all(validUTF8(readLines(out, warn = FALSE))))
})


# ---- A table read lazily: what is left alone, what is examined later, what is not known ----

test_that("a column still on file is left alone wherever it sits and whatever R has made of it", {
  skip_if_not_installed("readr")
  skip_if_not_installed("tidyr")
  # A column on file does not have to be a column of the table. It can sit in
  # a packed table or in a list, or inside the vector R makes of it when it is
  # turned into text or given an attribute, which holds the column and reads
  # it only when asked. Reading any of them reads the file. Every case runs in
  # a session that turns warnings into errors, where a column read by the
  # audit alone stops the script.
  both <- "readr::read_csv(I('good,bad\\n12,4\\n23,oops\\n'), col_types = 'dd', lazy = TRUE)"
  # R copies a short vector that is given an attribute, and wraps a long one.
  long <- paste0("readr::read_csv(I(paste0('good,bad\\n', paste(1:99, 1:99, sep = ',', ",
                 "collapse = '\\n'), '\\n100,oops\\n')), col_types = 'dd', lazy = TRUE)")
  cases <- list(
    packed = c(sprintf("d <- %s", both),
               "result <- tidyr::pack(d, extra = bad)",
               "total <- sum(result$good)"),
    deferred = c(sprintf("d <- %s", both),
                 "result <- dplyr::mutate(d, bad = as.character(bad))",
                 "total <- sum(result$good)"),
    wrapped = c(sprintf("d <- %s", long),
                "result <- data.frame(good = d$good + 0)",
                "result$bad <- structure(d$bad, unit = 'kg')",
                "total <- sum(result$good)"),
    listed = c(sprintf("d <- %s", both),
               "result <- data.frame(good = d$good + 0)",
               # All but the first value: one value, the one that does not parse,
               # and still on file.
               "result$bad <- list(d$bad[-1], d$bad[-1])",
               "total <- sum(result$good)"),
    inline = sprintf(paste0("total <- sum(tidyr::pack(dplyr::mutate(%s, text = as.character(bad)), ",
                            "extra = c(bad, text))$good)"), both)
  )
  why <- list(packed = c("extra", "inside"), deferred = c("bad", "held"),
              wrapped = c("bad", "held"), listed = c("bad", "inside"))
  said <- c(held = "(may hold a column on file)", inside = "(holds a column on file)")
  for (name in names(cases)) {
    plain <- pl_strict_run(cases[[name]], "plain")
    expect_null(plain$failed, label = paste(name, "plain"))
    for (how in c("pipeline", "tagged")) {
      label <- paste(name, how)
      got <- pl_strict_run(cases[[name]], how)
      expect_null(got$failed, label = label)
      expect_identical(got$total, plain$total, label = label)
      # The audit read nothing the script did not.
      expect_identical(got$state, plain$state, label = label)
      expect_length(got$audit$notes, 0L)
      expect_true(pl_clean())
      if (is.null(why[[name]])) next
      # What the audit says of such a column: that it was not read, and why.
      column <- why[[name]][[1L]]
      expect_identical(pl_column(got$audit, "result", column)[c("kind", "why")],
                       list(kind = "unread", why = why[[name]][[2L]]), label = label)
      gaps <- Filter(function(g) identical(g$kind, "unread"), got$audit$coverage)
      expect_length(gaps, 1L)
      expect_true(any(grepl(paste0("`", column, "` ", said[[why[[name]][[2L]]]]),
                            gaps[[1L]]$items, fixed = TRUE)), label = label)
      # The missing cells of a table with such a column are not known.
      expect_identical(pl_named(got$audit, "result")$n_na, NA_real_, label = label)
      # A column put in the place of another is not compared with it when
      # either was left unread, and the audit says so.
      if (identical(name, "deferred")) {
        changes <- Filter(function(g) identical(g$kind, "unread_changes"), got$audit$coverage)
        expect_length(changes, 1L)
        expect_true(any(grepl("`result`: `bad`", changes[[1L]]$items, fixed = TRUE)), label = label)
      }
    }
  }
  expect_identical(pl_strict_run(cases$packed, "plain")$total, 35)
  # A column in memory next to one that is left alone is examined as ever.
  expect_identical(pl_column(pl_strict_run(cases$listed, "pipeline")$audit, "result", "good")$kind,
                   "num")

  # In a run that reads nothing lazily, the forms R keeps a vector in are read
  # as they always were: nothing in them can be on file. That holds for a run
  # that follows one which did read lazily, too.
  ordinary <- c(
    "x <- data.frame(id = as.character(seq(0.5, 50, by = 0.5)), v = sort(seq(100, 1)))",
    "y <- dplyr::mutate(x, w = structure(v, unit = 'kg'))",
    "forms <- utils::capture.output(vroom::vroom_str(y))"
  )
  env <- pl_env()
  audit <- pl_run(ordinary, env = env)
  expect_gte(sum(grepl("altrep:true", env$forms, fixed = TRUE)), 2L)
  for (column in c("id", "v", "w")) {
    expect_false(identical(pl_column(audit, "y", column)$kind, "unread"), label = column)
  }
  expect_identical(pl_column(audit, "y", "id")$kind, "chr")
  expect_false("unread" %in% vapply(audit$coverage, function(g) g$kind %||% "", character(1L)))
  expect_identical(pl_named(audit, "y")$n_na, 0)
})

test_that("the audit reads no vector its reader does not say is in memory", {
  # The reader is stood in for, so that this runs where no lazy reader is
  # installed: it says of each vector what vroom says. A vector is on file
  # from when the stand-in is told so until the script "reads" it, and a
  # vector that is read while on file is caught at it.
  reader <- new.env()
  reader$theirs <- character()
  reader$file <- character()
  reader$held <- character()
  reader$touched <- character()
  at <- function(x) rlang::obj_address(x)
  ask <- function(x) {
    here <- at(x)
    if (here %in% reader$theirs) {
      sprintf("altrep:true\ttype:vroom::vroom_dbl\tlength:%d\tmaterialized:%s\n", length(x),
              if (here %in% reader$file) "false" else "true")
    } else if (here %in% reader$held) {
      "altrep:true\ttype:base::wrap_real\tmaterialized:true\n"
    } else {
      sprintf("altrep:false\ttype: %s\tlength:%d\n", typeof(x), length(x))
    }
  }
  testthat::local_mocked_bindings(.pl_ask_reader = function() ask, .package = "tidyaudit")
  caught <- function(x, how) {
    if (at(x) %in% reader$file) reader$touched <- c(reader$touched, how)
    invisible(NULL)
  }
  methods <- list(
    is.na.pl_tripwire = function(x) {
      caught(x, "is.na")
      is.na(unclass(x))
    },
    `[.pl_tripwire` = function(x, i) {
      caught(x, "[")
      unclass(x)[i]
    }
  )
  for (name in names(methods)) assign(name, methods[[name]], envir = globalenv())
  on.exit(rm(list = names(methods), envir = globalenv()), add = TRUE)
  wire <- function(x) structure(x, class = "pl_tripwire")

  table <- function(lazy) {
    env <- pl_env()
    env$d <- data.frame(id = 1:3)
    env$d$amt <- wire(c(NA, NA, 10))
    env$d$held <- c(1.5, NA, 3)
    env$d$box <- list(wire(7), 2, 3)
    env$d$pack <- data.frame(inner = wire(c(1, NA, 3)))
    # A list in a packed table: two levels down.
    deep <- data.frame(n = 4:6)
    deep$l <- list(wire(NA_real_), 2, 3)
    env$d$deep <- deep
    theirs <- c(at(env$d$amt), at(env$d$box[[1L]]), at(env$d$pack$inner), at(env$d$deep$l[[1L]]))
    reader$theirs <- if (lazy) theirs else character()
    reader$file <- reader$theirs
    reader$held <- at(env$d$held)
    reader$touched <- character()
    # The script brings `amt` into memory, as arithmetic on it would.
    env$pl_read <- function() reader$file <- setdiff(reader$file, theirs[[1L]])
    env
  }
  lines <- c(
    "a <- dplyr::mutate(d, z = id * 2)",
    "pl_read()",
    "b <- dplyr::select(d, id, amt)"
  )
  audit <- pl_run(lines, env = table(lazy = TRUE))
  expect_length(audit$notes, 0L)
  expect_identical(reader$touched, character())
  # `amt` was on file when `d` and `a` were recorded and in memory when the
  # pipeline came back to `d`: it is examined then, once, for every step that
  # carries it.
  expect_identical(pl_column(audit, "d", "amt")[c("kind", "n_na", "sum")],
                   list(kind = "num", n_na = 2L, sum = 10))
  expect_identical(pl_named(audit, "a")$cols[[2L]], pl_named(audit, "d")$cols[[2L]])
  expect_identical(pl_named(audit, "b")$cols[[2L]], pl_named(audit, "d")$cols[[2L]])
  # What could hold a column on file is left alone with it: a vector in a form
  # R made, a list, a packed table.
  expect_identical(pl_column(audit, "d", "held"),
                   list(type = "numeric", kind = "unread", why = "held"))
  expect_identical(pl_column(audit, "d", "box")[c("kind", "why")],
                   list(kind = "unread", why = "inside"))
  expect_identical(pl_column(audit, "d", "pack")[c("kind", "why")],
                   list(kind = "unread", why = "inside"))
  expect_identical(pl_column(audit, "d", "deep")[c("kind", "why")],
                   list(kind = "unread", why = "inside"))
  # A total is known when every count in it is, and is compared with nothing
  # when it is not.
  expect_identical(pl_named(audit, "d")$n_na, NA_real_)
  expect_identical(pl_named(audit, "a")$n_na, NA_real_)
  expect_identical(pl_named(audit, "b")$n_na, 2)
  expect_identical(pl_named(audit, "b")$changes$n_na, c(NA_real_, 2))
  expect_identical(pl_named(audit, "b")$changes$nas, list())
  expect_false("missing_rose" %in% pl_codes(audit))
  gaps <- Filter(function(g) identical(g$kind, "unread"), audit$coverage)
  expect_length(gaps, 1L)
  listed <- paste(gaps[[1L]]$items, collapse = "\n")
  expect_match(listed, "`held` (may hold a column on file)", fixed = TRUE)
  expect_match(listed, "`box` (holds a column on file)", fixed = TRUE)
  expect_match(listed, "`pack` (holds a column on file)", fixed = TRUE)
  expect_no_match(listed, "`amt`", fixed = TRUE)
  skip_if_not_installed("jsonlite")
  out <- tempfile(fileext = ".html")
  on.exit(unlink(out), add = TRUE)
  expect_identical(audit_export(audit, out), normalizePath(out, winslash = "/"))
  page <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(page, '"n_na":null', fixed = TRUE)

  # With nothing of the reader's in the run, every one of them is read as it
  # always was, the form R made included.
  plain <- pl_run(lines, env = table(lazy = FALSE))
  expect_length(plain$notes, 0L)
  expect_identical(pl_column(plain, "d", "held")[c("kind", "n_na")], list(kind = "num", n_na = 1L))
  expect_identical(pl_column(plain, "d", "box")$kind, "nested")
  expect_identical(pl_column(plain, "d", "pack")$kind, "nested")
  expect_identical(pl_column(plain, "d", "deep")[c("kind", "n_na")], list(kind = "nested", n_na = 1L))
  expect_false("unread" %in% vapply(plain$coverage, function(g) g$kind %||% "", character(1L)))
  expect_identical(pl_named(plain, "d")$n_na, 5)

  # At the console a statement is spoken of when it ends. What is found of a
  # column that comes into memory later is said then, of the table it was
  # found in, and once.
  env <- pl_env()
  env$d <- data.frame(id = 1:3)
  env$d$gone <- wire(c(NA_real_, NA, NA))
  reader$theirs <- at(env$d$gone)
  reader$file <- reader$theirs
  reader$held <- character()
  reader$touched <- character()
  env$pl_read <- function() reader$file <- character()
  said <- pl_said(c(
    "a <- dplyr::mutate(d, z = id * 2)",
    "pl_read()",
    "b <- dplyr::select(d, gone)"
  ), env = env)
  expect_identical(reader$touched, character())
  expect_identical(sub("^(.) .*\\.R:([0-9]+) +", "\\1 \\2 ", said), "! 1 d: `gone` is entirely missing")
  expect_identical(pl_flag(audit_last(), "all_missing")$table, "d")
  expect_length(audit_last()$notes, 0L)

  # The keys of a join are read by the join. They are counted as they are in
  # memory then, whatever was known of them when their tables were recorded.
  joined <- function(how) {
    env <- pl_env()
    env$x <- data.frame(k = c(1, NA), a = c(10, 20))
    env$y <- data.frame(k = c(1, NA), b = c(5, 6))
    reader$theirs <- c(at(env$x$k), at(env$y$k))
    reader$file <- reader$theirs
    reader$held <- character()
    env$pl_read <- function(value) {
      reader$file <- character()
      value
    }
    pl_run(c(
      "x2 <- dplyr::mutate(x, a2 = a)",
      "y2 <- dplyr::mutate(y, b2 = b)",
      sprintf("j <- dplyr::inner_join(pl_read(x), y, by = 'k', na_matches = %s)", how)
    ), env = env)
  }
  unknown <- joined("getOption('tidyaudit.test.na_matches', 'never')")
  diag <- pl_named(unknown, "j")$diag
  expect_identical(pl_named(unknown, "j")$nrow, 1L)
  expect_identical(vapply(c(diag$keys_x, diag$keys_y), `[[`, integer(1L), "n_na"), c(1L, 1L))
  expect_null(diag$match_x)
  expect_null(diag$relation)
  expect_match(diag$note, "could not be read from the call", fixed = TRUE)
  written <- joined("'never'")$nodes
  written <- Filter(function(n) identical(n$op, "inner_join"), written)[[1L]]$diag
  expect_identical(written[c("na_matches", "match_x", "match_y", "relation")],
                   list(na_matches = "never", match_x = 50, match_y = 50, relation = "one-to-one"))
})

test_that("what a lazily read column holds is examined once the script has read it", {
  skip_if_not_installed("readr")
  # A table read lazily is recorded before any of it is read. What the script
  # then brings into memory is the same table, and is examined for the step
  # that read it. A script that reads every column leaves the audit with what
  # it has of the same script reading eagerly.
  script <- function(lazy, used) c(
    sprintf(paste0("d <- readr::read_csv(I('id,amt,gone,code\\n1,NA,NA,007\\n2,NA,NA,012\\n",
                   "3,10,NA,012\\n3,10,NA,012\\n'), col_types = 'ddcc', lazy = %s)"), lazy),
    used,
    "out <- dplyr::select(d, id, amt)"
  )
  all_of_it <- "total <- sum(d$amt + 0, na.rm = TRUE) + sum(d$id + 0) + sum(order(d$gone)) + sum(order(d$code))"
  findings <- function(audit) {
    sort(vapply(audit$flags, function(f) paste(f$severity, f$code, f$table %||% ""), character(1L)))
  }
  for (how in c("pipeline", "tagged")) {
    # A key is declared in the call that runs the script.
    eager <- pl_strict_run(script("FALSE", all_of_it), how, keys = list(d = "id"))$audit
    expect_true(all(c("all_missing", "duplicate_rows") %in% pl_codes(eager)), label = how)
    expect_identical("key_invalid" %in% pl_codes(eager), identical(how, "pipeline"), label = how)
    plain <- pl_strict_run(script("TRUE", all_of_it), "plain")
    got <- pl_strict_run(script("TRUE", all_of_it), how, keys = list(d = "id"))
    expect_null(got$failed, label = how)
    expect_identical(got$total, plain$total, label = how)
    expect_identical(got$state, plain$state, label = how)
    lazy <- got$audit
    expect_length(lazy$notes, 0L)
    expect_identical(findings(lazy), findings(eager), label = how)
    for (table in c("d", "out")) {
      expect_identical(pl_named(lazy, table)$n_na, pl_named(eager, table)$n_na, label = table)
      expect_identical(pl_named(lazy, table)$changes, pl_named(eager, table)$changes, label = table)
    }
    for (column in c("id", "amt", "gone", "code")) {
      expect_identical(pl_column(lazy, "d", column), pl_column(eager, "d", column), label = column)
    }
    expect_identical(pl_named(lazy, "d")$dup_rows, pl_named(eager, "d")$dup_rows)
    expect_identical(pl_named(lazy, "d")$key, pl_named(eager, "d")$key)
    expect_identical(pl_named(lazy, "d")$diag$problems, 0L)
    expect_null(pl_named(lazy, "d")$diag$problems_so_far)
    expect_false(any(c("unread", "unread_keys") %in%
                       vapply(lazy$coverage, function(g) g$kind %||% "", character(1L))))
  }

  # A script that reads one column leaves the others unread, and a table with
  # an unread column has no known number of missing cells: not the number of
  # those that were counted, and no change from one step to the next.
  some <- pl_strict_run(script("TRUE", "total <- sum(d$amt + 0, na.rm = TRUE)"), "pipeline")
  expect_null(some$failed)
  some <- some$audit
  expect_identical(pl_column(some, "d", "amt")[c("kind", "n_na")], list(kind = "num", n_na = 2L))
  expect_identical(pl_column(some, "d", "id"), list(type = "numeric", kind = "unread", why = "file"))
  expect_identical(pl_named(some, "d")$n_na, NA_real_)
  expect_identical(pl_named(some, "out")$n_na, NA_real_)
  expect_identical(pl_named(some, "out")$changes$n_na, c(NA_real_, NA_real_))
  expect_identical(pl_named(some, "out")$changes$nas, list())
  expect_false("missing_rose" %in% pl_codes(some))
})

test_that("the keys of a join are counted before its rows are said to match", {
  skip_if_not_installed("readr")
  # A join reads its keys. A key read lazily was on file when its table was
  # recorded, with nothing known of its missing values, and is in memory once
  # the join has run. What is not known is not taken for none: the keys are
  # counted then, and the audit of a lazy read says of the join what the audit
  # of an eager one says.
  script <- function(lazy, how) c(
    sprintf("x <- readr::read_csv(I('k,a\\n1,10\\nNA,20\\n'), col_types = 'dd', lazy = %s)", lazy),
    sprintf("y <- readr::read_csv(I('k,b\\n1,5\\nNA,6\\n'), col_types = 'dd', lazy = %s)", lazy),
    sprintf("j <- dplyr::inner_join(x, y, by = 'k'%s)", how),
    "total <- nrow(j)"
  )
  ways <- c(
    unknown = ", na_matches = getOption('tidyaudit.test.na_matches', 'never')",
    never = ", na_matches = 'never'",
    default = ""
  )
  for (name in names(ways)) {
    eager <- pl_strict_run(script("FALSE", ways[[name]]), "pipeline")$audit
    for (how in c("pipeline", "tagged")) {
      label <- paste(name, how)
      plain <- pl_strict_run(script("TRUE", ways[[name]]), "plain")
      got <- pl_strict_run(script("TRUE", ways[[name]]), how)
      expect_null(got$failed, label = label)
      expect_identical(got$total, plain$total, label = label)
      expect_length(got$audit$notes, 0L)
      expect_identical(pl_named(got$audit, "j")$diag, pl_named(eager, "j")$diag, label = label)
      expect_identical(pl_codes(got$audit), pl_codes(eager), label = label)
    }
  }
  unknown <- pl_named(pl_strict_run(script("TRUE", ways[["unknown"]]), "pipeline")$audit, "j")
  expect_identical(unknown$nrow, 1L)
  expect_null(unknown$diag$match_x)
  expect_match(unknown$diag$note, "could not be read from the call", fixed = TRUE)
  never <- pl_named(pl_strict_run(script("TRUE", ways[["never"]]), "pipeline")$audit, "j")
  expect_identical(never$diag$match_x, 50)
  expect_true("join_na_keys" %in% pl_codes(pl_strict_run(script("TRUE", ""), "pipeline")$audit))
})

test_that("a table read and used in one expression keeps what its reader could not parse", {
  skip_if_not_installed("readr")
  # The table is gone when the statement ends, and the reader met the value it
  # could not parse only after the reading call had returned. The reader is
  # asked again once the statement is over, through what it left on the table.
  inline <- paste0("total <- suppressWarnings(sum(readr::read_csv(I('v\\n12\\nbad\\n23\\n'), ",
                   "col_types = 'd', lazy = TRUE)$v + 0, na.rm = TRUE))")
  kept <- c("d <- readr::read_csv(I('v\\n12\\nbad\\n23\\n'), col_types = 'd', lazy = TRUE)",
            "total <- suppressWarnings(sum(d$v + 0, na.rm = TRUE))")
  for (how in c("pipeline", "tagged")) {
    got <- pl_strict_run(inline, how)
    expect_null(got$failed, label = how)
    expect_identical(got$total, 35, label = how)
    expect_length(got$audit$notes, 0L)
    met <- pl_flag(got$audit, "parse_problems")
    expect_identical(met$severity, "high", label = how)
    expect_match(met$title, "reported at least 1 parsing problem", fixed = TRUE, label = how)
    # A table that is still there, with every column in memory, has no more to
    # tell: its count is the count.
    whole <- pl_flag(pl_strict_run(kept, how)$audit, "parse_problems")
    expect_match(whole$title, "reported 1 parsing problem", fixed = TRUE, label = how)
    expect_no_match(whole$detail, "read lazily", fixed = TRUE, label = how)
  }
})

test_that("a column still on file is left alone from the first one a run meets, wherever it is kept", {
  skip_if_not_installed("readr")
  # The first vector of a lazy reader's that a run meets does not have to be a
  # column of a table. Here it was read before the audit began and is kept in
  # a variable, a list, an environment or a function, and the script puts it
  # in a table inside a list, or inside the text or the copy R makes of it,
  # which hold the vector and read it only when asked. Every case runs in a
  # session that turns warnings into errors, where a value read by the audit
  # alone stops the script.
  one <- "readr::read_csv(I('v\\noops\\n'), col_types = 'd', lazy = TRUE)$v"
  # R copies a short vector that is given an attribute, and wraps a long one.
  long <- paste0("readr::read_csv(I(paste0('v\\n', paste(1:99, collapse = '\\n'), '\\noops\\n')), ",
                 "col_types = 'd', lazy = TRUE)$v")
  loose <- sprintf("bad <- %s", one)
  table <- "b <- data.frame(id = 1)"
  cases <- list(
    listed = list(before = loose, lines = c(table, "b$payload <- list(bad)"),
                  column = "payload", why = "inside"),
    nested = list(before = loose, lines = c(table, "b$payload <- list(list(1, list(bad)))"),
                  column = "payload", why = "inside"),
    last = list(before = loose, lines = c("b <- data.frame(id = 1:2)", "b$payload <- list(1, bad)"),
                column = "payload", why = "inside"),
    text = list(before = loose, lines = c(table, "b$txt <- as.character(bad)"),
                column = "txt", why = "held"),
    text_listed = list(before = loose, lines = c(table, "b$payload <- list(as.character(bad))"),
                       column = "payload", why = "inside"),
    wrapped = list(before = sprintf("bad <- %s", long),
                   lines = c("b <- data.frame(id = 1:100)", "b$w <- structure(bad, unit = 'kg')"),
                   column = "w", why = "held"),
    in_list = list(before = sprintf("keep <- list(1, list(v = %s))", one),
                   lines = c(table, "b$txt <- as.character(keep[[2]]$v)"),
                   column = "txt", why = "held"),
    in_env = list(before = c("store <- new.env()", sprintf("store$bad <- %s", one)),
                  lines = c(table, "b$txt <- as.character(store$bad)"),
                  column = "txt", why = "held"),
    # Kept by the function that uses it.
    in_function = list(
      before = sprintf(paste0("make <- local({ v <- %s; function() { b <- data.frame(id = 1); ",
                              "b$txt <- as.character(v); dplyr::mutate(b, k = id + 1) } })"), one),
      lines = "b <- make()", column = "txt", why = "held"
    ),
    # In no variable but one of a function that is running.
    in_frame = list(
      before = sprintf("carrier <- structure(list(), hidden = %s)", one),
      lines = c(paste0("f <- function(v) { b <- data.frame(id = 1); b$txt <- as.character(v); ",
                       "dplyr::mutate(b, k = id + 1) }"),
                "b <- f(attr(carrier, 'hidden'))"),
      column = "txt", why = "held"
    )
  )
  said <- c(held = "(may hold a column on file)", inside = "(holds a column on file)")
  for (name in names(cases)) {
    case <- cases[[name]]
    lines <- c(case$lines, "total <- nrow(b)")
    plain <- pl_strict_run(lines, "plain", before = case$before)
    expect_null(plain$failed, label = paste(name, "plain"))
    for (how in c("pipeline", "tagged")) {
      label <- paste(name, how)
      got <- pl_strict_run(lines, how, before = case$before)
      expect_null(got$failed, label = label)
      expect_identical(got$total, plain$total, label = label)
      expect_length(got$audit$notes, 0L)
      expect_true(pl_clean())
      # What the audit says of such a column: that it was not read, and why.
      expect_identical(pl_column(got$audit, "b", case$column)[c("kind", "why")],
                       list(kind = "unread", why = case$why), label = label)
      gaps <- Filter(function(g) identical(g$kind, "unread"), got$audit$coverage)
      expect_length(gaps, 1L)
      expect_true(any(grepl(paste0("`", case$column, "` ", said[[case$why]]), gaps[[1L]]$items,
                            fixed = TRUE)), label = label)
      expect_identical(pl_named(got$audit, "b")$n_na, NA_real_, label = label)
    }
  }

  # A value put into a call is not read to be shown either.
  inlined <- c("b <- do.call(data.frame, list(id = 1, v = bad))", "total <- nrow(b)")
  expect_null(pl_strict_run(inlined, "plain", before = loose)$failed)
  for (how in c("pipeline", "tagged")) {
    got <- pl_strict_run(inlined, how, before = loose)
    expect_null(got$failed, label = how)
    expect_identical(got$total, 1L, label = how)
    expect_length(got$audit$notes, 0L)
  }

  # In a run with nothing of the reader's anywhere, a list and the forms R
  # keeps a vector in are read as they always were.
  ordinary <- c(
    "x <- data.frame(id = as.character(seq(0.5, 50, by = 0.5)), v = sort(seq(100, 1)))",
    "x$l <- lapply(1:100, function(i) if (i == 3) NA else i)",
    "keep <- list(1, list(v = c(1, 2)))",
    "y <- dplyr::mutate(x, w = structure(v, unit = 'kg'))",
    "forms <- utils::capture.output(vroom::vroom_str(y))"
  )
  env <- pl_env()
  audit <- pl_run(ordinary, env = env)
  expect_length(audit$notes, 0L)
  expect_gte(sum(grepl("altrep:true", env$forms, fixed = TRUE)), 2L)
  expect_identical(pl_column(audit, "y", "id")$kind, "chr")
  expect_identical(pl_column(audit, "y", "w")$kind, "num")
  expect_identical(pl_column(audit, "y", "l")[c("kind", "n_na")], list(kind = "nested", n_na = 1L))
  expect_false("unread" %in% vapply(audit$coverage, function(g) g$kind %||% "", character(1L)))
  expect_identical(pl_named(audit, "y")$n_na, 1)
})

test_that("a list is asked about, and the reader's vectors looked for, in a run that has met none", {
  # The reader is stood in for, so that this runs where no lazy reader is
  # installed: it says of each vector what vroom says. `held` is in a form
  # that may hold another vector, and nothing shows what it holds.
  reader <- new.env()
  at <- function(x) rlang::obj_address(x)
  ask <- function(x) {
    here <- at(x)
    if (here %in% reader$theirs) {
      sprintf("altrep:true\ttype:vroom::vroom_dbl\tlength:%d\tmaterialized:false\n", length(x))
    } else if (here %in% reader$held) {
      "altrep:true\ttype:base::wrap_real\tmaterialized:true\n"
    } else {
      sprintf("altrep:false\ttype: %s\tlength:%d\n", typeof(x), length(x))
    }
  }
  testthat::local_mocked_bindings(.pl_ask_reader = function() ask, .package = "tidyaudit")
  # `place` puts a vector of the reader's somewhere in the session and says
  # which it is, or is left out. Nothing here keeps such a vector in a variable
  # of its own: the variables of a function that is running are looked through
  # as well, and this function is running while the audit is.
  theirs <- function(v) {
    reader$theirs <- c(reader$theirs, at(v))
    invisible(NULL)
  }
  run <- function(place = NULL, lines = "a <- dplyr::mutate(d, z = id * 2)") {
    env <- pl_env()
    env$d <- data.frame(id = 1:3)
    env$d$held <- c(1.5, NA, 3)
    reader$held <- at(env$d$held)
    reader$theirs <- character()
    if (!is.null(place)) place(env)
    # What the script makes later: a vector of the reader's, and one in a form
    # that may hold it.
    env$pl_lazy <- local({
      v <- c(7, NA)
      function() {
        theirs(v)
        v
      }
    })
    env$pl_held <- function() {
      # A new vector at every call: one written as a constant is the same
      # vector each time, once R has compiled the function.
      v <- c(4, NA, 6) + length(reader$held)
      reader$held <- c(reader$held, at(v))
      v
    }
    audit <- pl_run(lines, env = env)
    expect_length(audit$notes, 0L)
    audit
  }
  left <- list(type = "numeric", kind = "unread", why = "held")
  # Nothing of the reader's anywhere: read as it always was.
  none <- run()
  expect_identical(pl_column(none, "a", "held")[c("kind", "n_na")], list(kind = "num", n_na = 1L))
  expect_identical(pl_named(none, "a")$n_na, 1)
  expect_false("unread" %in% vapply(none$coverage, function(g) g$kind %||% "", character(1L)))

  # In a list of the table itself: the list is asked whatever the run has met,
  # and what it holds makes this a run that reads lazily.
  boxed <- run(function(env) {
    env$d$box <- list(1, c(7, NA), 3)
    theirs(env$d$box[[2L]])
  })
  expect_identical(pl_column(boxed, "a", "box")[c("kind", "why")], list(kind = "unread", why = "inside"))
  expect_identical(pl_column(boxed, "a", "held"), left)
  expect_identical(pl_named(boxed, "a")$n_na, NA_real_)

  # Wherever else the script keeps one.
  places <- list(
    variable = function(env) {
      env$loose <- c(7, NA)
      theirs(env$loose)
    },
    list = function(env) {
      env$keep <- list(1, list(inner = c(7, NA)))
      theirs(env$keep[[2L]]$inner)
    },
    table = function(env) {
      env$other <- data.frame(v = c(7, NA))
      theirs(env$other$v)
    },
    packed = function(env) {
      env$other <- data.frame(n = 1:2)
      env$other$pack <- data.frame(v = c(7, NA))
      theirs(env$other$pack$v)
    },
    environment = function(env) {
      env$store <- new.env()
      env$store$v <- c(7, NA)
      theirs(env$store$v)
    },
    closure = function(env) {
      env$fn <- local({
        kept <- c(7, NA)
        function() kept
      })
      theirs(environment(env$fn)$kept)
    },
    hidden_name = function(env) {
      env$.loose <- c(7, NA)
      theirs(env$.loose)
    }
  )
  for (name in names(places)) {
    audit <- run(places[[name]])
    expect_identical(pl_column(audit, "a", "held"), left, label = name)
    gaps <- Filter(function(g) identical(g$kind, "unread"), audit$coverage)
    expect_length(gaps, 1L)
    expect_true(any(grepl("`held` (may hold a column on file)", gaps[[1L]]$items, fixed = TRUE)),
                label = name)
  }

  # The script's environment is looked through from the start: the table is
  # there before the audit begins, and so is the list that holds the reader's
  # vector. Nothing that is running leads to that environment here but the
  # audit itself: it is made where it is handed over, and kept nowhere.
  handed <- function(...) pl_run("a <- dplyr::mutate(d, z = id * 2)", ...)
  early <- handed(env = local({
    env <- pl_env()
    env$d <- data.frame(id = 1:3)
    env$d$held <- c(1.5, NA, 3)
    reader$held <- at(env$d$held)
    env$keep <- list(1, list(inner = c(7, NA)))
    reader$theirs <- at(env$keep[[2L]]$inner)
    env
  }))
  expect_length(early$notes, 0L)
  expect_identical(pl_column(early, "a", "held"), left)

  # A search that does not finish has ruled nothing out: the vector is left
  # alone, and the audit notes why.
  failed <- testthat::with_mocked_bindings({
    env <- pl_env()
    env$d <- data.frame(id = 1:3)
    env$d$held <- c(1.5, NA, 3)
    reader$held <- at(env$d$held)
    reader$theirs <- character()
    pl_run("a <- dplyr::mutate(d, z = id * 2)", env = env)
  }, .pl_reader_about = function(...) stop("no"), .package = "tidyaudit")
  expect_match(failed$notes, "looking for columns still on file did not finish", fixed = TRUE)
  expect_identical(pl_column(failed, "a", "held"), left)

  # A variable that is still a promise, or that runs code when it is read, is
  # passed over: looking evaluates nothing.
  ran <- character()
  quiet <- run(function(env) {
    delayedAssign("later", {
      ran <<- c(ran, "promise")
      c(7, NA)
    }, assign.env = env)
    makeActiveBinding("live", function() {
      ran <<- c(ran, "active")
      c(7, NA)
    }, env)
  })
  expect_identical(ran, character())
  expect_identical(pl_column(quiet, "a", "held")$kind, "num")

  # A long list among the variables is looked through once, and again only
  # when the script has changed it: here to put the reader's vector in it,
  # which nothing else holds.
  long <- function(env) {
    env$big <- as.list(seq_len(1000))
    env$pl_into <- function(l) {
      v <- c(7, NA)
      theirs(v)
      l[[5L]] <- v
      l
    }
  }
  grown <- run(long, lines = c(
    "a <- dplyr::mutate(d, z = id * 2)",
    "b <- dplyr::mutate(d, held2 = pl_held())",
    "big <- pl_into(big)",
    "c <- dplyr::mutate(d, held3 = pl_held())"
  ))
  expect_identical(pl_column(grown, "a", "held")$kind, "num")
  expect_identical(pl_column(grown, "b", "held2")$kind, "num")
  expect_identical(pl_column(grown, "c", "held3"), left)
  expect_identical(pl_column(run(function(env) {
    env$big <- as.list(seq_len(1000))
    env$big[[900L]] <- c(7, NA)
    theirs(env$big[[900L]])
  }), "a", "held"), left)

  # A vector that was made before the reader's first one cannot hold it, and
  # stays read. One made after it is left alone.
  later <- run(lines = c(
    "a <- dplyr::mutate(d, z = id * 2)",
    "loose <- pl_lazy()",
    "b <- dplyr::mutate(d, held2 = pl_held())"
  ))
  expect_identical(pl_column(later, "a", "held")[c("kind", "n_na")], list(kind = "num", n_na = 1L))
  expect_identical(pl_column(later, "b", "held2"), left)
})

# The report is a page that draws itself: what a reader sees is made by the
# script in it, from the audit it carries. These run that script without a
# browser, so that what the page says can be tested and not only what the
# audit holds.

# The JavaScript engine to run it with: node where there is one, or the one
# macOS comes with. "" when there is neither.
pl_engine <- function() {
  node <- unname(Sys.which("node"))
  if (nzchar(node)) return(node)
  jsc <- "/System/Library/Frameworks/JavaScriptCore.framework/Versions/Current/Helpers/jsc"
  if (file.exists(jsc)) jsc else ""
}

# The parts of the report of `audit` as the page draws them: the overview, the
# list of tables, and for each of `nodes` what is shown when that step, and
# the table it belongs to, is selected. The page is given the little of a
# browser it asks for, and its script is run as it is, with one line added
# that hands out the function that selects.
pl_pages <- function(audit, nodes = character()) {
  report <- tempfile(fileext = ".html")
  file <- tempfile(fileext = ".js")
  drawn <- tempfile(fileext = ".json")
  said <- tempfile(fileext = ".txt")
  on.exit(unlink(c(report, file, drawn, said)), add = TRUE)
  audit_export(audit, report)
  page <- paste(readLines(report, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  cut <- function(open, close) {
    rest <- substring(page, regexpr(open, page, fixed = TRUE) + nchar(open))
    substring(rest, 1L, regexpr(close, rest, fixed = TRUE) - 1L)
  }
  data <- cut('<script type="application/json" id="pipeline-data">', "</script>")
  code <- cut("<script>\n", "</script>\n</body>")
  end <- "init();\n})();"
  if (!grepl(end, code, fixed = TRUE)) stop("the report's script does not end as expected")
  code <- sub(end, "init();\n__api = { select: select, G: G };\n})();", code, fixed = TRUE)
  driver <- c(
    "var __els = {}, __api = null;",
    paste0(
      "function __el(id) { if (!__els[id]) __els[id] = { id: id, innerHTML: '', textContent: '', ",
      "value: '', checked: true, style: {}, dataset: {}, clientWidth: 0, clientHeight: 0, ",
      "scrollTop: 0, parentNode: { style: {}, insertBefore: function () {} }, ",
      "classList: { add: function () {}, remove: function () {}, toggle: function () {}, ",
      "contains: function () { return false; } }, addEventListener: function () {}, ",
      "setAttribute: function () {}, getBoundingClientRect: function () { return { left: 0, top: 0 }; } }; ",
      "return __els[id]; }"
    ),
    paste0(
      "var document = { getElementById: __el, querySelectorAll: function () { return []; }, ",
      "addEventListener: function () {}, documentElement: { dataset: {} }, ",
      "createElement: function () { return __el('__new'); } };"
    ),
    paste0("var window = { matchMedia: function () { return { matches: false }; }, ",
           "addEventListener: function () {} };"),
    # The page scrolls a selection into view a moment later: nothing to do here.
    "var setTimeout = function () {};",
    paste0("__el('pipeline-data').textContent = ", jsonlite::toJSON(data, auto_unbox = TRUE), ";"),
    code,
    paste0("var __out = { overview: __el('page-overview').innerHTML, ",
           "tables: __el('page-tables').innerHTML, steps: {}, boxes: {} };"),
    paste0("var __ids = ", jsonlite::toJSON(as.character(nodes)), ";"),
    "__ids.forEach(function (id) {",
    "  __api.select('node', id, false); __out.steps[id] = __el('a-body').innerHTML;",
    "  __api.select('box', __api.G.boxOf[id], false); __out.boxes[id] = __el('a-body').innerHTML;",
    "});",
    # Written out in ASCII, whatever the console of the machine makes of the rest.
    paste0("var __text = JSON.stringify(__out).replace(/[\\u0080-\\uffff]/g, function (c) { ",
           "return '\\\\u' + ('0000' + c.charCodeAt(0).toString(16)).slice(-4); });"),
    "(typeof print === 'function' ? print : console.log)(__text);"
  )
  writeLines(enc2utf8(driver), file, useBytes = TRUE)
  # What the page said goes to a file, and what the engine has to say for
  # itself to another. Taken from the engine's output directly, a line this
  # long comes back from Windows cut into pieces of some 8,000 bytes. It is
  # one line of JSON, with no line break in it but the one that ends it.
  suppressWarnings(system2(pl_engine(), shQuote(file), stdout = drawn, stderr = said))
  out <- if (file.exists(drawn)) paste(readLines(drawn, warn = FALSE), collapse = "") else ""
  pages <- tryCatch(jsonlite::fromJSON(out, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(pages)) {
    why <- c(substr(out, 1L, 200L),
             if (file.exists(said)) utils::head(readLines(said, warn = FALSE), 5L))
    stop("the report's script failed: ", paste(why, collapse = " "))
  }
  pages
}

# What a part of the page reads as: its text, without the markup.
pl_text <- function(html) {
  x <- gsub("<[^>]+>", " ", html)
  for (entity in list(c("&nbsp;", " "), c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""),
                      c("&#39;", "'"), c("&amp;", "&"))) {
    x <- gsub(entity[[1L]], entity[[2L]], x, fixed = TRUE)
  }
  # A mark set apart from a word only by the markup between them belongs to it.
  gsub(" ([,;])", "\\1", trimws(gsub("[[:space:]]+", " ", x)))
}

skip_if_no_page <- function() {
  skip_if_not_installed("jsonlite")
  skip_if(!nzchar(pl_engine()), "no JavaScript engine to run the report's script with")
}

test_that("the report gives a count that was not taken as not known, and never as none", {
  skip_if_not_installed("readr")
  skip_if_no_page()
  # A conversion of a column that was read lazily reads it value by value,
  # which leaves it on file as far as its reader says. The audit does not
  # compare the two columns, and the report must not say that no value was
  # lost. The same goes for every other count that was not taken.
  script <- function(lazy) c(
    sprintf("d <- readr::read_csv(I('amount\\n10\\noops\\n20\\n'), col_types = 'c', lazy = %s)", lazy),
    "parsed <- suppressWarnings(dplyr::mutate(d, amount = as.numeric(amount)))"
  )
  audit <- pl_run(script("TRUE"), env = pl_env(), keys = list(d = "amount"))
  expect_length(audit$notes, 0L)
  read <- pl_named(audit, "d")
  step <- pl_named(audit, "parsed")
  expect_true(step$diag$modified[[1L]]$not_compared)
  pages <- pl_pages(audit, c(read$id, step$id))
  shown <- pl_text(pages$steps[[step$id]])
  expect_match(shown, "Became NA NA filled amount not compared: a column was not read", fixed = TRUE)
  expect_no_match(shown, "amount \u2013 0 0", fixed = TRUE)
  # The step that read the file: what is known so far, and what is not known.
  shown <- pl_text(pages$steps[[read$id]])
  expect_match(shown, "Missing cells not known", fixed = TRUE)
  expect_match(shown, "Repeated rows not counted: a column was not read", fixed = TRUE)
  expect_match(shown, "Declared key amount \u00b7 not checked: a column of the key was not read",
               fixed = TRUE)
  expect_match(shown, "Parsing problems none met yet \u00b7 read lazily", fixed = TRUE)
  expect_no_match(shown, "Parsing problems 0", fixed = TRUE)
  expect_match(pl_text(pages$boxes[[read$id]]), "Repeated rows not counted", fixed = TRUE)
  expect_match(pl_text(pages$tables), "d read_csv 3 1 not known", fixed = TRUE)
  # An area that could not look at everything gets no tick for finding nothing.
  overview <- pl_text(pages$overview)
  expect_match(overview, "Missing values 2 steps nothing flagged 1 column not read", fixed = TRUE)
  expect_match(overview, "nothing flagged 1 declared key not checked, 1 table not checked for repeated rows",
               fixed = TRUE)
  expect_match(overview, "1 changed column not compared, 1 file not parsed in full", fixed = TRUE)
  expect_match(overview, "Dropped rows 0 row-removing steps \u2713 nothing flagged", fixed = TRUE)
  expect_identical(audit$partial[c("missing", "values")],
                   list(missing = "1 column not read", values = "1 column not read"))
  gaps <- vapply(audit$coverage, function(g) g$kind %||% "", character(1L))
  expect_true(all(c("unread", "unread_changes", "unread_rows", "unread_keys") %in% gaps))

  # Read eagerly, every count is taken and shown, and every area is ticked or
  # flagged as it always was.
  eager <- pl_run(script("FALSE"), env = pl_env(), keys = list(d = "amount"))
  read <- pl_named(eager, "d")
  step <- pl_named(eager, "parsed")
  pages <- pl_pages(eager, c(read$id, step$id))
  expect_match(pl_text(pages$steps[[step$id]]), "Became NA NA filled amount \u2013 1 0", fixed = TRUE)
  shown <- pl_text(pages$steps[[read$id]])
  expect_match(shown, "Missing cells 0", fixed = TRUE)
  expect_match(shown, "Repeated rows none", fixed = TRUE)
  expect_match(shown, "Parsing problems 0", fixed = TRUE)
  expect_match(shown, "Declared key amount \u00b7 \u2713 identifies every row", fixed = TRUE)
  expect_match(pl_text(pages$tables), "d read_csv 3 1 0", fixed = TRUE)
  expect_match(pl_text(pages$overview), "Values and categories 1 text, 1 numeric, 0 date columns \u2713 nothing flagged",
               fixed = TRUE)
  expect_length(eager$partial, 0L)
  expect_true("coercion_na" %in% pl_codes(eager))

  # A column that is not a plain vector has no cells to compare: no count, and
  # not a count of none.
  nested <- pl_run(c(
    "x <- data.frame(id = 1:3)",
    "x$l <- list(1, NA, 3)",
    "y <- dplyr::mutate(x, l = lapply(l, function(v) v))"
  ), env = pl_env())
  step <- pl_named(nested, "y")
  expect_identical(step$diag$modified, list(list(column = "l")))
  expect_match(pl_text(pl_pages(nested, step$id)$steps[[step$id]]),
               "Became NA NA filled l \u2013 \u2013 \u2013", fixed = TRUE)
})

test_that("a comparison with an earlier run tells what was not checked from what did not change", {
  skip_if_not_installed("readr")
  # sum() reads a lazily read column value by value, which leaves it on file
  # as far as its reader says: its missing values are not counted in either
  # run. That is not a missing rate that stayed the same.
  run <- function(values, lazy, baseline = NULL) {
    pl_run(c(
      sprintf("accounts <- readr::read_csv(I('balance,kind\\n%s'), col_types = 'dc', lazy = %s)",
              values, lazy),
      "total <- sum(accounts$balance, na.rm = TRUE)",
      "kinds <- sort(unique(accounts$kind))"
    ), env = pl_env(), baseline = baseline)
  }
  full <- "12,a\\n23,b\\n"
  gone <- "NA,a\\nNA,c\\n"
  before <- run(full, "TRUE")
  after <- run(gone, "TRUE", before)
  expect_length(after$notes, 0L)
  cmp <- after$drift$tables[[1L]]
  expect_identical(cmp$missing, list())
  expect_identical(cmp$categories, list())
  expect_identical(cmp$n_common, 2L)
  expect_identical(cmp$unchecked, list(
    list(column = "balance", what = "missing", why = "not read in either run"),
    list(column = "kind", what = c("categories", "missing"), why = "not read in either run")
  ))
  expect_false("missing_rate_changed" %in% pl_codes(after))
  gap <- Filter(function(g) identical(g$kind, "unread_drift"), after$coverage)
  expect_length(gap, 1L)
  expect_match(gap[[1L]]$text, "2 columns were not compared with the earlier run", fixed = TRUE)
  expect_identical(unname(gap[[1L]]$items), "`accounts`: `balance`, `kind` (not read in either run)")
  expect_identical(after$partial$drift, "2 columns not compared")

  # Read eagerly in both runs, everything is compared, as it always was.
  eager_before <- run(full, "FALSE")
  eager_after <- run(gone, "FALSE", eager_before)
  cmp <- eager_after$drift$tables[[1L]]
  expect_identical(cmp$unchecked, list())
  expect_identical(cmp$missing, list(list(column = "balance", from = 0, to = 1)))
  expect_identical(cmp$categories[[1L]][c("column", "appeared", "vanished")],
                   list(column = "kind", appeared = "c", vanished = "b"))
  expect_true(all(c("missing_rate_changed", "new_categories") %in% pl_codes(eager_after)))
  expect_null(eager_after$partial$drift)
  expect_false("unread_drift" %in% vapply(eager_after$coverage, function(g) g$kind %||% "", character(1L)))
  same <- run(full, "FALSE", eager_before)
  expect_identical(same$drift$tables[[1L]]$unchecked, list())

  # Read in one of the two runs only: said of the run that did not.
  now <- run(gone, "TRUE", eager_before)$drift$tables[[1L]]$unchecked
  expect_identical(vapply(now, `[[`, character(1L), "why"), rep("not read in this run", 2L))
  then <- run(gone, "FALSE", before)$drift$tables[[1L]]$unchecked
  expect_identical(vapply(then, `[[`, character(1L), "why"), rep("not read in the earlier run", 2L))

  # A finding one run has and the other lacks is gone, or new, only if the run
  # that lacks it looked. Here the same data is read eagerly in one run and
  # lazily in the other: the column that is entirely missing is found in the
  # one, and was not read in the other.
  found <- run(gone, "FALSE")
  expect_true("all_missing" %in% pl_codes(found))
  unseen <- run(gone, "TRUE", found)
  expect_false("all_missing" %in% pl_codes(unseen))
  expect_identical(unseen$drift$resolved, list())
  expect_identical(vapply(unseen$drift$unconfirmed, `[[`, character(1L), "title"),
                   "`balance` is entirely missing")
  expect_match(unseen$partial$drift, "1 earlier finding not checked", fixed = TRUE)
  left <- Filter(function(g) identical(g$kind, "unread_findings"), unseen$coverage)
  expect_length(left, 1L)
  expect_identical(unname(left[[1L]]$items), "`accounts`: `balance` is entirely missing")
  seen <- pl_flag(run(gone, "FALSE", unseen), "all_missing")
  expect_false(seen$new)
  expect_true(seen$unchecked)
  # Both runs looked: gone is gone, and new is new.
  fixed <- run(full, "FALSE", found)
  expect_identical(vapply(fixed$drift$resolved, `[[`, character(1L), "title"),
                   "`balance` is entirely missing")
  expect_identical(fixed$drift$unconfirmed, list())
  broken <- pl_flag(run(gone, "FALSE", eager_before), "all_missing")
  expect_true(broken$new)
  expect_null(broken$unchecked)

  # What the page says of each.
  skip_if_no_page()
  expect_match(pl_text(pl_pages(unseen)$overview),
               "1 finding from the earlier run could not be looked for in this run: what it is about was not read",
               fixed = TRUE)
  expect_no_match(pl_text(pl_pages(unseen)$overview), "no longer appear", fixed = TRUE)
  expect_match(pl_text(pl_pages(fixed)$overview), "1 finding from the earlier run no longer appears",
               fixed = TRUE)
  shown <- pl_text(pl_pages(after)$overview)
  expect_match(shown, paste0("accounts 2 2 same others same; not checked: kind (not read in either run) ",
                             "not checked: balance (not read in either run), kind (not read in either run)"),
               fixed = TRUE)
  expect_no_match(shown, "same rows, columns, categories and missing rates", fixed = TRUE)
  expect_match(shown, "nothing flagged 2 columns not compared", fixed = TRUE)
  shown <- pl_text(pl_pages(eager_after)$overview)
  expect_match(shown, "accounts 2 2 same kind +1 \u22121 balance 0.0% \u2192 100.0%", fixed = TRUE)
  expect_match(pl_text(pl_pages(same)$overview),
               "1 other table state compared: same rows, columns, categories and missing rates.",
               fixed = TRUE)
  # One column compared and one not: "same" is said of the one that was.
  mixed <- run(full, "TRUE", before)
  expect_identical(vapply(mixed$drift$tables[[1L]]$unchecked, `[[`, character(1L), "column"),
                   c("balance", "kind"))
})

test_that("rows that were not compared are not said to differ", {
  skip_if_not_installed("readr")
  # distinct() with `.keep_all = TRUE` keeps the first row of each key. Whether
  # the rows it drops differ from the one it keeps takes every value of every
  # column, and is not worked out while one is left unread.
  script <- function(lazy) c(
    sprintf("d <- readr::read_csv(I('g,v\\na,1\\na,2\\nb,3\\n'), col_types = 'cd', lazy = %s)", lazy),
    "one <- dplyr::distinct(d, g, .keep_all = TRUE)"
  )
  eager <- pl_flag(pl_run(script("FALSE"), env = pl_env()), "distinct_arbitrary")
  expect_identical(eager$title,
                   "distinct by g dropped 1 row that differs from the one it kept, chosen by position")
  expect_no_match(eager$detail, "not checked", fixed = TRUE)
  audit <- pl_run(script("TRUE"), env = pl_env())
  expect_length(audit$notes, 0L)
  expect_identical(pl_column(audit, "d", "v")$kind, "unread")
  lazy <- pl_flag(audit, "distinct_arbitrary")
  expect_identical(lazy$severity, "medium")
  expect_identical(lazy$title, "distinct by g dropped 1 row, chosen by position")
  expect_match(lazy$detail, "was not checked: a column of the table was left unread", fixed = TRUE)
  expect_null(pl_named(audit, "one")$diag$conflicting)
  expect_match(audit$partial$keys, "1 distinct() not checked for rows that differ", fixed = TRUE)
})
