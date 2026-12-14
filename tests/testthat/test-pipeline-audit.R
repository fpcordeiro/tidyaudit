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
