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

test_that("a step is not linked to a table that is gone and whose place it took", {
  # Two steps that return a table which is in the same place.
  audit <- pl_run(c(
    "collect.held <- function(x, ...) x$table",
    "held <- structure(list(table = data.frame(id = 1:3)), class = 'held')",
    "x <- dplyr::collect(held)", "rm(x)", "y <- dplyr::collect(held)",
    "k <- dplyr::filter(y, id > 1)"))
  expect_identical(pl_named(audit, "k")$parents, pl_named(audit, "y")$id)
  # R gives the place of a table that is gone to another one when it needs one.
  turn <- function(i) c(
    "d <- data.frame(id = c(1, 2, 3), v = c(5, 6, 7))", "d <- dplyr::filter(d, id > 0)",
    "gc()", "d <- dplyr::arrange(d, id)", "d <- dplyr::slice_head(d, n = 9)"
  )
  audit <- pl_run(unlist(lapply(1:20, turn)))
  ops <- vapply(audit$nodes, function(n) n$op, "")
  given <- vapply(audit$nodes[ops %in% c("arrange", "slice_head")], function(n) n$parents, "")
  before <- match(names(given), names(audit$nodes)) - 1L
  expect_length(given, 40L)
  expect_identical(unname(given), names(audit$nodes)[before])
  # One that returns what it was given does not take its place.
  audit <- pl_run(c("d <- data.frame(id = 1:3)", "e <- dplyr::ungroup(d)",
                    "k <- dplyr::filter(d, id > 1)"))
  expect_identical(pl_named(audit, "k")$parents, pl_named(audit, "d")$id)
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

# What audit_on() sets up under Rscript, without the session it would close.
pl_as_rscript <- function() {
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

test_that("the way a session ends decides whether a script under Rscript failed", {
  on.exit(pl_end(), add = TRUE)
  begin <- pl_as_rscript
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
  # One that a handler took does not.
  expect_false(verdict(own_last = TRUE, message = "new words", handled = TRUE)$failed)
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
  # R reads a status that is not a number as 0, and the first value of one that
  # has more.
  expect_equal(tidyaudit:::.pl_exit_status(list(status = "x")), 0L)
  expect_equal(tidyaudit:::.pl_exit_status(list(status = 2)), 2L)
  expect_equal(tidyaudit:::.pl_exit_status(list(status = c(3, NA))), 3L)
  expect_equal(tidyaudit:::.pl_exit_status(list(status = list(3))), 0L)
  expect_equal(tidyaudit:::.pl_exit_status(list(status = NULL)), 0L)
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

test_that("base's source() is known by what it is, whatever it is called", {
  outer <- tidyaudit:::.pl_source_frame()
  file <- pl_script("frame <- tidyaudit:::.pl_source_frame()")
  on.exit(unlink(file), add = TRUE)
  found <- function(run) {
    env <- new.env()
    run(file, local = env)
    !identical(env$frame, outer)
  }
  # Called by a name, from a list, and as it is.
  ways <- list(
    named = function(fn, ...) {
      source <- fn
      source(...)
    },
    listed = function(fn, ...) {
      tools <- list(source = fn)
      tools$source(...)
    },
    given = function(fn, ...) do.call(fn, list(...))
  )
  # A copy with a line of its own is not base's. A function that calls base's
  # is not either, and base's is the one that runs the file.
  copy <- base::source
  body(copy) <- call("{", quote(NULL), body(copy))
  own <- function(...) base::source(...)
  for (way in names(ways)) {
    run <- function(fn) function(...) ways[[way]](fn, ...)
    expect_true(found(run(base::source)), label = way)
    expect_true(found(run(own)), label = way)
    expect_false(found(run(copy)), label = way)
  }
})

test_that("an audit ends with the file it was started in when that file has a source() of its own", {
  on.exit(pl_end(), add = TRUE)
  file <- pl_script(c(
    "tidyaudit::audit_on(open = FALSE, quiet = TRUE)",
    "x <- data.frame(id = 1:3)", "y <- dplyr::filter(x, id > 1)"
  ))
  own <- pl_script(c("source <- function(f, ...) base::source(f, ...)", readLines(file)))
  on.exit(unlink(c(file, own)), add = TRUE)
  for (path in c(file, own)) {
    # What the file defines is there for the call that runs it.
    (function() source(path, local = TRUE))()
    expect_true(pl_clean())
    audit <- audit_last()
    expect_identical(audit$name, basename(path))
    expect_identical(unname(vapply(audit$nodes, `[[`, "", "op")), c("data.frame", "filter"))
    expect_false(audit$failed)
  }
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

  # One in a script that reaches its end, with an error that it handles.
  fine <- pl_rscript(c(
    ".Last <- function() tryCatch(stop('no lock file'), error = function(e) NULL)",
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
  # about values it could not parse then, once, to whoever reads first. The
  # audit reads nothing that is not in memory, so it is never that reader.
  # Should it be all the same (here its look at a column is made to raise the
  # warning), the warning is not one of the audit's own: it is let through,
  # and the audit notes that it read what it should not have.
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
  # It is not kept from the script. It travels on from where it is raised, as
  # it did before the audit kept its own warnings to itself, so the handler
  # leaves through the record of that call. The audit is none the worse for
  # it: the next call is recorded. What it notes is its own fault, once.
  read_too_much <- tidyaudit:::.pl_read_too_much
  expect_identical(got$audit$notes, read_too_much)
  filters <- Filter(function(n) identical(n$op, "filter"), got$audit$nodes)
  expect_gte(length(filters), 1L)
  expect_equal(filters[[length(filters)]]$diag$n_out, 1L)

  # With nothing set up to hear it, it is a warning of the statement, as it
  # would be without the audit.
  lines <- "kept <- nrow(dplyr::filter(d, v > 12))"
  got <- run()
  expect_identical(got$raised, "One or more parsing issues")
  expect_identical(got$kept, 1L)
  expect_identical(unname(got$audit$statements)[[1L]]$warnings, "One or more parsing issues")
  expect_identical(got$audit$notes, read_too_much)
  # Read first when a statement is gone over at its end, it reaches whoever
  # runs the script.
  lines <- c("e <- d[1:2, , drop = FALSE]", "n <- nrow(e)")
  got <- run()
  expect_identical(got$raised, "One or more parsing issues")
  expect_identical(got$audit$notes, read_too_much)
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
  expect_identical(node$n_na, 2)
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

test_that("an audit ended by its script leaves nothing behind when its last look is cut short", {
  # A reader's warning (see the test of one above) is raised while the audit
  # goes over the last statement, in a session that turns warnings into
  # errors. What stops there is the audit's look at a column, not the script:
  # the audit ends, with the table on record.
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
  expect_identical(out, 3L)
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


# -- Data the audit has not been given to read --------------------------------
#
# A reader that parses lazily (readr with `lazy = TRUE`, vroom) hands back
# columns whose values do not exist until something asks for one, and gives
# its warning about what it cannot parse then, once. arrow puts off converting
# its columns in the same way. Reading is the script's business. The audit
# reads a value only when it is in memory, and says of everything else that
# it was not examined.

# TRUE for what stands where a value was not taken.
pl_ne <- function(x) inherits(x, "pl_unexamined")

# The profile the audit holds of one column of the table that goes by `table`.
pl_column <- function(audit, table, column, version = NULL) {
  node <- pl_named(audit, table, version)
  audit$columns[[node$cols[[match(column, node$col_names)]]]]
}

# A file of 100 rows read lazily. `id` parses everywhere, `amt` is missing in
# two rows, the first value of `bad` does not parse, and each `txt` occurs
# twice.
pl_lazy_wide <- function(lazy = TRUE) {
  paste0(
    "readr::read_csv(I(paste0('id,amt,bad,txt\\n', paste(1:100, c(NA, NA, 3:100), ",
    "c('oops', 2:100), sprintf('t%d', rep(1:50, 2)), sep = ',', collapse = '\\n'), '\\n')), ",
    "col_types = 'dddc', lazy = ", lazy, ")"
  )
}
pl_lazy_two <- "readr::read_csv(I('good,bad\\n12,4\\n23,oops\\n'), col_types = 'dd', lazy = TRUE)"
pl_lazy_one <- "readr::read_csv(I('v\\n12\\nbad\\n23\\n'), col_types = 'd', lazy = TRUE)"

# Run a script plain ("plain"), under audit_pipeline() ("pipeline"), or between
# audit_on() and audit_off() ("tagged"), in a session that turns warnings into
# errors. Returns whether it stopped and with what, what it left in `total`,
# and what the reader says of `d` afterwards: which columns are in memory.
pl_strict_run <- function(lines, how, ..., before = NULL, warn = 2) {
  env <- pl_env()
  lines <- c(lines, "state <- if (exists('d')) utils::capture.output(vroom::vroom_str(d)) else NULL")
  if (identical(how, "tagged")) {
    lines <- c("tidyaudit::audit_on(open = FALSE, quiet = TRUE)", lines, "tidyaudit::audit_off()")
  }
  path <- pl_script(lines)
  old <- options(warn = warn)
  on.exit({
    options(old)
    unlink(path)
    pl_end()
  }, add = TRUE)
  if (length(before)) eval(parse(text = before), env)
  heard <- character()
  failed <- tryCatch(withCallingHandlers({
    if (identical(how, "pipeline")) {
      audit_pipeline(path, env = env, open = FALSE, quiet = TRUE, ...)
    } else {
      source(path, local = env)
    }
    NULL
  }, warning = function(w) {
    heard <<- c(heard, class(w)[[1L]])
    if (warn < 2) invokeRestart("muffleWarning")
  }), error = function(e) conditionMessage(e))
  list(failed = failed, total = env$total, state = env$state, heard = heard,
       audit = if (identical(how, "plain")) NULL else audit_last())
}

# Every case under both ways of auditing, against its plain run.
expect_as_plain <- function(cases, ..., before = NULL, warn = 2) {
  for (name in names(cases)) {
    plain <- pl_strict_run(cases[[name]], "plain", before = before, warn = warn)
    for (how in c("pipeline", "tagged")) {
      label <- paste(name, how)
      got <- pl_strict_run(cases[[name]], how, ..., before = before, warn = warn)
      expect_identical(got$failed, plain$failed, label = label)
      expect_identical(got$total, plain$total, label = label)
      expect_identical(got$heard, plain$heard, label = label)
      # The audit read nothing the script did not: the same columns are in
      # memory, and the same are not.
      expect_identical(got$state, plain$state, label = label)
      expect_length(got$audit$notes, 0L)
      expect_true(pl_clean(), label = label)
    }
  }
  invisible(NULL)
}

test_that("an audited script reads what a plain one reads, and ends as it ends", {
  skip_if_not_installed("readr")
  skip_if_not_installed("vroom")
  wide <- pl_lazy_wide()
  cases <- list(
    # Only the column that parses is ever read.
    unused = sprintf("total <- sum(%s$good)", pl_lazy_two),
    # Read in one statement, used in another that is ready for the warning.
    later = c(sprintf("d <- %s", pl_lazy_one),
              "total <- tryCatch(sum(d$v, na.rm = TRUE), warning = function(w) 'rejected')"),
    # Read and used in one expression, with the warning silenced by the script.
    inline = sprintf("total <- suppressWarnings(sum(%s$v + 0, na.rm = TRUE))", pl_lazy_one),
    # Verbs that carry the unread column along, change it, or sit next to it.
    carried = c(
      sprintf("d <- %s", wide),
      "kept <- dplyr::filter(d, id > 50)",
      "over <- dplyr::mutate(d, bad = 0)",
      "twice <- dplyr::mutate(d, id = id * 2)",
      "first <- dplyr::distinct(d, txt, .keep_all = TRUE)",
      "sorted <- dplyr::arrange(d, id)",
      "joined <- dplyr::left_join(d, data.frame(id = 12, z = 1), by = 'id')",
      "picked <- dplyr::select(d, bad, id)",
      "alias <- d",
      "total <- c(nrow(kept), sum(over$bad), sum(twice$id), nrow(first), nrow(sorted), nrow(joined), ncol(picked))"
    ),
    # What R makes of such a column without reading it: text, and a copy put off.
    text = c(sprintf("d <- %s", wide),
             "result <- dplyr::mutate(d, bad = as.character(bad))",
             "total <- sum(result$id)"),
    wrapped = c(sprintf("d <- %s", wide),
                "d$bad <- structure(d$bad, unit = 'kg')",
                "kept <- dplyr::select(d, id, bad)",
                "total <- sum(d$id)"),
    # A join whose keys hold a missing value.
    join = c("d <- readr::read_csv(I('k\\n1\\nNA\\n'), col_types = 'd', lazy = TRUE)",
             "j <- dplyr::inner_join(d, d, by = 'k', na_matches = getOption('join_policy', 'never'))",
             "total <- nrow(j)"),
    # A conversion the script knows will lose a value.
    convert = c("d <- readr::read_csv(I('amount\\n10\\noops\\n20\\n'), col_types = 'c', lazy = TRUE)",
                "parsed <- suppressWarnings(dplyr::mutate(d, amount = as.numeric(amount)))",
                "total <- sum(parsed$amount, na.rm = TRUE)"),
    # A table that is read and never used.
    idle = c(sprintf("d <- %s", pl_lazy_one), "total <- nrow(d)"),
    # vroom reads lazily unless told otherwise.
    vroom = c("d <- vroom::vroom(I('good,bad\\n12,4\\n23,oops\\n'), col_types = 'dd')",
              "total <- sum(d$good)")
  )
  expect_as_plain(cases)
  expect_as_plain(cases[c("later", "inline", "convert")], warn = 1)
  expect_identical(pl_strict_run(cases$unused, "plain")$total, 35)
  expect_identical(pl_strict_run(cases$later, "plain")$total, "rejected")
})

test_that("a vector read lazily before the audit began is left alone wherever the script puts it", {
  skip_if_not_installed("readr")
  skip_if_not_installed("vroom")
  # The one value of `bad` does not parse. It is made before the audit starts,
  # so the audit meets it only inside what the script builds with it.
  before <- "bad <- readr::read_csv(I('v\\noops\\n'), col_types = 'd', lazy = TRUE)$v"
  cases <- list(
    # In a list column: the first deferred vector the run meets.
    listed = c("b <- data.frame(id = 1)", "b$payload <- list(bad)", "total <- nrow(b)"),
    # As the names of a table.
    named = c("b <- data.frame(id = 1)", "names(b) <- as.character(bad)", "total <- nrow(b)"),
    # In a table inside a table, and in a list inside a list.
    nested = c("b <- data.frame(id = 1)", "b$inner <- data.frame(v = 0)",
               "b$inner$deep <- list(list(bad))", "total <- ncol(b)"),
    # Kept in a variable the script never reads.
    kept = c("keep <- list(bad, 1)", "b <- data.frame(id = 1:3)",
             "b <- dplyr::mutate(b, twice = id * 2)", "total <- sum(b$twice)")
  )
  expect_as_plain(cases, before = before)
})

test_that("a table packed around an unread column is left alone", {
  skip_if_not_installed("readr")
  skip_if_not_installed("vroom")
  skip_if_not_installed("tidyr")
  expect_as_plain(list(
    pack = c(sprintf("d <- %s", pl_lazy_two), "result <- tidyr::pack(d, extra = bad)",
             "total <- sum(result$good)")
  ))
})

test_that("a column that is not in memory is recorded as not examined, and one that is, is examined", {
  skip_if_not_installed("readr")
  audit <- pl_run(c(
    sprintf("d <- %s", pl_lazy_wide()),
    "total <- sum(d$amt + 0, na.rm = TRUE)",
    "picked <- dplyr::select(d, id, amt)",
    "twice <- dplyr::mutate(d, id = id * 2)",
    "fresh <- data.frame(n = 1:100, code = as.character(1:100), v = sort(runif(100)))"
  ), keys = list(d = "bad"))
  expect_length(audit$notes, 0L)

  # Nothing of `d` was in memory when it was read: each column has its type
  # and the reason, and nothing else.
  for (column in c("id", "amt", "bad", "txt")) {
    p <- pl_column(audit, "d", column)
    expect_true(pl_ne(p), label = column)
    expect_identical(p$kind, "unexamined", label = column)
    expect_match(p$why, "not in memory", fixed = TRUE, label = column)
  }
  expect_identical(pl_column(audit, "d", "amt")$type, "numeric")
  expect_identical(pl_column(audit, "d", "txt")$type, "character")
  # What was not taken is no number: asking for it, or reckoning with it, stops.
  expect_error(pl_column(audit, "d", "amt")$n_na, "not examined")
  d <- pl_named(audit, "d")
  expect_true(pl_ne(d$n_na))
  expect_error(d$n_na + 1, "not examined")
  expect_error(d$n_na > 0, "not examined")
  expect_error(sum(d$n_na), "not examined")
  expect_match(format(d$n_na), "not examined", fixed = TRUE)
  # The reason names the columns that were left.
  expect_identical(d$n_na$why,
                   "`id`, `amt`, `bad`, `txt` were not in memory when the audit looked")
  # Rows and columns cost no read.
  expect_identical(c(d$nrow, d$ncol), c(100L, 4L))
  expect_identical(d$col_names, c("id", "amt", "bad", "txt"))
  # Neither repeated rows nor the declared key could be looked for.
  expect_true(pl_ne(d$dup_rows))
  expect_true(pl_ne(d$key$valid))
  expect_identical(d$key$columns, "bad")

  # `amt` was brought into memory by the sum. The step after it examines it,
  # and the step that read the file stays as it was recorded.
  amt <- pl_column(audit, "picked", "amt")
  expect_identical(amt[c("kind", "n_na")], list(kind = "num", n_na = 2L))
  expect_true(pl_ne(pl_column(audit, "d", "amt")))
  # A table is the sum of its columns only when every one of them was counted.
  picked <- pl_named(audit, "picked")
  expect_true(pl_ne(picked$n_na))
  expect_identical(picked$n_na$why, "`id` was not in memory when the audit looked")
  expect_true(pl_ne(pl_column(audit, "picked", "id")))
  # The very same vector under a new table is not a changed column, examined
  # or not, and no count of missing values is set against one not taken.
  expect_identical(picked$changes$modified, character())
  expect_length(picked$changes$nas, 0L)
  # A column the step made is in memory, and examined. One carried along is not.
  twice <- pl_named(audit, "twice")
  expect_identical(pl_column(audit, "twice", "id")$kind, "num")
  expect_identical(twice$changes$modified, "id")
  expect_true(pl_ne(pl_column(audit, "twice", "bad")))
  expect_true(pl_ne(pl_column(audit, "twice", "txt")))

  # R's own deferred forms are read as they always were.
  fresh <- pl_named(audit, "fresh")
  expect_identical(fresh$n_na, 0)
  expect_identical(pl_column(audit, "fresh", "n")$kind, "num")
  expect_identical(pl_column(audit, "fresh", "code")[c("kind", "n_distinct")],
                   list(kind = "chr", n_distinct = 100L))
  expect_identical(pl_column(audit, "fresh", "v")$kind, "num")
  expect_identical(fresh$dup_rows, 0L)
})

test_that("a table whose names are not in memory is recorded as there, and nothing of it is read", {
  skip_if_not_installed("readr")
  env <- pl_env()
  env$bad <- readr::read_csv(I("v\noops\n"), col_types = "d", lazy = TRUE)$v
  path <- pl_script(c("b <- data.frame(id = 1)", "names(b) <- as.character(bad)",
                      "b2 <- dplyr::mutate(data.frame(k = 1:3), z = k + 1)"))
  on.exit(unlink(path), add = TRUE)
  old <- options(warn = 2)
  on.exit(options(old), add = TRUE)
  audit <- audit_pipeline(path, env = env, open = FALSE, quiet = TRUE)
  expect_length(audit$notes, 0L)
  # `b` as it was first made is a step like any other. With names that are
  # not in memory it is a table the audit could not look at.
  expect_identical(pl_named(audit, "b")$col_names, "id")
  gap <- Filter(function(g) identical(g$kind, "unreadable"), audit$coverage)
  expect_length(gap, 1L)
  expect_match(gap[[1L]]$text, "names", fixed = TRUE)
  expect_true(any(grepl("`b`", gap[[1L]]$items, fixed = TRUE)))
  expect_true(any(grepl("1 column", gap[[1L]]$items, fixed = TRUE)))
  # The rest of the run is audited as ever.
  expect_identical(pl_named(audit, "b2")$n_na, 0)
})

test_that("what a step did is worked out only from columns that are in memory", {
  skip_if_not_installed("readr")
  wide <- pl_lazy_wide()
  audit <- pl_run(c(
    sprintf("d <- %s", wide),
    "first <- dplyr::distinct(d, txt, .keep_all = TRUE)",
    "other <- data.frame(id = c(1, 2, 999), z = 1:3)",
    "joined <- dplyr::left_join(other, d, by = 'id')",
    "cut <- dplyr::filter(d, !is.na(amt))",
    "text <- readr::read_csv(I('amount\\n10\\noops\\n20\\n'), col_types = 'c', lazy = TRUE)",
    "parsed <- suppressWarnings(dplyr::mutate(text, amount = as.numeric(amount)))",
    "sums <- dplyr::summarise(d, total = sum(amt, na.rm = TRUE))"
  ))
  expect_length(audit$notes, 0L)
  codes <- pl_codes(audit)

  # distinct() read `txt` and nothing else: whether the rows it dropped differ
  # from the ones it kept was not looked at, and nothing is said of it.
  first <- pl_named(audit, "first")
  expect_identical(first$diag$dropped, 50L)
  expect_true(pl_ne(first$diag$conflicting))
  # That rows were dropped by position is known and said. That they differ
  # from the ones kept is not.
  flag <- pl_flag(audit, "distinct_arbitrary")
  expect_identical(flag$node, first$id)
  expect_match(flag$title, "dropped 50 rows, chosen by position", fixed = TRUE)
  expect_false(grepl("differ", flag$title, fixed = TRUE))
  expect_match(flag$detail, "was not examined", fixed = TRUE)

  # The join brought its key into memory, so its matches are counted.
  joined <- pl_named(audit, "joined")
  expect_identical(joined$diag$n_only_x, 1L)
  expect_identical(pl_flag(audit, "join_unmatched")$node, joined$id)

  # The filter read `amt` value by value, which leaves it where it was. Its
  # condition is not worked out a second time on a column that is not in
  # memory, so nothing is said of rows lost to a missing condition.
  cut <- pl_named(audit, "cut")
  expect_identical(cut$diag$dropped, 2L)
  expect_null(cut$diag$na_dropped)
  expect_match(cut$diag$na_unchecked, "not in memory", fixed = TRUE)
  expect_false("filter_na" %in% codes)

  # A conversion reads the old column value by value, which leaves it where
  # it was. The two were not compared: no count of values lost, and no claim
  # that none were.
  parsed <- pl_named(audit, "parsed")
  changed <- parsed$diag$modified[[1L]]
  expect_identical(changed$column, "amount")
  expect_true(pl_ne(changed$na_new))
  expect_true(pl_ne(changed$na_filled))
  expect_true(pl_ne(changed$n_changed))
  expect_false("coercion_na" %in% codes)
  # That the type changed is known without reading a value.
  expect_identical(pl_flag(audit, "type_changed")$node, parsed$id)
  # The new column is in memory, and its missing value is counted.
  expect_identical(pl_column(audit, "parsed", "amount")$n_na, 1L)

  # sum() reads `amt` value by value too. How many missing values its
  # `na.rm = TRUE` skipped was not counted: no number, and no flag.
  sums <- pl_named(audit, "sums")
  expect_null(sums$diag$na_rm)
  expect_identical(sums$diag$rm_unexamined, "amt")
  expect_false("na_rm" %in% codes)

  # Every check that was not made is on record, with its table and columns.
  not_checked <- function(table, what) {
    Filter(function(u) identical(u$table, table) && grepl(what, u$what, fixed = TRUE),
           audit$unchecked)
  }
  expect_length(not_checked("first", "rows that differ"), 1L)
  expect_length(not_checked("parsed", "values changed or lost"), 1L)
  expect_identical(not_checked("parsed", "values changed or lost")[[1L]]$columns, "amount")
  expect_length(not_checked("d", "repeated rows"), 1L)
  expect_identical(not_checked("sums", "missing values skipped")[[1L]]$columns, "amt")
  cols <- not_checked("d", "values of the column")
  expect_setequal(unlist(lapply(cols, `[[`, "columns")), c("id", "amt", "bad", "txt"))
  expect_true(all(vapply(audit$unchecked, function(u) nzchar(u$why), logical(1L))))
})

test_that("a step examines a column the pipeline has brought into memory since its table was read", {
  skip_if_not_installed("readr")
  skip_if_not_installed("tidyr")
  audit <- pl_run(c(
    sprintf("d <- %s", pl_lazy_wide()),
    "total <- sum(d$amt + 0, na.rm = TRUE)",
    "sums <- dplyr::summarise(d, total = sum(amt, na.rm = TRUE))",
    "kept <- tidyr::drop_na(d, amt)",
    "cut <- dplyr::filter(d, amt > 50)",
    "picked <- dplyr::select(d, id, amt)"
  ))
  expect_length(audit$notes, 0L)
  # The arithmetic brought `amt` into memory. The table as it was read stays
  # as it was recorded.
  expect_true(pl_ne(pl_column(audit, "d", "amt")))

  # The steps that take the table in afterwards count what they need of it.
  sums <- pl_named(audit, "sums")
  expect_null(sums$diag$rm_unexamined)
  expect_identical(sums$diag$na_rm[[1L]][c("column", "n_na")], list(column = "amt", n_na = 2L))
  expect_identical(pl_flag(audit, "na_rm")$node, sums$id)
  cut <- pl_named(audit, "cut")
  expect_identical(cut$diag$na_dropped, 2L)
  expect_identical(cut$diag$na_columns, list(list(column = "amt", n_na = 2L)))
  expect_identical(pl_flag(audit, "filter_na")$node, cut$id)

  # Which columns held the missing values drop_na() went by is said of all
  # the columns or of none, and the others are still not in memory. `amt` is
  # not among the ones it names.
  kept <- pl_named(audit, "kept")
  expect_identical(kept$diag$dropped, 2L)
  expect_null(kept$diag$na_columns)
  expect_identical(kept$diag$na_unexamined, c("id", "bad", "txt"))

  # The column is examined once, whoever asks: a later table that carries it
  # on holds the profile the first step to ask took.
  expect_identical(pl_column(audit, "picked", "amt")$n_na, 2L)
  examined <- Filter(function(p) identical(p$kind, "num") && identical(p$n_na, 2L), audit$columns)
  expect_length(examined, 1L)
})

test_that("a join on keys that are not in memory says nothing of its matches", {
  skip_if_not_installed("readr")
  # merge() on a text key reads the keys value by value, which leaves them
  # where they were. One of the two rows of `x` finds no match.
  lines <- c(
    "x <- readr::read_csv(I('t,v\\na,1\\nb,2\\n'), col_types = 'cd', lazy = TRUE)",
    "y <- readr::read_csv(I('t,w\\na,1\\nzz,2\\n'), col_types = 'cd', lazy = TRUE)",
    "j <- merge(x, y, by = 't')"
  )
  audit <- pl_run(lines)
  expect_length(audit$notes, 0L)
  j <- pl_named(audit, "j")
  expect_identical(j$nrow, 1L)
  d <- j$diag
  expect_identical(d$unexamined, "t")
  expect_match(d$why, "not in memory", fixed = TRUE)
  expect_null(d$relation)
  expect_null(d$match_x)
  expect_null(d$n_only_x)
  expect_false(any(c("join_no_match", "join_rows_lost", "join_unmatched") %in% pl_codes(audit)))
  expect_true(any(vapply(audit$unchecked, function(u) {
    identical(u$table, "j") && identical(u$area, "joins") && identical(u$columns, "t")
  }, logical(1L))))
  expect_match(audit$unexamined$joins, "1 join", fixed = TRUE)
  # Read into memory, the same join is checked, and the lost row is found.
  eager <- pl_run(gsub("lazy = TRUE", "lazy = FALSE", lines, fixed = TRUE))
  expect_identical(pl_named(eager, "j")$diag$n_only_x, 1L)
  expect_null(eager$unexamined$joins)
})

test_that("how missing keys match is taken from the keys as they are in memory", {
  skip_if_not_installed("readr")
  # The reviewer's case: a lazy key of 1 and NA joined to itself, with how
  # missing keys match written as an expression. One row matches. The audit
  # may say that it could not tell, and may not say that every row matched.
  audit <- pl_run(c(
    "d <- readr::read_csv(I('k\\n1\\nNA\\n'), col_types = 'd', lazy = TRUE)",
    "j <- dplyr::inner_join(d, d, by = 'k', na_matches = getOption('join_policy', 'never'))"
  ))
  expect_length(audit$notes, 0L)
  j <- pl_named(audit, "j")
  expect_identical(j$nrow, 1L)
  expect_null(j$diag$match_x)
  expect_null(j$diag$relation)
  expect_true(nzchar(j$diag$why %||% ""))
})

test_that("a reader's parsing problems are exact for a file read into memory, and one-sided otherwise", {
  skip_if_not_installed("readr")
  skip_if_not_installed("vroom")
  one <- "readr::read_csv(I('v\\n12\\nbad\\n23\\n'), col_types = 'd', lazy = %s)"
  # Read into memory: the count is the count, as it always was.
  eager <- pl_run(sprintf("d <- suppressWarnings(%s)", sprintf(one, "FALSE")))
  expect_identical(pl_named(eager, "d")$diag$problems, 1L)
  expect_match(pl_flag(eager, "parse_problems")$title, "reported 1 parsing problem", fixed = TRUE)

  # Read lazily and used in the same expression: the reader has met one, and
  # may hold more in what nobody read.
  for (how in c("pipeline", "tagged")) {
    got <- pl_strict_run(
      sprintf("total <- suppressWarnings(sum(%s$v + 0, na.rm = TRUE))", sprintf(one, "TRUE")),
      how, warn = 1
    )
    flag <- pl_flag(got$audit, "parse_problems")
    expect_match(flag$title, "at least 1 parsing problem", fixed = TRUE, label = how)
    expect_identical(flag$severity, "high", label = how)
    read <- Filter(function(n) identical(n$class, "read"), got$audit$nodes)[[1L]]
    expect_true(pl_ne(read$diag$problems), label = how)
    expect_identical(read$diag$met_problems, 1L, label = how)
  }

  # Read lazily and never read: none met is not none, and is not said to be.
  idle <- pl_run(c(sprintf("d <- %s", sprintf(one, "TRUE")), "n <- nrow(d)"))
  expect_false("parse_problems" %in% pl_codes(idle))
  read <- pl_named(idle, "d")
  expect_true(pl_ne(read$diag$problems))
  expect_null(read$diag$met_problems)
  expect_true(any(vapply(idle$unchecked, function(u) {
    identical(u$table, "d") && grepl("parsing problems", u$what, fixed = TRUE)
  }, logical(1L))))

  # What a reader made of a column is set against the text of the file from
  # the column's type, without reading the column: an identifier with more
  # digits than a number holds, read as a number.
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("account,v", "12345678901234567890,1", "12345678901234567891,2"), path)
  long <- pl_run(sprintf("d <- readr::read_csv('%s', lazy = TRUE, show_col_types = FALSE)",
                         gsub("\\\\", "/", path)))
  expect_length(long$notes, 0L)
  expect_true(pl_ne(pl_column(long, "d", "account")))
  expect_identical(pl_column(long, "d", "account")$type, "numeric")
  expect_identical(pl_flag(long, "big_int")$columns, "account")
})

test_that("an area in which something was not examined is not given as checked", {
  skip_if_not_installed("readr")
  lazy <- pl_run(c(sprintf("d <- %s", pl_lazy_wide()),
                   "kept <- dplyr::filter(d, id > 50)"), keys = list(d = "id"))
  eager <- pl_run(c(sprintf("d <- suppressWarnings(%s)", pl_lazy_wide(FALSE)),
                    "kept <- dplyr::filter(d, id > 50)"), keys = list(d = "id"))
  expect_length(lazy$notes, 0L)
  # Read into memory, everything is examined and nothing is on record.
  expect_length(eager$unchecked, 0L)
  expect_length(eager$unexamined, 0L)
  expect_false(any(vapply(eager$coverage, function(g) identical(g$kind, "not_examined"),
                          logical(1L))))
  # Read lazily, each area says how much it did not look at.
  expect_true(all(c("keys", "missing", "types", "values") %in% names(lazy$unexamined)))
  expect_match(lazy$unexamined$missing, "not examined", fixed = TRUE)
  expect_match(lazy$unexamined$keys, "key", fixed = TRUE)
  # And coverage lists the tables and columns, and how to have them examined.
  gap <- Filter(function(g) identical(g$kind, "not_examined"), lazy$coverage)
  expect_length(gap, 1L)
  expect_match(gap[[1L]]$text, "lazy = FALSE", fixed = TRUE)
  expect_true(any(grepl("`d`", gap[[1L]]$items, fixed = TRUE)))
  expect_true(any(grepl("`bad`", gap[[1L]]$items, fixed = TRUE)))
  # The printed summary counts it among what could not be checked.
  printed <- capture.output(print(lazy), type = "message")
  expect_true(any(grepl("Not everything could be checked", printed, fixed = TRUE)))
  expect_true(any(grepl("checks were not made", printed, fixed = TRUE)))

  # A run that raises no flag is given no tick for it when checks were left
  # unmade, and is given one when none were.
  quiet <- function(lazy) {
    audit <- pl_run(sprintf("d <- readr::read_csv(I('v\\n1\\n2\\n'), col_types = 'd', lazy = %s)", lazy))
    expect_length(audit$flags, 0L)
    capture.output(print(audit), type = "message")
  }
  tick <- "^(v|\u2714) "
  expect_true(any(grepl("No flags raised in what was examined", quiet(TRUE), fixed = TRUE)))
  expect_false(any(grepl(tick, quiet(TRUE))))
  expect_true(any(grepl(paste0(tick, "No flags raised"), quiet(FALSE))))
  expect_false(any(grepl("in what was examined|not made", quiet(FALSE))))
})

test_that("a comparison with an earlier run says what it could not compare", {
  skip_if_not_installed("readr")
  run <- function(txt, baseline = NULL, lazy = TRUE, extra = NULL) {
    pl_run(c(
      sprintf("accounts <- readr::read_csv(I('%s'), col_types = 'dc', lazy = %s)", txt, lazy),
      "total <- sum(accounts$balance, na.rm = TRUE)", extra
    ), baseline = baseline)
  }
  full <- "balance,kind\\n12,n/a\\n23,b\\n"
  gone <- "balance,kind\\nNA,a\\nNA,b\\n"
  # Summing reads value by value: the column is not in memory in either run.
  before <- run(full)
  after <- run(gone, before)
  expect_length(after$notes, 0L)
  table <- Filter(function(t) identical(t$name, "accounts"), after$drift$tables)[[1L]]
  expect_length(table$missing, 0L)
  not_compared <- vapply(table$unchecked, `[[`, character(1L), "column")
  expect_setequal(not_compared, c("balance", "kind"))
  expect_match(table$unchecked[[1L]]$why, "either run", fixed = TRUE)
  expect_false("missing_rate_changed" %in% pl_codes(after))

  # Read into memory in both runs, the change is found, as it always was.
  before_all <- run(full, lazy = FALSE)
  after_all <- run(gone, before_all, lazy = FALSE)
  table <- Filter(function(t) identical(t$name, "accounts"), after_all$drift$tables)[[1L]]
  expect_identical(vapply(table$missing, `[[`, character(1L), "column"), "balance")
  expect_length(table$unchecked, 0L)

  # A finding of the earlier run about a column that is not in memory now was
  # not looked for: that is not the same as a finding that went away.
  expect_true("na_words" %in% pl_codes(before_all))
  later <- run(full, before_all)
  lost <- vapply(later$drift$unconfirmed, function(f) f$title, character(1L))
  expect_true(any(grepl("kind", lost, fixed = TRUE)))
  expect_false(any(grepl("kind", vapply(later$drift$resolved, function(f) f$title, character(1L)),
                         fixed = TRUE)))
  expect_match(later$unexamined$drift, "could not be looked for", fixed = TRUE)
  # And a finding now about a column the earlier run did not examine is not
  # new: it was not checked before.
  now <- run(full, before, lazy = FALSE)
  flag <- pl_flag(now, "na_words")
  expect_false(isTRUE(flag$new))
  expect_true(isTRUE(flag$not_checked_before))
})

test_that("should the audit read what it should not, the reader's warning still reaches the script", {
  skip_if_not_installed("readr")
  # With the gate saying that everything is in memory, the audit reads the
  # column, as it did before there was a gate. The warning that raises is the
  # script's: it is passed on, and the audit notes what it did.
  testthat::local_mocked_bindings(.pl_look = function(x, deep = TRUE) NULL,
                                  .pl_in_memory = function(x) TRUE, .package = "tidyaudit")
  got <- pl_strict_run(c(sprintf("d <- %s", pl_lazy_one), "total <- nrow(d)"), "pipeline", warn = 1)
  expect_identical(got$heard, "vroom_parse_issue")
  expect_true(any(grepl("read a value that was not in memory", got$audit$notes, fixed = TRUE)))
  expect_true(pl_clean())
})

test_that("a vector written into a call is shown only if it is in memory", {
  skip_if_not_installed("readr")
  old <- options(warn = 2)
  on.exit(options(old), add = TRUE)
  bad <- readr::read_csv(I("v\noops\n"), col_types = "d", lazy = TRUE)$v
  shown <- tidyaudit:::.pl_deparse(as.call(list(quote(f), bad, c(1, 2))))
  expect_identical(shown, "f(`<value>`, c(1, 2))")
  # Nor is a condition, or a path, worked out again from one that is not.
  expect_false(tidyaudit:::.pl_plain(bad))
  expect_true(tidyaudit:::.pl_plain(c(1, 2)))
  expect_identical(tidyaudit:::.pl_path_info(as.character(bad))$kind, "unread")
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

test_that("the page draws what an ordinary audit holds as it did", {
  skip_if_no_page()
  audit <- pl_run(c(
    "d <- data.frame(id = c(1, 2, 2, 4), v = c(1, NA, NA, 4))",
    "kept <- dplyr::filter(d, id > 1)"
  ), keys = list(d = "id"))
  d <- pl_named(audit, "d")
  kept <- pl_named(audit, "kept")
  pages <- pl_pages(audit, c(d$id, kept$id))
  step <- pl_text(pages$steps[[d$id]])
  expect_match(step, "Missing cells 2", fixed = TRUE)
  expect_match(step, "Repeated rows 1", fixed = TRUE)
  expect_match(pl_text(pages$steps[[kept$id]]), "Missing cells 2 unchanged", fixed = TRUE)
  whole <- paste(pl_text(pages$overview), pl_text(pages$tables), step)
  expect_false(grepl("not examined", whole, fixed = TRUE))
  expect_false(grepl("NaN|undefined|\\[object", whole))
})

test_that("the page gives what was not examined as that, and never as a number, none, same or a tick", {
  skip_if_not_installed("readr")
  skip_if_no_page()
  wide <- pl_lazy_wide()
  audit <- pl_run(c(
    sprintf("d <- %s", wide),
    "total <- sum(d$amt + 0, na.rm = TRUE)",
    "picked <- dplyr::select(d, id, amt)",
    "first <- dplyr::distinct(d, txt, .keep_all = TRUE)",
    "text <- readr::read_csv(I('amount\\n10\\noops\\n20\\n'), col_types = 'c', lazy = TRUE)",
    "parsed <- suppressWarnings(dplyr::mutate(text, amount = as.numeric(amount)))"
  ), keys = list(d = "id"))
  expect_length(audit$notes, 0L)
  ids <- vapply(c("d", "picked", "first", "parsed"), function(nm) pl_named(audit, nm)$id, "")
  pages <- pl_pages(audit, ids)
  step <- function(nm) pl_text(pages$steps[[ids[[nm]]]])
  box <- function(nm) pl_text(pages$boxes[[ids[[nm]]]])

  # The table that was read: no count of missing cells, of repeated rows, of
  # parsing problems, and no verdict on its key.
  expect_match(step("d"), "Missing cells not examined", fixed = TRUE)
  expect_match(box("d"), "Missing cells not examined", fixed = TRUE)
  expect_match(box("d"), "Repeated rows not examined", fixed = TRUE)
  expect_match(box("d"), "Declared key `?id`? . not examined", perl = TRUE)
  expect_false(grepl("identifies every row", box("d"), fixed = TRUE))
  expect_false(grepl("Repeated rows none", box("d"), fixed = TRUE))
  expect_match(step("d"), "Parsing problems not examined", fixed = TRUE)
  expect_false(grepl("Parsing problems 0", step("d"), fixed = TRUE))
  # Each of its columns says that it was not examined, and why.
  expect_match(step("d"), "not examined: not in memory", fixed = TRUE)

  # A later step: the column that is in memory by then has its count, the
  # table has none, and no change is reckoned from a count that was not taken.
  expect_match(step("picked"), "Missing cells not examined", fixed = TRUE)
  expect_false(grepl("from 0", step("picked"), fixed = TRUE))
  expect_false(grepl("Missing cells (not examined )?(unchanged|[0-9])", step("picked")))
  expect_match(step("picked"), "amt numeric 2 (2%)", fixed = TRUE)

  # A conversion that was not compared has no counts, where zeros stood.
  expect_match(step("parsed"), "amount not examined", fixed = TRUE)
  expect_false(grepl("amount [0-9\u2013] 0 0", step("parsed")))
  # distinct(): the rows were not compared.
  expect_match(step("first"), "not examined", fixed = TRUE)

  # The list of tables gives no count either.
  tables <- pl_text(pages$tables)
  expect_match(tables, "not examined", fixed = TRUE)
  # No area with something left unexamined has a tick, and each says so.
  overview <- pages$overview
  area <- function(title) {
    cards <- strsplit(overview, "<button class=\"card area", fixed = TRUE)[[1L]]
    pl_text(cards[grepl(paste0(">", title, "<"), cards, fixed = TRUE)][[1L]])
  }
  for (title in c("Keys and duplicates", "Missing values", "Types and parsing",
                  "Values and categories")) {
    expect_false(grepl("\u2713", area(title), fixed = TRUE), label = title)
    expect_match(area(title), "not examined", fixed = TRUE, label = title)
  }
  # An area nothing was left out of keeps its tick.
  expect_match(area("Reproducibility"), "\u2713", fixed = TRUE)

  # What leaves the pipeline: checks were left unmade upstream of each of
  # these tables, so none of them is said to have no finding upstream.
  left <- vapply(audit$outputs, function(o) o$unchecked, integer(1L))
  expect_true(all(left > 0L))
  outputs <- strsplit(pl_text(overview), "What leaves the pipeline", fixed = TRUE)[[1L]][[2L]]
  outputs <- sub("What the audit could not see.*", "", outputs)
  expect_match(outputs, "none in what was examined . [0-9]+ checks? not made")
  expect_false(grepl("none(?! in what was examined)", outputs, perl = TRUE))

  whole <- paste(c(pl_text(overview), tables, vapply(names(ids), step, ""),
                   vapply(names(ids), box, "")), collapse = " ")
  expect_false(grepl("NaN|undefined|\\[object", whole))
})

test_that("the page tells a column that was not compared with an earlier run from one that is the same", {
  skip_if_not_installed("readr")
  skip_if_no_page()
  run <- function(txt, baseline = NULL, lazy = TRUE) {
    pl_run(c(
      sprintf("accounts <- readr::read_csv(I('%s'), col_types = 'dc', lazy = %s)", txt, lazy),
      "total <- sum(accounts$balance, na.rm = TRUE)"
    ), baseline = baseline)
  }
  before <- run("balance,kind\\n12,n/a\\n23,b\\n")
  after <- run("balance,kind\\nNA,a\\nNA,b\\n", before)
  overview <- pl_text(pl_pages(after)$overview)
  expect_match(overview, "not compared", fixed = TRUE)
  expect_false(grepl("same rows, columns, categories and missing rates", overview, fixed = TRUE))
  # An earlier finding that could not be looked for is not one that went away.
  eager <- run("balance,kind\\n12,n/a\\n23,b\\n", lazy = FALSE)
  later <- run("balance,kind\\n12,n/a\\n23,b\\n", eager)
  overview <- pl_text(pl_pages(later)$overview)
  expect_match(overview, "could not be looked for", fixed = TRUE)
  expect_false(grepl("no longer appear", overview, fixed = TRUE))
})

test_that("columns arrow has not converted yet are left as they are", {
  skip_if_not_installed("arrow")
  env <- pl_env()
  # Fetched by name: arrow is not among the packages the tests declare.
  arrow_table <- getExportedValue("arrow", "arrow_table")
  env$source <- arrow_table(a = c(1.5, NA, 3), b = c("x", "y", NA), i = 1:3)
  path <- pl_script(c("d <- as.data.frame(source)", "kept <- dplyr::select(d, a, i)",
                      "used <- dplyr::filter(d, i > 1)"))
  on.exit(unlink(path), add = TRUE)
  audit <- suppressWarnings(audit_pipeline(path, env = env, open = FALSE, quiet = TRUE))
  expect_length(audit$notes, 0L)
  expect_true(pl_ne(pl_column(audit, "d", "a")))
  expect_true(pl_ne(pl_column(audit, "d", "b")))
  expect_identical(pl_column(audit, "d", "i")$kind, "num")
  # The audit converted nothing: what was put off still is.
  expect_identical(tidyaudit:::.pl_look(env$d)$ok, c(FALSE, FALSE, TRUE))
  # What a step made new is in memory, and examined.
  expect_identical(pl_column(audit, "used", "a")$n_na, 1L)
})


# -- When a session closes with columns that were not read ---------------------
#
# An audit that is still running when its session closes is finished by a
# function R runs on the way out, after the ones by which packages let go of
# what they made during the audit. A column of arrow asked for its data after
# that takes the process down, and with it the exit status of the script.

test_that("a session with arrow's columns about closes as it does without the audit", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  if (!is.null(asNamespace("tidyaudit")$.__DEVTOOLS__)) skip_if_not_installed("pkgload")
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  file <- file.path(dir, "d.parquet")
  getExportedValue("arrow", "write_parquet")(
    data.frame(id = 1:3, v = c(10, NA, 3), s = c("a", NA, "b"), code = c(3L, NA, 1L)), file
  )
  read <- sprintf("arrow::read_parquet('%s')", file)
  # The script's own code can run after arrow let go of its columns, with the
  # audit still on: withr::defer() in a script leaves it to a finalizer.
  later <- function(code) {
    c(sprintf("invisible(reg.finalizer(globalenv(), function(e) %s, onexit = TRUE))", code),
      sprintf("d <- %s", read))
  }
  cases <- list(
    ended = later("tidyaudit::audit_off()"),
    verb = later("print(ncol(dplyr::select(d, id)))"),
    stopped = c(sprintf("d <- %s", read), "r <- dplyr::filter(d, id > 1)", "stop('no such month')"),
    left = c(sprintf("d <- %s", read), "quit(status = 5)"),
    status = c(sprintf("code <- %s$code", read), "r <- data.frame(id = 1:3)", "quit(status = code)"),
    # Tables made and read in the statement that ends the session.
    inside = c("{", sprintf("  z <- dplyr::filter(%s, id > 1)", read), sprintf("  w <- %s", read),
               "  total <- sum(w$v, na.rm = TRUE)", "  quit(status = 4)", "}")
  )
  left <- c(ended = 0L, verb = 0L, stopped = 1L, left = 5L, status = 3L, inside = 4L)
  steps <- list(ended = "read_parquet", verb = c("read_parquet", "select"),
                stopped = c("read_parquet", "filter"), left = "read_parquet",
                status = c("read_parquet", "data.frame"),
                inside = c("read_parquet", "filter", "read_parquet"))
  for (name in names(cases)) {
    kept <- file.path(dir, paste0(name, ".rds"))
    got <- pl_rscript(c(
      "hold <- new.env()",
      sprintf("invisible(reg.finalizer(hold, function(e) saveRDS(tidyaudit::audit_last(), '%s'), TRUE))",
              kept),
      "tidyaudit::audit_on(quiet = TRUE)", cases[[name]]
    ))
    expect_identical(got$status, left[[name]], label = name)
    expect_true(file.exists(kept), label = name)
    audit <- readRDS(kept)
    expect_length(audit$notes, 0L)
    expect_identical(unname(vapply(audit$nodes, `[[`, "", "op")), steps[[name]], label = name)
    # What was given as the status was gone by then, and is not guessed.
    expect_identical(audit$failed, !name %in% c("ended", "verb", "status"), label = name)
    expect_identical(audit$exit_unread, name == "status", label = name)
  }
})

# The last line of every case: the one value of `bad` does not parse, and the
# script is ready for the warning that says so. An audit that read `bad`
# first has taken the warning, and the script gets a missing value instead.
pl_reject <- "total <- tryCatch(sum(bad), warning = function(w) 'rejected')"
pl_bad <- "bad <- readr::read_csv(I('v\\noops\\n'), col_types = 'd', lazy = TRUE)$v"

test_that("a run left with a status that was not in memory is not said to have ended well", {
  skip_if_not_installed("readr")
  skip_if_not_installed("vroom")
  on.exit(pl_end(), add = TRUE)
  bad <- eval(parse(text = pl_bad))
  leave <- function(status) {
    s <- pl_as_rscript()
    tidyaudit:::.pl_quitting(list(status = status, runLast = TRUE))
    tidyaudit:::.pl_last()
    tidyaudit:::.pl_session_exit(s)
    audit_last()
  }
  kinds <- function(audit) vapply(audit$coverage, `[[`, character(1L), "kind")
  audit <- leave(bad)
  expect_true(pl_clean())
  expect_false(tidyaudit:::.pl_in_memory(bad))
  # Neither failed nor fine: what is not known is listed as that.
  expect_false(audit$failed)
  expect_true(audit$exit_unread)
  expect_true("exit_status" %in% kinds(audit))
  said <- capture.output(print(audit), type = "message")
  expect_true(any(grepl("Not everything could be checked", said, fixed = TRUE)))
  for (status in list(0, 3)) {
    audit <- leave(status)
    expect_false(audit$exit_unread)
    expect_false("exit_status" %in% kinds(audit))
    expect_identical(audit$failed, status != 0)
  }
  # An error that nothing handled is one, whatever the status says.
  s <- pl_as_rscript()
  s$watch_errors <- TRUE
  tidyaudit:::.pl_on_error(simpleError("no such month"))
  tidyaudit:::.pl_quitting(list(status = bad, runLast = TRUE))
  tidyaudit:::.pl_session_exit(s)
  expect_true(audit_last()$failed)
  expect_false(audit_last()$exit_unread)
  # The same when the script ends its audit itself, in `.Last()` say.
  s <- pl_as_rscript()
  tidyaudit:::.pl_quitting(list(status = bad, runLast = TRUE))
  audit <- audit_off()
  expect_false(audit$failed)
  expect_true(audit$exit_unread)
})

test_that("a .Last() that the script attached runs, whatever it holds", {
  skip_if_not_installed("readr")
  skip_if_not_installed("vroom")
  ran <- 0L
  near <- list(.Last = function(with) ran <<- ran + 1L)
  formals(near$.Last)$with <- eval(parse(text = pl_bad))
  attach(near, name = "pl_near", warn.conflicts = FALSE)
  on.exit({
    pl_end()
    detach("pl_near")
  }, add = TRUE)
  s <- pl_as_rscript()
  tidyaudit:::.pl_last()
  expect_identical(ran, 1L)
  expect_true(s$clean_exit)
  # Where it only has to be told from others, such a function is none.
  expect_true(tidyaudit:::.pl_is_missing(tidyaudit:::.pl_find_fn(".Last", as.environment("pl_near"))))
})


# -- What a review of the gate found ------------------------------------------
#
# The gate walked lists and attributes, and took everything else for readable.
# What the audit took from a variable or an argument was read wherever its
# use forgot to ask. And a check that was not made for a reason nobody had
# thought of left no record, so that its finding read as one that went away.

test_that("a deferred vector kept in code that a column or a table carries is left alone", {
  skip_if_not_installed("readr")
  skip_if_not_installed("vroom")
  step <- "more <- dplyr::mutate(b, j = 2)"
  cases <- list(
    # The reviewer's case: a call, kept as an attribute of an ordinary column.
    call = c("b <- data.frame(i = 1)", "b$x <- structure(1, note = call('f', bad))", step),
    formula = c("m <- y ~ x", "m[[3L]] <- bad", "b <- data.frame(i = 1)",
                "b$x <- structure(1, model = m)", step),
    default = c("f <- function(x) NULL", "formals(f)$x <- bad", "b <- data.frame(i = 1)",
                "b$x <- structure(1, fn = f)", step),
    body = c("f <- function() NULL", "body(f) <- call('if', FALSE, call('sum', bad))",
             "b <- data.frame(i = 1)", "b$fns <- list(f)", step),
    on_table = c("b <- data.frame(i = 1)", "attr(b, 'made_by') <- call('f', bad)", step),
    in_list = c("b <- data.frame(i = 1)", "b$p <- list(list(1, call('f', list(bad))))", step,
                "first <- dplyr::distinct(b, i, .keep_all = TRUE)"),
    # In an environment that a column carries, of a class whose `[` hands on
    # what the column carries: the gate does not go into an environment, so
    # nothing the audit does with the column may either.
    in_env = c("e <- new.env()", "e$v <- bad", "b <- data.frame(i = 1:2)",
               "b$x <- structure(noquote(c('a', 'b')), where = e)", step)
  )
  cases <- lapply(cases, c, pl_reject)
  expect_as_plain(cases, before = pl_bad)
  expect_as_plain(cases["call"], before = pl_bad, warn = 1)
  expect_identical(pl_strict_run(cases$call, "plain", before = pl_bad)$total, "rejected")

  # A table of 64 columns or more that R keeps in a wrapper, as it does when
  # the names of a table something else holds are changed.
  wide <- paste0(
    "d <- readr::read_csv(I(paste0(paste0('c', 1:70, collapse = ','), '\\n', ",
    "paste(c('oops', 2:70), collapse = ','), '\\n', paste(1:70, collapse = ','), '\\n')), ",
    "col_types = strrep('d', 70), lazy = TRUE)"
  )
  wrapped <- list(wrapped = c(
    wide, "e <- d", "names(e) <- toupper(names(e))", "kept <- dplyr::filter(e, C2 > 0)",
    "more <- dplyr::mutate(e, z = C3 * 2)",
    "total <- tryCatch(sum(d$c1), warning = function(w) 'rejected')"
  ))
  expect_as_plain(wrapped)
  expect_as_plain(wrapped, warn = 1)
  expect_identical(pl_strict_run(wrapped$wrapped, "plain")$total, "rejected")
})

test_that("what a variable or an argument holds is read only when it is in memory", {
  skip_if_not_installed("readr")
  skip_if_not_installed("vroom")
  # `d` holds, lazily, a column name, a flag, a count and two suffixes. Every
  # case hands one of them to a verb, or names it in a condition. What is in
  # memory of `d` afterwards is what a plain run leaves in memory.
  d <- c("d <- readr::read_csv(I('name,flag,n\\nid,TRUE,1\\n'), col_types = 'cli', lazy = TRUE)",
         "two <- readr::read_csv(I('sfx\\n.a\\n.b\\n'), col_types = 'c', lazy = TRUE)")
  x <- c("x <- data.frame(id = c(1, 1, 3), v = c('a', NA, 'c'))", "y <- data.frame(id = 3)")
  cases <- list(
    # The reviewer's case: `&&` never reaches `cfg$skip`, and the audit, to
    # know whether the condition can be worked out again, looked for `skip`
    # among the names of `cfg`.
    short_circuit = c("cfg <- stats::setNames(list(TRUE), as.character(bad))",
                      "kept <- dplyr::filter(data.frame(i = 1:2), FALSE && cfg$skip)"),
    variable = c(d, x, "lim <- d$n", "kept <- dplyr::filter(x, id > 0 | lim > 5)"),
    subscript = c(d, x, "key <- d$name", "kept <- dplyr::filter(x, .data[[key]] > 1)"),
    by = c(d, x, "j <- dplyr::inner_join(x, y, by = d$name)"),
    by_named = c(d, x, "keys <- d$name", "j <- dplyr::left_join(x, y, by = keys)"),
    merge_by = c(d, x, "j <- merge(x, y, by = d$name, all.x = d$flag)"),
    suffix = c(d, x, "j <- dplyr::inner_join(x, x, by = 'id', suffix = two$sfx, relationship = 'many-to-many')"),
    keep_all = c(d, x, "first <- dplyr::distinct(x, id, .keep_all = d$flag)"),
    count = c(d, x, "top <- dplyr::slice_head(x, n = d$n)"),
    na_words = c(d, x, "f <- tempfile(fileext = '.csv')", "writeLines(c('id,w', '1,id', '2,b'), f)",
                 "r <- readr::read_csv(f, na = d$name, show_col_types = FALSE)",
                 "u <- utils::read.csv(f, na.strings = d$name)", "unlink(f)"),
    path = c("f <- tempfile(fileext = '.csv')",
             "d <- readr::read_csv(I(paste0('path\\n', f, '\\n')), col_types = 'c', lazy = TRUE)",
             x, "readr::write_csv(x, d$path)", "back <- readr::read_csv(d$path, show_col_types = FALSE)",
             "unlink(f)")
  )
  cases <- lapply(cases, c, pl_reject)
  expect_as_plain(cases, before = pl_bad)
  expect_as_plain(cases[c("short_circuit", "by")], before = pl_bad, warn = 1)
  expect_identical(pl_strict_run(cases$short_circuit, "plain", before = pl_bad)$total, "rejected")
})

test_that("a value written into an expression is read only when it is in memory", {
  skip_if_not_installed("readr")
  skip_if_not_installed("vroom")
  # `!!`, bquote() and do.call() write values into a call. Whoever takes the
  # call apart comes upon them, and looking at one reads it. `key` is text that
  # R makes of `bad` when something asks for it, and nothing in these scripts
  # does: not the condition, which `&&` leaves before it gets there, and not
  # merge(), which makes nothing of an argument it does not know.
  key <- c("key <- as.character(bad)", "x <- data.frame(id = 1:2)")
  cases <- list(
    # The reviewer's case.
    data = "kept <- rlang::inject(dplyr::filter(x, FALSE && .data[[!!key]] > 0))",
    env = "kept <- rlang::inject(dplyr::filter(x, FALSE && .env[[!!key]] > 0))",
    list = c("cfg <- list(skip = TRUE)",
             "kept <- rlang::inject(dplyr::filter(x, FALSE && cfg[[!!key]]))"),
    dots = c("pick <- function(data, ...) dplyr::filter(data, ...)",
             "kept <- rlang::inject(pick(x, FALSE && .data[[!!key]] > 0))"),
    do_call = "kept <- do.call(dplyr::filter, list(x, bquote(FALSE && .data[[.(key)]] > 0)))",
    unused = "both <- eval(bquote(merge(x, x, by = 'id', note = c(.(key)))))"
  )
  cases <- lapply(cases, function(lines) c(key, lines, pl_reject))
  expect_as_plain(cases, before = pl_bad)
  expect_as_plain(cases, before = pl_bad, warn = 1)
  for (name in names(cases)) {
    expect_identical(pl_strict_run(cases[[name]], "plain", before = pl_bad)$total, "rejected",
                     label = name)
  }
})

test_that("a value written into an expression is not asked how long it is", {
  skip_if(is.null(get0("new_lazy_character", asNamespace("vctrs"), inherits = FALSE)),
          "vctrs has no text of this kind")
  # vctrs makes this text when something asks for it, if only for its length,
  # and the script can tell that something did.
  before <- c("made <- 0L", "x <- data.frame(k = c('a', 'b'))",
              "text <- get('new_lazy_character', asNamespace('vctrs'))",
              "key <- text(function() { made <<- made + 1L; 'a' })")
  cases <- list(
    data = "kept <- rlang::inject(dplyr::filter(x, FALSE && .data[[!!key]] > 0))",
    do_call = "kept <- do.call(dplyr::filter, list(x, bquote(TRUE || k == .(key))))",
    combined = "kept <- do.call(dplyr::filter, list(x, bquote(TRUE || k %in% c(.(key), 'b'))))",
    unused = "both <- eval(bquote(merge(x, x, by = 'k', note = c(.(key)))))"
  )
  cases <- lapply(cases, function(lines) c(lines, "total <- made"))
  expect_as_plain(cases, before = before)
  for (name in names(cases)) {
    expect_identical(pl_strict_run(cases[[name]], "plain", before = before)$total, 0L, label = name)
  }
})

test_that("what a function, an environment or a condition holds is not read to know what it is", {
  skip_if_not_installed("readr")
  skip_if_not_installed("vroom")
  # The audit has to tell R's own functions from others, a package from the
  # script, and what a condition says. `bad` hangs on, or is written in, what it
  # asks about, and nothing these scripts run comes to it.
  x <- "x <- data.frame(i = 1:4, g = c('u', NA, 'v', 'w'))"
  table <- .BaseNamespaceEnv[[".__S3MethodsTable__."]]
  forget <- function() rm(list = intersect("format.pl_noted", names(table)), envir = table)
  on.exit(forget(), add = TRUE)
  cases <- list(
    # A copy of a verb with a default of the script's own, found by its name.
    verb = c(x, "near <- list(filter = dplyr::filter)", "formals(near$filter)$.preserve <- bad",
             "attach(near, name = 'pl_near', warn.conflicts = FALSE)",
             "kept <- filter(x, i > 1, .preserve = FALSE)", "detach('pl_near')"),
    # One of a function that attaches a package.
    attaching = c("near <- list(library = base::library)", "formals(near$library)$pos <- bad",
                  "attach(near, name = 'pl_near', warn.conflicts = FALSE)",
                  "library(stats4, pos = 3)", "detach('pl_near')",
                  "found <- 'package:stats4' %in% search()", "detach('package:stats4')"),
    # The name of the environment a helper was made in.
    named = c(x, "e <- new.env()", "attr(e, 'name') <- bad",
              "keep <- function(t) dplyr::filter(t, i > 1, g != 'w')", "environment(keep) <- e",
              "kept <- keep(x)"),
    # A method registered twice, which has the audit compare the two.
    method = c(x, "show_as <- function(digits) {",
               "  method <- function(x, digits, ...) format(unclass(x), ...)",
               "  formals(method)$digits <- digits",
               "  registerS3method('format', 'pl_noted', method, envir = baseenv())", "}",
               "show_as(2)", "one <- dplyr::filter(x, i > 1, g != 'w')",
               "show_as(bad)", "two <- dplyr::filter(x, i > 1, g != 'w')"),
    # What a condition says, signalled for its class alone.
    signalled = "invisible(signalCondition(simpleWarning(bad)))",
    stopped = c("step <- tempfile(fileext = '.R')",
                "writeLines(\"stop(errorCondition(bad, class = 'over_limit'))\", step)",
                "how <- tryCatch(source(step, local = TRUE), over_limit = function(e) 'stopped')",
                "unlink(step)"),
    warned = c("step <- tempfile(fileext = '.R')",
               "writeLines(\"warning(warningCondition(bad, class = 'over_limit'))\", step)",
               "how <- tryCatch(source(step, local = TRUE), over_limit = function(w) 'stopped')",
               "unlink(step)")
  )
  cases <- lapply(cases, c, pl_reject)
  for (name in names(cases)) {
    expect_as_plain(cases[name], before = pl_bad)
    forget()
    expect_identical(pl_strict_run(cases[[name]], "plain", before = pl_bad)$total, "rejected",
                     label = name)
    forget()
  }
  # What the audit has to say is said all the same.
  got <- pl_strict_run(cases$named, "pipeline", before = pl_bad)
  expect_identical(pl_named(got$audit, "kept")$diag$na_dropped, 1L)
  got <- pl_strict_run(cases$stopped, "pipeline", before = pl_bad)
  said <- unlist(lapply(got$audit$statements, `[[`, "error"))
  expect_identical(unname(said), rep(tidyaudit:::.pl_unread_text, length(said)))
  expect_gte(length(said), 1L)
})

test_that("a condition says what it says in one text", {
  s <- list(opts = list(values = TRUE))
  said <- function(cnd) tidyaudit:::.pl_cnd_text(s, cnd)
  own <- function(message, ...) structure(class = c("pl_own", "condition"), list(message = message, ...))
  expect_identical(said(simpleError("no such month")), "no such month")
  expect_identical(said(own(c("one", "two"))), "one\ntwo")
  expect_identical(said(own(NULL)), "")
  expect_identical(said(own(NA_character_)), "NA")
  expect_identical(said(own(12)), "12")
  s$opts$values <- FALSE
  expect_identical(tidyaudit:::.pl_cnd_text(s, own("private")), tidyaudit:::.pl_withheld)
  s$opts$values <- TRUE
  skip_if_not_installed("readr")
  skip_if_not_installed("vroom")
  # One that holds a value that is not in memory is asked for no more than its
  # message, and for that only if it is there.
  bad <- eval(parse(text = sub("^bad <- ", "", pl_bad)))
  expect_identical(said(own("over the limit", limit = bad)), "over the limit")
  expect_identical(said(own(bad)), tidyaudit:::.pl_unread_text)
  expect_identical(said(own(as.character(bad))), tidyaudit:::.pl_unread_text)
  expect_false(tidyaudit:::.pl_in_memory(bad))
})

test_that("a class of the script's own is not asked how large its table is", {
  skip_if_not_installed("readr")
  skip_if_not_installed("vroom")
  # Methods that count what has an answer, and so read the answers. R calls
  # them for whoever asks for the size of the table, or of the column.
  table <- .BaseNamespaceEnv[[".__S3MethodsTable__."]]
  mine <- c("dim.pl_survey", "length.pl_survey", "names.pl_survey", "length.pl_answers")
  on.exit(rm(list = intersect(mine, names(table)), envir = table), add = TRUE)
  registerS3method("dim", "pl_survey", envir = baseenv(),
                   function(x) c(sum(!is.na(.subset2(x, "v"))), length(unclass(x))))
  registerS3method("length", "pl_survey", envir = baseenv(),
                   function(x) length(unclass(x)) + 0L * sum(.subset2(x, "v"), na.rm = TRUE))
  registerS3method("names", "pl_survey", envir = baseenv(),
                   function(x) if (all(is.na(.subset2(x, "v")))) attr(x, "names"))
  registerS3method("length", "pl_answers", envir = baseenv(),
                   function(x) sum(is.na(.subset2(x, 1L))))
  survey <- "structure(list(id = 1L, v = bad), row.names = 1L, class = c('pl_survey', 'data.frame'))"
  holding <- function(column) {
    sprintf("b <- structure(list(id = 1L, part = %s), row.names = 1L, class = 'data.frame')", column)
  }
  cases <- list(
    table = paste("s <-", survey),
    again = c(paste("s <-", survey), "t <- s", "attr(t, 'step') <- 2"),
    # In a column of another table, and as a list of answers in one.
    inside = holding(survey),
    column = holding("structure(list(bad), class = 'pl_answers')")
  )
  cases <- lapply(cases, c, pl_reject)
  expect_as_plain(cases, before = pl_bad)
  # A declared key is checked on the column it names, and on no other.
  expect_as_plain(cases["table"], before = pl_bad, keys = list(s = "id"))
  for (name in names(cases)) {
    expect_identical(pl_strict_run(cases[[name]], "plain", before = pl_bad)$total, "rejected",
                     label = name)
  }
  got <- pl_strict_run(cases$table, "pipeline", before = pl_bad, keys = list(s = "id"))
  node <- pl_named(got$audit, "s")
  expect_identical(c(node$nrow, node$ncol), c(1L, 2L))
  expect_identical(node$col_names, c("id", "v"))
  expect_true(node$key$valid)
})

test_that("source() is given what it would come to, in its own order, and no more", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  on.exit(options(pl_ran = NULL), add = TRUE)
  child <- file.path(dir, "child.R")
  writeLines(c("options(pl_ran = basename(getwd()))", "2 + 2"), child)
  broken <- file.path(dir, "broken.R")
  writeLines("one <-", broken)
  dir.create(file.path(dir, "sub"))
  writeLines("setwd('sub')", file.path(dir, "moves.R"))
  file <- sprintf("say('file', '%s')", child)
  calls <- c(
    file,
    # Refused before the file is looked at.
    paste0(file, ", local = say('local', 'here')"),
    paste0(file, ", local = say('local', NULL)"),
    paste0(file, ", local = say('local', c(TRUE, TRUE))"),
    paste0(file, ", local = say('local', TRUE), echo = say('echo', 'yes')"),
    paste0(file, ", echo = say('echo', 1)"),
    paste0(file, ", echo = say('echo', NA)"),
    paste0(file, ", echo = say('echo', c(TRUE, FALSE))"),
    paste0(file, ", exprs = say('exprs', quote(3 + 3))"),
    # Taken, each argument once.
    "exprs = say('exprs', quote(3 + 3))",
    paste0(file, ", echo = say('echo', FALSE), local = say('local', FALSE)"),
    paste0(file, ", chdir = say('chdir', TRUE)"),
    paste0(file, ", chdir = say('chdir', 1)"),
    paste0(file, ", chdir = say('chdir', 'TRUE')"),
    paste0(file, ", chdir = say('chdir', 'no')"),
    paste0(file, ", chdir = say('chdir', NA)"),
    paste0(file, ", local = say('local', TRUE), spaced = say('spaced', FALSE)"),
    # `chdir` is looked at when the file was read, and what it does to that
    # file comes too late.
    sprintf("say('file', '%s'), chdir = say('chdir', TRUE)", broken),
    sprintf(paste("{ cat('2 + 2', file = '%1$s'); '%1$s' },",
                  "chdir = { cat('3 + 3', file = '%1$s'); FALSE }"), file.path(dir, "changed.R")),
    # A file named without a folder moves the session nowhere, and nobody
    # brings it back from where the script goes.
    sprintf("{ setwd('%s'); 'moves.R' }, chdir = TRUE", dir),
    sprintf("'%s', chdir = TRUE", file.path(dir, "moves.R")),
    # Files there is nothing to read from.
    sprintf("say('file', '%s')", broken), "say('file', '')", "say('file', character())",
    "say('file', 7)", ""
  )
  lines <- c(
    "asked <- list(); got <- list(); now <- character(); home <- getwd()",
    "say <- function(what, value) { now <<- c(now, what); value }",
    unlist(lapply(seq_along(calls), function(i) c(
      "now <- character(); options(pl_ran = NULL)",
      sprintf("got[[%d]] <- tryCatch(source(%s), error = function(e) conditionMessage(e))", i, calls[[i]]),
      sprintf("asked[[%d]] <- c(now, ran = getOption('pl_ran'), at = basename(getwd()))", i),
      "setwd(home)"
    )))
  )
  plain <- pl_counted(lines, audited = FALSE)
  env <- pl_counted(lines)
  expect_length(plain$asked, length(calls))
  for (i in seq_along(calls)) {
    expect_identical(env$asked[[i]], plain$asked[[i]], label = calls[[i]])
    expect_identical(env$got[[i]], plain$got[[i]], label = calls[[i]])
  }
  here <- basename(getwd())
  expect_identical(plain$asked[[2L]], c("local", at = here))
  expect_identical(plain$asked[[12L]], c("file", "chdir", ran = basename(dir), at = here))
  at <- function(text) grep(text, calls, fixed = TRUE)
  expect_identical(plain$asked[[at("broken.R'), chdir")]], c("file", at = here))
  expect_identical(plain$got[[at("changed.R")]]$value, 4)
  moved <- vapply(plain$asked[at("moves.R")], `[[`, "", "at")
  expect_identical(moved, c("sub", here))

  # What is not in memory of a file that R does not come to is not read.
  skip_if_not_installed("readr")
  skip_if_not_installed("vroom")
  refused <- function(rest) {
    c("key <- as.character(bad)",
      sprintf("how <- tryCatch(source(key, %s), error = function(e) 'refused')", rest), pl_reject)
  }
  cases <- list(local = refused("local = 'here'"), echo = refused("echo = 'yes'"),
                exprs = refused("exprs = quote(1)"))
  expect_as_plain(cases, before = pl_bad)
  expect_identical(pl_strict_run(cases$local, "plain", before = pl_bad)$total, "rejected")
})

test_that("a step whose call holds a value that is not in memory is recorded as not fully checked", {
  skip_if_not_installed("readr")
  # The verb reads the value it was given and leaves it where it was. What the
  # audit would have worked out from it is not worked out, and is on record.
  given <- function(line, value, called = "a value placed in the call") {
    audit <- pl_run(c(
      sprintf("v <- readr::read_csv(I('v\\n%s\\n'), col_types = 'c', lazy = TRUE)$v", value),
      "x <- data.frame(id = c(1, 2, 2), g = c('a', NA, 'b'), n = c(1, NA, 3))",
      "y <- data.frame(id = c(2, 4), w = 1:2)", paste("out <-", line)
    ))
    expect_length(audit$notes, 0L)
    hits <- Filter(function(u) identical(u$table, "out") && identical(u$kind, "given"), audit$unchecked)
    expect_length(hits, 1L)
    expect_match(hits[[1L]]$why, paste(called, "was not in memory"), fixed = TRUE)
    pl_named(audit, "out")
  }
  join <- given("eval(bquote(merge(x, y, by = c(.(v)))))", "id", "`by`")
  expect_null(join$diag$by_x)
  expect_match(join$diag$why, "not in memory", fixed = TRUE)
  grouped <- given("rlang::inject(dplyr::summarise(x, total = sum(n), .by = !!v))", "g")
  expect_true(grouped$diag$keys_unknown)
  both <- given("rlang::inject(dplyr::summarise(x, total = sum(n), .by = c(!!v, 'id')))", "g")
  expect_true(both$diag$keys_unknown)
  kept <- given("rlang::inject(dplyr::filter(x, .data[[!!v]] > 1))", "n")
  expect_null(kept$diag$na_dropped)
  expect_match(kept$diag$na_unchecked, "a value placed in the call", fixed = TRUE)
})

test_that("a step given a value that is not in memory is recorded as not fully checked", {
  skip_if_not_installed("readr")
  skip_if_no_page()
  # The reviewer's case: the keys of a join, given by a vector that the join
  # reads value by value and leaves where it was. Two of three rows find no
  # match, read lazily or not.
  run <- function(lazy, baseline = NULL) {
    pl_run(c(
      sprintf("by <- readr::read_csv(I('name\\nid\\n'), col_types = 'c', lazy = %s)$name", lazy),
      "x <- data.frame(id = 1:3)", "y <- data.frame(id = 3L)",
      "j <- dplyr::inner_join(x, y, by = by)"
    ), baseline = baseline)
  }
  before <- run(FALSE)
  expect_true("join_rows_lost" %in% pl_codes(before))
  expect_length(before$unchecked, 0L)

  after <- run(TRUE, before)
  expect_length(after$notes, 0L)
  j <- pl_named(after, "j")
  expect_identical(j$nrow, 1L)
  expect_null(j$diag$n_only_x)
  expect_match(j$diag$why, "not in memory", fixed = TRUE)
  expect_false(grepl("plain equality", j$diag$note %||% "", fixed = TRUE))
  left <- Filter(function(u) identical(u$table, "j"), after$unchecked)
  expect_true(length(left) > 0L)
  expect_true(any(vapply(left, function(u) "joins" %in% u$areas, logical(1L))))
  expect_true(any(grepl("`by`", vapply(left, function(u) paste(u$what, u$why), character(1L)),
                        fixed = TRUE)))
  expect_match(after$unexamined$joins, "1 step not checked in full", fixed = TRUE)
  # The finding of the earlier run was not looked for. It did not go away.
  expect_length(after$drift$resolved, 0L)
  expect_true(any(grepl("inner_join dropped 2 of 3 rows",
                        vapply(after$drift$unconfirmed, function(f) f$title, character(1L)),
                        fixed = TRUE)))
  overview <- pl_text(pl_pages(after)$overview)
  expect_false(grepl("no longer appear", overview, fixed = TRUE))
  expect_match(overview, "could not be looked for", fixed = TRUE)
  expect_false(grepl("Joins 1 join \u2713", overview, fixed = TRUE))
  expect_match(overview, "Joins 1 join nothing flagged in what was examined", fixed = TRUE)
  expect_false(grepl("no plain equality keys", overview, fixed = TRUE))
  expect_match(overview, "j table 1 1 none in what was examined", fixed = TRUE)

  # The other way round, the finding is not new: it was not checked before.
  again <- run(FALSE, run(TRUE))
  flag <- pl_flag(again, "join_rows_lost")
  expect_false(isTRUE(flag$new))
  expect_true(isTRUE(flag$not_checked_before))

  # Other steps say the same of what they were given: here a reader, told
  # by a vector that is not in memory which words stand for a missing value.
  # The file is not read a second time without them.
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("id,w", "7,none", "8,b"), path)
  told <- pl_run(c(
    "words <- readr::read_csv(I('w\\nnone\\n'), col_types = 'c', lazy = TRUE)$w",
    sprintf("r <- readr::read_csv('%s', na = words, show_col_types = FALSE)", gsub("\\\\", "/", path))
  ))
  expect_length(told$notes, 0L)
  expect_true(any(vapply(told$unchecked, function(u) {
    identical(u$table, "r") && identical(u$kind, "given") &&
      grepl("`na`", paste(u$what, u$why), fixed = TRUE)
  }, logical(1L))))
  expect_match(told$unexamined$types, "1 step not checked in full, given a value that was not in memory",
               fixed = TRUE)
})

test_that("a table of which nothing could be read is not one that went away", {
  skip_if_not_installed("readr")
  skip_if_no_page()
  run <- function(lazy, baseline = NULL) {
    pl_run(c(
      sprintf("note <- readr::read_csv(I('name\\nabc\\n'), col_types = 'c', lazy = %s)$name", lazy),
      "d <- structure(data.frame(id = c(1, 1, 2), v = c('a', 'a', 'b')), note = note)",
      "n <- nrow(d)"
    ), keys = list(d = "id"), baseline = baseline)
  }
  before <- run(FALSE)
  expect_true(all(c("key_invalid", "duplicate_rows") %in% pl_codes(before)))
  after <- run(TRUE, before)
  expect_length(after$notes, 0L)
  expect_null(pl_named(after, "d"))
  # It is on record as a table that was there, under its name.
  expect_true(any(vapply(after$unchecked, function(u) {
    identical(u$kind, "table") && identical(u$table, "d")
  }, logical(1L))))
  table <- Filter(function(t) identical(t$name, "d"), after$drift$tables)[[1L]]
  expect_identical(table$status, "unexamined")
  expect_false("d" %in% after$drift$gone)
  expect_length(after$drift$resolved, 0L)
  expect_length(after$drift$unconfirmed, 2L)
  # No area that looks at tables is given as checked.
  expect_true(all(c("joins", "keys", "rows", "missing", "types", "values") %in%
                    names(after$unexamined)))
  overview <- pl_text(pl_pages(after)$overview)
  expect_false(grepl("no longer produced", overview, fixed = TRUE))
  expect_false(grepl("no longer appear", overview, fixed = TRUE))
  expect_match(overview, "d not compared: in this run its names or other attributes were not in memory",
               fixed = TRUE)
  expect_false(grepl("Joins 0 joins \u2713", overview, fixed = TRUE))
  printed <- capture.output(print(after), type = "message")
  expect_false(any(grepl("^(v|\u2714) No flags raised", printed)))

  # A table downstream of one that could not be followed is not given a
  # clean record upstream.
  through <- pl_run(c(
    "note <- readr::read_csv(I('name\\nabc\\n'), col_types = 'c', lazy = TRUE)$name",
    "d <- structure(data.frame(id = c(1, 1, 2)), note = note)",
    "out <- data.frame(id = d$id)"
  ))
  out <- Filter(function(o) identical(o$label, "out"), through$outputs)[[1L]]
  expect_true(out$unchecked > 0L)
  expect_false(grepl("out table 3 1 none Since|out table 3 1 none What",
                     pl_text(pl_pages(through)$overview)))
})

test_that("a run that did not follow every table says of none that it is gone, or new", {
  # `x` is there before the audit starts, and the one step that uses it gives
  # a table of which nothing can be read (here every grouped table is made
  # one). The step is not recorded, so `x` is never met: it is not a table
  # that went away, and what was found in it earlier did not go away either.
  env <- function() {
    e <- pl_env()
    e$x <- data.frame(id = c(1, 1, 2), txt = c("a", "N/A", "b"))
    e
  }
  path <- pl_script(c("out <- dplyr::group_by(x, id)", "n <- nrow(out)"))
  on.exit(unlink(path), add = TRUE)
  run <- function(baseline = NULL) {
    suppressWarnings(suppressMessages(
      audit_pipeline(path, env = env(), open = FALSE, quiet = TRUE, baseline = baseline)
    ))
  }
  unread <- function(baseline = NULL) {
    real <- tidyaudit:::.pl_attributes_in_memory
    testthat::with_mocked_bindings(
      run(baseline),
      .pl_attributes_in_memory = function(x) !inherits(x, "grouped_df") && real(x),
      .package = "tidyaudit"
    )
  }
  status <- function(audit, name) {
    Filter(function(t) identical(t$name, name), audit$drift$tables)[[1L]]$status
  }
  before <- run()
  expect_true("na_words" %in% pl_codes(before))
  expect_false(is.null(pl_named(before, "x")))

  after <- unread(before)
  expect_length(after$notes, 0L)
  expect_null(pl_named(after, "x"))
  expect_identical(status(after, "x"), "unexamined")
  expect_identical(status(after, "out"), "unexamined")
  expect_length(after$drift$gone, 0L)
  expect_length(after$drift$resolved, 0L)
  expect_true(any(grepl("txt", vapply(after$drift$unconfirmed, function(f) f$title, character(1L)),
                        fixed = TRUE)))
  # The other way round: found in a table the earlier run did not follow, a
  # finding was not checked before, and the table is not new.
  later <- run(unread())
  expect_identical(status(later, "x"), "unexamined")
  flag <- pl_flag(later, "na_words")
  expect_false(isTRUE(flag$new))
  expect_true(isTRUE(flag$not_checked_before))
})

test_that("what is said of the files of a run is not said of one that could not read a path", {
  skip_if_not_installed("readr")
  out <- gsub("\\\\", "/", tempfile(fileext = ".csv"))
  on.exit(unlink(out), add = TRUE)
  run <- function(lazy, baseline = NULL) {
    pl_run(c(
      sprintf("p <- readr::read_csv(I('path\\n%s\\n'), col_types = 'c', lazy = %s)$path", out, lazy),
      "x <- data.frame(id = 1:2)", "readr::write_csv(x, p)", "back <- utils::read.csv(p)"
    ), baseline = baseline)
  }
  plain <- run(FALSE)
  expect_true("absolute_paths" %in% pl_codes(plain))
  wired <- run(TRUE)
  expect_length(wired$notes, 0L)
  expect_false("absolute_paths" %in% pl_codes(wired))
  # Both the write and the read are on record as given a path that was not
  # read.
  about <- function(table) Filter(function(u) identical(u$table, table) && length(u$paths), wired$unchecked)
  expect_length(about("x"), 1L)
  expect_match(about("x")[[1L]]$what, "where write_csv() wrote the table", fixed = TRUE)
  expect_length(about("back"), 1L)
  expect_match(wired$unexamined$files, "not checked in full", fixed = TRUE)
  # So a run that can read it does not report the finding as new.
  later <- run(FALSE, wired)
  flag <- pl_flag(later, "absolute_paths")
  expect_false(isTRUE(flag$new))
  expect_true(isTRUE(flag$not_checked_before))
})

test_that("a check that gives one of two findings is one check when two runs are compared", {
  skip_if_not_installed("readr")
  # distinct() with `.keep_all` drops an exact copy. Read into memory, that
  # is a row removed. Read lazily, whether the row differs from the one kept
  # was not examined, and the finding says only that it was chosen by
  # position.
  run <- function(lazy, baseline = NULL) {
    pl_run(c(
      sprintf("d <- readr::read_csv(I('id,g,v\\n1,a,10\\n2,b,20\\n2,b,20\\n4,c,40\\n'), col_types = 'dcd', lazy = %s)", lazy),
      "u <- dplyr::distinct(d, id, .keep_all = TRUE)"
    ), baseline = baseline)
  }
  eager <- run(FALSE)
  lazy <- run(TRUE)
  expect_true("distinct" %in% pl_codes(eager))
  expect_true("distinct_arbitrary" %in% pl_codes(lazy))
  expect_match(pl_flag(lazy, "distinct_arbitrary")$detail, "was not examined", fixed = TRUE)
  for (audit in list(run(FALSE, lazy), run(TRUE, eager))) {
    expect_length(audit$drift$resolved, 0L)
    expect_false(any(vapply(audit$flags, function(f) isTRUE(f$new), logical(1L))))
  }
  expect_true(isTRUE(pl_flag(run(FALSE, lazy), "distinct")$not_checked_before))

  # Once the rows are sorted first, the choice is no accident, whatever they
  # hold: that it was one is gone, and nothing is left unexamined.
  run <- function(steps, lazy, baseline = NULL) {
    pl_run(c(
      sprintf("d <- readr::read_csv(I('id,g,v\\n1,a,10\\n2,b,20\\n2,c,30\\n4,c,40\\n'), col_types = 'dcd', lazy = %s)", lazy),
      steps, "u <- dplyr::distinct(d, id, .keep_all = TRUE)"
    ), baseline = baseline)
  }
  sorted <- "d <- dplyr::arrange(d, id)"
  for (lazy in list(c(TRUE, TRUE), c(TRUE, FALSE), c(FALSE, TRUE), c(FALSE, FALSE))) {
    first <- run(character(), lazy[[1L]])
    expect_true("distinct_arbitrary" %in% pl_codes(first))
    then <- run(sorted, lazy[[2L]], first)
    expect_match(pl_named(then, "u")$op, "distinct")
    expect_identical(vapply(then$drift$resolved, function(f) sub(" dropped .*", "", f$title), character(1L)),
                     "distinct by id", label = paste(lazy, collapse = " then "))
    expect_length(then$drift$unconfirmed, 0L)
    expect_false(any(vapply(then$unchecked, function(u) identical(u$kind, "distinct"), logical(1L))))
    # And the other way round it is new.
    expect_true(pl_flag(run(character(), lazy[[2L]], run(sorted, lazy[[1L]])), "distinct_arbitrary")$new)
  }
})

test_that("tables handed over in a list are inputs, whatever the list is named by", {
  skip_if_not_installed("readr")
  # The names of the list are a vector that is not in memory. bind_rows()
  # reads them value by value for its `.id`, and the audit not at all: the
  # tables in the list are its inputs all the same.
  run <- function(lazy, baseline = NULL) {
    pl_run(c(
      "k <- data.frame(id = 1:2, v = c(1, 2))", "k2 <- data.frame(id = 3:4, w = c('a', 'b'))",
      sprintf("hdr <- readr::read_csv(I('name\\njan\\nfeb\\n'), col_types = 'c', lazy = %s)", lazy),
      "parts <- stats::setNames(list(k, k2), hdr$name)",
      "all <- dplyr::bind_rows(parts, .id = 'month')"
    ), baseline = baseline)
  }
  eager <- run(FALSE)
  lazy <- run(TRUE)
  expect_length(lazy$notes, 0L)
  expect_length(pl_named(lazy, "all")$parents, 2L)
  expect_identical(pl_named(lazy, "all")$parents, pl_named(eager, "all")$parents)
  expect_setequal(pl_codes(lazy), pl_codes(eager))
  for (audit in list(run(TRUE, eager), run(FALSE, lazy))) {
    expect_length(audit$drift$resolved, 0L)
    expect_false(any(vapply(audit$flags, function(f) isTRUE(f$new), logical(1L))))
    expect_true(all(vapply(audit$drift$tables, function(t) t$status, character(1L)) == "compared"))
  }
})

test_that("a table that was not followed leaves the files of the run not fully known", {
  skip_if_not_installed("readr")
  skip_if_no_page()
  out <- gsub("\\\\", "/", tempfile(fileext = ".csv"))
  on.exit(unlink(out), add = TRUE)
  run <- function(lazy, baseline = NULL) {
    pl_run(c(
      sprintf("tag <- readr::read_csv(I('name\\nextract 7\\n'), col_types = 'c', lazy = %s)$name", lazy),
      "x <- data.frame(id = c(1, 2, 3), v = c(10, 20, 30))", "attr(x, 'source') <- tag",
      sprintf("readr::write_csv(x, '%s')", out)
    ), baseline = baseline)
  }
  eager <- run(FALSE)
  expect_true("absolute_paths" %in% pl_codes(eager))
  lazy <- run(TRUE)
  expect_length(lazy$notes, 0L)
  expect_false("absolute_paths" %in% pl_codes(lazy))
  # Where the run's files are is not known in full, and the page gives no
  # tick for it.
  expect_true(all(c("files", "repro") %in% names(lazy$unexamined)))
  overview <- pl_text(pl_pages(lazy)$overview)
  expect_false(grepl("Reproducibility [0-9]+ statements \u2713", overview))
  # And the finding is not new in a run that could follow the table.
  later <- run(FALSE, lazy)
  flag <- pl_flag(later, "absolute_paths")
  expect_false(isTRUE(flag$new))
  expect_true(isTRUE(flag$not_checked_before))
})

test_that("a step on a table of which nothing could be read is recorded as not checked", {
  skip_if_not_installed("readr")
  # The row names of `b` are a vector that is not in memory, and mutate()
  # hands them on. The filter that follows gives a table with row names of
  # its own: a step the audit sees the result of, and not the input.
  run <- function(lazy, baseline = NULL) {
    pl_run(c(
      sprintf("rn <- readr::read_csv(I('n\\na\\nb\\nc\\n'), col_types = 'c', lazy = %s)$n", lazy),
      "b <- data.frame(i = c(1, 2, NA))", "attr(b, 'row.names') <- rn",
      "more <- dplyr::mutate(b, j = i * 2)", "kept <- dplyr::filter(more, j > 2)"
    ), baseline = baseline)
  }
  before <- run(FALSE)
  expect_true("filter_na" %in% pl_codes(before))
  after <- run(TRUE, before)
  expect_length(after$notes, 0L)
  kept <- pl_named(after, "kept")
  expect_identical(kept$nrow, 1L)
  expect_null(kept$diag)
  expect_true(any(vapply(after$unchecked, function(u) {
    identical(u$kind, "given") && identical(u$table, "kept") && grepl("`.data`", u$why, fixed = TRUE)
  }, logical(1L))))
  expect_length(after$drift$resolved, 0L)
  expect_true(any(grepl("condition was NA",
                        vapply(after$drift$unconfirmed, function(f) f$title, character(1L)),
                        fixed = TRUE)))
})

test_that("a column is known again by its values alone, bare of what it carries", {
  guard <- function(col) tidyaudit:::.pl_col_guard(data.frame(i = seq_along(col), x = I(col))[2L], length(col))
  bare <- tidyaudit:::.pl_bare
  expect_identical(bare(structure(c(a = 1, b = 2), unit = "kg", class = "weight")), c(1, 2))
  expect_identical(bare(factor(c("b", "a"))), list(2:1, c("b", "a")))
  expect_identical(bare(as.Date("2024-01-02")), 19724)
  expect_identical(bare(noquote("a")), "a")
  # Two factors with the same codes and other levels are not the same column.
  one <- data.frame(f = factor(c("a", "b")))
  two <- data.frame(f = factor(c("x", "y")))
  expect_false(identical(tidyaudit:::.pl_col_guard(one, 2L), tidyaudit:::.pl_col_guard(two, 2L)))
  # What a column carries does not enter its guard: an environment would be
  # gone through to the last of what it holds.
  e <- new.env()
  plain <- data.frame(x = c("a", "b"))
  carrying <- plain
  carrying$x <- structure(noquote(c("a", "b")), where = e)
  expect_identical(tidyaudit:::.pl_col_guard(carrying, 2L), tidyaudit:::.pl_col_guard(plain, 2L))
  when <- as.POSIXlt(c("2024-01-02 03:04:05", "2025-06-07 08:09:10"), tz = "UTC")
  later <- as.POSIXlt(c("2024-01-02 03:04:05", "2025-06-07 08:09:11"), tz = "UTC")
  expect_false(identical(tidyaudit:::.pl_col_guard(data.frame(w = I(when)), 2L),
                         tidyaudit:::.pl_col_guard(data.frame(w = I(later)), 2L)))
})

test_that("a filter's missing-value check is on record however the condition names its column", {
  skip_if_not_installed("readr")
  run <- function(lazy, how, baseline = NULL) {
    pl_run(c(
      sprintf("d <- readr::read_csv(I('v,i\\na,1\\nNA,2\\nb,4\\n'), col_types = 'ci', lazy = %s)", lazy),
      "col <- 'v'",
      sprintf("kept <- dplyr::filter(d, nchar(%s) > 0)", how)
    ), baseline = baseline)
  }
  for (how in c(".data[['v']]", ".data$v", ".data[[col]]", "v")) {
    before <- run(FALSE, how)
    expect_true("filter_na" %in% pl_codes(before), label = how)
    after <- run(TRUE, how, before)
    expect_length(after$notes, 0L)
    expect_identical(pl_named(after, "kept")$diag$unexamined, "v", label = how)
    expect_true(any(vapply(after$unchecked, function(u) {
      identical(u$kind, "filter") && identical(u$table, "kept")
    }, logical(1L))), label = how)
    expect_length(after$drift$resolved, 0L)
    expect_true(any(grepl("condition was NA",
                          vapply(after$drift$unconfirmed, function(f) f$title, character(1L)),
                          fixed = TRUE)), label = how)
  }
})

test_that("a problem met where a table was handed on as it was is not raised again after that", {
  skip_if_not_installed("readr")
  skip_if_not_installed("tidyr")
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  run <- function(step, lazy) {
    pl_in_dir(dir, pl_run(c(
      sprintf("d <- readr::read_csv(I('id,txt\\n1,a\\n2,n/a\\n3,c\\n'), col_types = 'ic', lazy = %s)", lazy),
      "early <- dplyr::mutate(d, txt = toupper(txt))", step,
      "last <- dplyr::arrange(same, id)", "saveRDS(last, 'last.rds')"
    )))
  }
  raised <- function(audit) Filter(function(f) f$code == "na_words", audit$flags)
  # Nothing is missing, so `same` is the very table `d`, whose text was not in
  # memory before.
  for (step in list("same <- tidyr::replace_na(d, list(txt = 'none'))",
                    c("n <- dplyr::n_distinct(d$txt)", "same <- dplyr::ungroup(d)"))) {
    lazy <- run(step, TRUE)
    said <- raised(lazy)
    expect_identical(vapply(said, function(f) f$table, character(1L)), c("early", "same"))
    expect_identical(said[[2L]]$also_at, tail(names(lazy$nodes), 1L))
    # It is still upstream of what was made from the table since, and only of
    # that.
    left <- lapply(lazy$outputs, `[[`, "flags")
    names(left) <- vapply(lazy$outputs, `[[`, character(1L), "label")
    expect_identical(left$last.rds, said[[2L]]$id)
    expect_identical(left$early, said[[1L]]$id)
    # Read into memory, `d` is where it is raised, and nothing is on record of
    # a table that was handed on.
    eager <- run(step, FALSE)
    expect_identical(lazy$nodes[[4L]]$via, "n3")
    expect_identical(vapply(raised(eager), function(f) f$table, character(1L)), "d")
    expect_false(any(vapply(eager$nodes, function(n) "via" %in% names(n), logical(1L))))
  }
})

test_that("a finding is the same finding when one run could not say which columns it is about", {
  skip_if_not_installed("readr")
  skip_if_not_installed("tidyr")
  run <- function(lazy, baseline = NULL) {
    pl_run(c(
      sprintf("d <- readr::read_csv(I('id,txt\\n1,a\\nNA,b\\n3,c\\n'), col_types = 'ic', lazy = %s)", lazy),
      "kept <- tidyr::drop_na(d, id)"
    ), baseline = baseline)
  }
  eager <- run(FALSE)
  lazy <- run(TRUE)
  expect_true("drop_na" %in% pl_codes(eager))
  expect_true("drop_na" %in% pl_codes(lazy))
  for (pair in list(list(run(TRUE, eager), "lazy after eager"),
                    list(run(FALSE, lazy), "eager after lazy"))) {
    audit <- pair[[1L]]
    flag <- pl_flag(audit, "drop_na")
    expect_false(isTRUE(flag$new), label = pair[[2L]])
    expect_length(audit$drift$resolved, 0L)
    expect_false(any(grepl("drop_na", vapply(audit$drift$unconfirmed, function(f) f$title,
                                             character(1L)), fixed = TRUE)), label = pair[[2L]])
  }
})

test_that("a column whose type changed is not given as the same in what was not compared", {
  skip_if_not_installed("readr")
  skip_if_no_page()
  before <- pl_run(c("accounts <- readr::read_csv(I('balance\\n12\\n23\\n'), col_types = 'i', lazy = FALSE)",
                     "n <- nrow(accounts)"))
  after <- pl_run(c("accounts <- readr::read_csv(I('balance\\nNA\\nNA\\n'), col_types = 'd', lazy = TRUE)",
                    "n <- nrow(accounts)"), baseline = before)
  table <- Filter(function(t) identical(t$name, "accounts"), after$drift$tables)[[1L]]
  expect_identical(table$retyped[[1L]]$column, "balance")
  expect_identical(vapply(table$unchecked, `[[`, character(1L), "column"), "balance")
  expect_length(table$missing, 0L)
  overview <- pl_text(pl_pages(after)$overview)
  expect_match(overview, "balance integer \u2192 numeric", fixed = TRUE)
  expect_match(overview, "not compared: balance", fixed = TRUE)
  expect_false(grepl("numeric same", overview, fixed = TRUE))
})

test_that("vroom's own reader is asked about its parsing problems as readr is", {
  skip_if_not_installed("vroom")
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("v", "1", "oops", "3"), path)
  read <- sprintf("vroom::vroom('%s', delim = ',', col_types = 'd', altrep = %%s, show_col_types = FALSE)",
                  gsub("\\\\", "/", path))
  # Read into memory: the count is the count.
  eager <- pl_run(sprintf("d <- suppressWarnings(%s)", sprintf(read, "FALSE")))
  expect_length(eager$notes, 0L)
  expect_identical(pl_named(eager, "d")$diag$problems, 1L)
  expect_match(pl_flag(eager, "parse_problems")$title, "reported 1 parsing problem", fixed = TRUE)
  # Read lazily and summed: the reader has met one, and may hold more.
  for (how in c("pipeline", "tagged")) {
    got <- pl_strict_run(
      c(sprintf("d <- %s", sprintf(read, "TRUE")),
        "total <- suppressWarnings(sum(d$v, na.rm = TRUE))"),
      how, warn = 1
    )
    expect_identical(got$total, 4, label = how)
    flag <- pl_flag(got$audit, "parse_problems")
    expect_match(flag$title, "at least 1 parsing problem", fixed = TRUE, label = how)
    node <- Filter(function(n) identical(n$class, "read"), got$audit$nodes)[[1L]]
    expect_true(pl_ne(node$diag$problems), label = how)
    expect_identical(node$diag$met_problems, 1L, label = how)
  }
  # Read lazily and never read: none met is not none.
  idle <- pl_run(c(sprintf("d <- %s", sprintf(read, "TRUE")), "n <- nrow(d)"))
  expect_false("parse_problems" %in% pl_codes(idle))
  expect_true(pl_ne(pl_named(idle, "d")$diag$problems))
})

test_that("one script on one file, read lazily and read into memory, is not told apart as better or worse", {
  skip_if_not_installed("readr")
  skip_if_not_installed("vroom")
  skip_if_not_installed("tidyr")
  # Whatever the audit could not examine of a lazy read, it may not make a
  # change of: nothing of the earlier run is gone, and nothing is new.
  wide <- function(lazy) {
    sprintf(paste0("d <- readr::read_csv(I(paste0('id,amt,txt\\n', paste(1:100, c(NA, NA, 3:100), ",
                   "sprintf('t%%d', rep(1:50, 2)), sep = ',', collapse = '\\n'), '\\n')), ",
                   "col_types = 'ddc', lazy = %s)"), lazy)
  }
  small <- function(lazy) {
    sprintf(paste0("s <- readr::read_csv(I('id,txt,amt\\n1,a,10\\n1,a,10\\nNA,n/a,x\\n4, A ,3\\n'), ",
                   "col_types = 'dcc', lazy = %s)"), lazy)
  }
  scripts <- list(
    rows = function(lazy) c(
      wide(lazy), "kept <- dplyr::filter(d, amt > 50)", "first <- dplyr::distinct(d, txt, .keep_all = TRUE)",
      "full <- tidyr::drop_na(d)", "some <- tidyr::drop_na(d, amt)", "top <- dplyr::slice_head(d, n = 10)"
    ),
    columns = function(lazy) c(
      small(lazy), "num <- suppressWarnings(dplyr::mutate(s, amt = as.numeric(amt)))",
      "filled <- tidyr::replace_na(s, list(txt = 'none'))", "total <- dplyr::summarise(num, t = sum(amt, na.rm = TRUE))",
      "counted <- dplyr::count(s, txt)", "wider <- dplyr::mutate(s, big = id * 2)"
    ),
    joins = function(lazy) c(
      small(lazy), "other <- data.frame(id = c(1, 4, 9), w = 1:3)",
      "j1 <- dplyr::left_join(s, other, by = 'id', relationship = 'many-to-many')",
      "j2 <- dplyr::inner_join(other, s, by = 'id', relationship = 'many-to-many')",
      "j3 <- merge(s, other, by = 'id')", "j4 <- dplyr::anti_join(other, s, by = 'id')",
      "both <- dplyr::bind_rows(s, s)"
    ),
    used = function(lazy) c(
      small(lazy), "n <- sum(s$id, na.rm = TRUE)", "kept <- dplyr::filter(s, id > 0)",
      "sorted <- dplyr::arrange(s, txt)", "picked <- dplyr::select(sorted, txt, id)"
    ),
    # A table that never gets a name, from data that is no file.
    nameless = function(lazy) sub("^s <- (.*)$", "n <- nrow(\\1)", small(lazy))
  )
  keys <- list(d = "id", s = "id")
  for (name in names(scripts)) {
    eager <- pl_run(scripts[[name]](FALSE), keys = keys)
    lazy <- pl_run(scripts[[name]](TRUE), keys = keys)
    expect_length(lazy$notes, 0L)
    expect_true(length(eager$flags) > 0L, label = name)
    for (pair in list(list(pl_run(scripts[[name]](TRUE), keys = keys, baseline = eager), "lazy after eager"),
                      list(pl_run(scripts[[name]](FALSE), keys = keys, baseline = lazy), "eager after lazy"))) {
      audit <- pair[[1L]]
      label <- paste(name, pair[[2L]])
      titles <- function(fs) paste(vapply(fs, function(f) f$title, character(1L)), collapse = " / ")
      expect_identical(titles(audit$drift$resolved), "", label = label)
      fresh <- Filter(function(f) isTRUE(f$new), audit$flags)
      expect_identical(titles(fresh), "", label = label)
      changes <- Filter(function(f) identical(f$area, "drift"), audit$flags)
      expect_identical(titles(changes), "", label = label)
      status <- vapply(audit$drift$tables, function(t) t$status, character(1L))
      expect_true(all(status == "compared"), label = label)
    }
  }
})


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


# -- When two checks are the same check ---------------------------------------
#
# A finding that one run has and the other lacks is new, or gone, only if the
# other run made the same check at the same step.

# What a comparison with an earlier run says of the findings: the codes of
# those it calls new and of those it says were not checked before, and how many
# of the earlier run it says are gone, and how many could not be looked for.
# `but` names a table that is left out.
pl_compared <- function(audit, but = NULL) {
  of <- function(findings) Filter(function(f) !isTRUE(f$table %in% but), findings)
  marked <- function(mark) {
    hits <- Filter(function(f) isTRUE(f[[mark]]), of(audit$flags))
    sort(vapply(hits, `[[`, character(1L), "code"))
  }
  list(new = marked("new"), not_before = marked("not_checked_before"),
       gone = length(of(audit$drift$resolved)), open = length(of(audit$drift$unconfirmed)))
}
pl_says <- function(new = character(), not_before = character(), gone = 0L, open = 0L) {
  list(new = new, not_before = not_before, gone = gone, open = open)
}

# Runs a script in a folder of its own that has the files `files`, each given
# by its lines: a file that was read lazily cannot be written again on Windows.
# A file is as old as in another run when the same is in it, and is not otherwise.
pl_run_on <- function(files, lines, baseline = NULL, ...) {
  force(baseline)
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  for (name in names(files)) {
    writeLines(files[[name]], file.path(dir, name))
    age <- strtoi(substr(rlang::hash(files[[name]]), 1L, 6L), 16L)
    Sys.setFileTime(file.path(dir, name), as.POSIXct("2026-01-01", tz = "UTC") + age)
  }
  pl_in_dir(dir, pl_run(lines, baseline = baseline, ...))
}

# The audit of a script on such files. A comparison takes several of them, and other
# ones take the same again.
pl_audits <- new.env(parent = emptyenv())
pl_audit_of <- function(files, lines, keys = NULL) {
  key <- rlang::hash(list(files, lines, keys, tidyaudit:::.pl_default_opts()))
  if (is.null(pl_audits[[key]])) {
    audit <- pl_run_on(files, lines, keys = keys)
    expect_length(audit$notes, 0L)
    assign(key, audit, envir = pl_audits)
  }
  pl_audits[[key]]
}

# What pl_compared() says of an audit next to an earlier one, compared as they are at
# the end of a run that is given a baseline (.pl_result()).
pl_next_to <- function(audit, baseline, but = NULL) {
  audit$drift <- tidyaudit:::.pl_drift(audit, baseline)
  audit$flags <- tidyaudit:::.pl_flags(audit)
  marked <- tidyaudit:::.pl_mark_new(audit, baseline)
  audit$drift[c("resolved", "unconfirmed")] <- marked[c("resolved", "unconfirmed")]
  audit$flags <- marked$flags
  pl_compared(audit, but)
}

# Expects what is said of the run of the script `after` next to that of `before`,
# each on files of its own, when what is `LAZY` in them is read lazily in both
# runs, in the later one, in the earlier one, and in none: that nothing is new,
# or gone, or not known to be, unless it is given.
pl_expect_ways <- function(before, after, files, both_lazy = pl_says(), later_lazy = pl_says(),
                           earlier_lazy = pl_says(), both_full = pl_says(), files_after = files,
                           keys = NULL, label = NULL) {
  run <- function(lines, files) {
    lapply(c(lazy = "TRUE", full = "FALSE"), function(lazy) {
      pl_audit_of(files, gsub("LAZY", lazy, lines), keys)
    })
  }
  first <- run(before, files)
  then <- run(after, files_after)
  said <- function(one, other) pl_next_to(then[[other]], first[[one]], but = c("cfg", "path"))
  expect_identical(
    list("lazy, then lazy" = said("lazy", "lazy"), "full, then lazy" = said("full", "lazy"),
         "lazy, then full" = said("lazy", "full"), "full, then full" = said("full", "full")),
    list("lazy, then lazy" = both_lazy, "full, then lazy" = later_lazy,
         "lazy, then full" = earlier_lazy, "full, then full" = both_full),
    label = paste("what is said of", label), expected.label = "what is given"
  )
}

# pl_expect_ways() for cases in which the comparison of two full runs (`full`) is
# what the other ones say too, unless they are given.
pl_ways <- function(label, before, after, files, full = pl_says(), lazy = full, later = full,
                    earlier = full, files_after = files, keys = NULL) {
  pl_expect_ways(before, after, files, lazy, later, earlier, full, files_after, keys, label)
}

# The same script with its tables read by base R, which keeps nothing of the path that it was
# given: which file it was is not known then, when the path was not in memory.
pl_by_base <- function(lines) {
  tables <- !grepl("cfg.csv", lines, fixed = TRUE)
  lines[tables] <- sub("readr::read_csv\\((.*), col_types = 'ddc', lazy = (LAZY|FALSE)\\)",
                       "utils::read.csv(\\1, colClasses = c('numeric', 'numeric', 'character'))",
                       lines[tables])
  lines
}

# pl_ways() for scripts that take the paths of their tables from a file which is read lazily or
# not. A reader that keeps its path says which file each table is of, so that every comparison
# says what the one of two full runs does. By base R `unsure` is said, when it is given.
pl_by_path <- function(label, before, after, files, full = pl_says(), unsure = NULL,
                       files_after = files) {
  pl_ways(label, before, after, files, full, files_after = files_after)
  if (is.null(unsure)) return(invisible(NULL))
  pl_ways(paste(label, "by base R"), pl_by_base(before), pl_by_base(after), files, full, unsure,
          unsure, unsure, files_after)
}

# The lines of a file, and a line of a script that reads one into a table.
pl_rows <- function(txt, v = seq_along(txt), id = seq_along(txt)) {
  c("id,v,txt", paste(id, v, txt, sep = ","))
}
pl_reads <- function(name, path = sprintf("'%s.csv'", name), lazy = "LAZY") {
  sprintf("%s <- readr::read_csv(%s, col_types = 'ddc', lazy = %s)", name, path, lazy)
}

# pl_ways() for a script that is run twice on files with a problem that both runs
# would find: when one of them did not look for it, it is not known to be new, or
# gone, each of the `n` times it is raised.
pl_unseen <- function(label, lines, files, code = "na_words", n = 1L) {
  pl_ways(label, lines, lines, files, later = pl_says(open = n),
          earlier = pl_says(not_before = rep(code, n)))
}

# What is said of the run of the script `after` next to that of `before` when both
# read everything.
pl_in_full <- function(before, after, files, files_after = files, keys = NULL) {
  run <- function(lines, files, baseline = NULL) {
    pl_run_on(files, gsub("LAZY", "FALSE", lines), baseline, keys = keys)
  }
  pl_compared(run(after, files_after, run(before, files)))
}

# What a run that read everything finds in `then` and the other run, which looked
# at nothing but what `lines` made of the same tables, has nothing on: the codes
# that are said to be new, and to be gone the other way round (`known`), and those
# that are not known to be (`open`).
pl_says_above <- function(read, lines, files, worse, keys = NULL) {
  run <- function(lines, files, lazy, baseline = NULL) {
    pl_run_on(files, gsub("LAZY", lazy, lines), baseline, keys = keys)
  }
  there <- pl_compared(run(read, worse, FALSE, run(c(read, lines), files, TRUE)))
  back <- pl_compared(run(c(read, lines), files, TRUE, run(read, worse, FALSE)))
  expect_identical(back[c("gone", "open")],
                   list(gone = length(there$new), open = length(there$not_before)),
                   label = paste("the other way round:", lines))
  list(known = there$new, open = there$not_before)
}

test_that("a finding is set against what the other run says of the same step", {
  skip_if_not_installed("readr")
  clean <- "id,txt,val\\n1,a,5\\n2,b,6\\n3,c,7\\n4,a,8\\n"
  words <- sub("2,b", "2,n/a", clean, fixed = TRUE)
  gaps <- sub("c,7", "c,NA", clean, fixed = TRUE)
  noted <- "id,txt,val,note\\n1,a,5,x\\n2,b,6,n/a\\n3,c,7,y\\n4,a,8,x\\n"
  run <- function(how, baseline = NULL) {
    pl_run(c(
      sprintf("d <- readr::read_csv(I('%s'), col_types = '%s', lazy = %s)", how$data,
              if (identical(how$data, noted)) "dcdc" else "dcd", how$lazy),
      how$steps
    ), baseline = baseline)
  }
  is <- function(data, lazy, steps = "n <- nrow(d)") list(data = data, lazy = lazy, steps = steps)
  # Sorting brings the column it sorts by into memory.
  again <- "d <- dplyr::arrange(d, txt)"
  other <- "e <- dplyr::arrange(d, txt)"
  matched <- "e <- dplyr::left_join(d, data.frame(txt = c('a', 'b', 'c'), z = 1:3), by = 'txt')"
  # Two runs, what the second says against the first, and the first against
  # the second.
  cases <- list(
    "it looked there, and found nothing" = list(
      is(clean, TRUE, again), is(words, TRUE, again), pl_says(new = "na_words"), pl_says(gone = 1L)
    ),
    "it had the problem there too, reported further up" = list(
      is(words, TRUE, other), is(words, FALSE, other), pl_says(), pl_says()
    ),
    "it did not look" = list(
      is(words, TRUE), is(words, FALSE), pl_says(not_before = "na_words"), pl_says(open = 1L)
    ),
    "it has no such step" = list(
      is(gaps, FALSE), is(gaps, FALSE, "k <- dplyr::filter(d, val > 4)"),
      pl_says(new = "filter_na"), pl_says(gone = 1L)
    ),
    "it has no such step, and did not look at the one above" = list(
      is(words, TRUE), is(words, TRUE, other), pl_says(not_before = "na_words"), pl_says(open = 1L)
    ),
    "it has no such step, and had the problem at the one above" = list(
      is(words, FALSE), is(words, TRUE, other), pl_says(), pl_says()
    ),
    # The other table of the join was looked at, and has nothing to do with it.
    "it has no such step, and did not look at one of the two above" = list(
      is(words, TRUE), is(words, TRUE, matched),
      pl_says(new = "join_unmatched", not_before = "na_words"), pl_says(gone = 1L, open = 1L)
    ),
    "it has no such column" = list(
      is(clean, FALSE), is(noted, FALSE), pl_says(new = "na_words"), pl_says(gone = 1L)
    ),
    "it has no such column, and did not look at the others" = list(
      is(clean, TRUE), is(noted, FALSE), pl_says(new = "na_words"), pl_says(gone = 1L)
    )
  )
  for (name in names(cases)) {
    case <- cases[[name]]
    first <- run(case[[1L]])
    second <- run(case[[2L]])
    expect_identical(pl_compared(run(case[[2L]], first)), case[[3L]], label = name)
    expect_identical(pl_compared(run(case[[1L]], second)), case[[4L]],
                     label = paste(name, "(the other way round)"))
  }
})

test_that("a finding that rests on less than it could is new, or gone, like any other", {
  skip_if_not_installed("readr")
  # What each step did is known whether or not the columns were in memory:
  # that rows were dropped, and not from which columns they were missing, or
  # whether they differed. Of the cells that do not parse only those are known
  # that the reader has met.
  good <- "id,val\\n1,5\\n2,6\\n3,7\\n4,8\\n5,9\\n6,10\\n"
  bad <- "id,val\\n1,5\\n2,NA\\n3,7\\n1,8\\n5,oops\\n6,10\\n"
  run <- function(data, lazy, baseline = NULL) {
    pl_run(c(sprintf("d <- readr::read_csv(I('%s'), col_types = 'dd', lazy = %s)", data, lazy),
             "e <- tidyr::drop_na(d, val)", "u <- dplyr::distinct(d, id, .keep_all = TRUE)"),
           baseline = baseline)
  }
  skip_if_not_installed("tidyr")
  steps <- c("distinct_arbitrary", "drop_na")
  # The script is warned of what does not parse, which is a finding too.
  said <- function(...) {
    audit <- run(...)
    audit$flags <- Filter(function(f) !identical(f$code, "warning"), audit$flags)
    pl_compared(audit)
  }
  for (before in c(TRUE, FALSE)) for (now in c(TRUE, FALSE)) {
    label <- sprintf("lazy = %s, then %s", before, now)
    clean <- run(good, before)
    dirty <- run(bad, before)
    # A file read lazily was not asked for all it holds.
    expected <- if (before) {
      pl_says(new = steps, not_before = "parse_problems")
    } else {
      pl_says(new = c(steps, "parse_problems"))
    }
    expect_identical(said(bad, now, clean), expected, label = label)
    expected <- if (now) pl_says(gone = 2L, open = 1L) else pl_says(gone = 3L)
    expect_identical(said(good, now, dirty), expected, label = label)
    expect_identical(said(bad, now, dirty), pl_says(), label = label)
  }
})

test_that("a table is looked at whatever the step that made it was given", {
  skip_if_not_installed("readr")
  # The reader is told by a vector that is not in memory which words stand for a
  # missing value. How it took them is not known, and what is in its table is.
  run <- function(value, baseline = NULL) {
    pl_run_on(list(d.csv = c("id,txt", "1,a", paste0("2,", value), "3,c")), c(
      "words <- readr::read_csv(I('w\\nnone\\n'), col_types = 'c', lazy = TRUE)$w",
      "d <- readr::read_csv('d.csv', na = words, show_col_types = FALSE)"
    ), baseline)
  }
  clean <- run("b")
  given <- Filter(function(u) identical(u$kind, "given"), clean$unchecked)
  expect_identical(vapply(given, `[[`, character(1L), "table"), "d")
  expect_identical(pl_compared(run("n/a", clean)), pl_says(new = "na_words"))
  expect_identical(pl_compared(run("b", run("n/a"))), pl_says(gone = 1L))
})

test_that("a finding goes by another name in a run that could say less of the step", {
  skip_if_not_installed("readr")
  # Whether distinct() keeps the other columns decides what is said of the rows
  # it drops. Here a flag says it, which is not looked at when what it carries
  # is not in memory.
  run <- function(lazy, baseline = NULL) {
    pl_run(c(sprintf("why <- readr::read_csv(I('why\\nall\\n'), col_types = 'c', lazy = %s)$why", lazy),
             "keep <- structure(TRUE, why = why)",
             "x <- data.frame(id = c(1, 1, 2), v = c('a', 'b', 'c'))",
             "u <- dplyr::distinct(x, id, .keep_all = keep)"), baseline = baseline)
  }
  full <- run(FALSE)
  less <- run(TRUE)
  expect_identical(pl_codes(full), "distinct_arbitrary")
  expect_identical(pl_codes(less), "distinct")
  expect_identical(pl_compared(run(TRUE, full)), pl_says(open = 1L))
  expect_identical(pl_compared(run(FALSE, less)), pl_says(not_before = "distinct_arbitrary"))
  expect_identical(pl_compared(run(TRUE, less)), pl_says())
})

test_that("a file is known in another run by where it is, or was from where the run began", {
  root <- pl_dir()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  for (place in c("here", "there")) {
    dir.create(file.path(root, place, "data"), recursive = TRUE)
    writeLines(c("id,txt", "1,a", "2,n/a", "3,c"), file.path(root, place, "data", "north.csv"))
    writeLines(c("id,txt", "4,a", "5,b", "6,-"), file.path(root, place, "data", "south.csv"))
  }
  # One loop over the same two files, each with a problem of its own.
  run <- function(place, files, baseline = NULL, read = "read.csv(f)") {
    force(baseline)
    pl_in_dir(file.path(root, place), pl_run(c(
      paste("files <-", files),
      sprintf("all <- lapply(files, function(f) %s |> dplyr::mutate(z = id * 2)) |> dplyr::bind_rows()", read)
    ), baseline = baseline))
  }
  as_given <- "list.files('data', full.names = TRUE)"
  in_full <- "list.files(normalizePath('data'), full.names = TRUE)"
  fetched <- "vapply(%s, function(f) { to <- %s; file.copy(f, to, overwrite = TRUE); to }, '')"
  cases <- list(
    "a path written another way" = list(c("here", as_given), c("here", "list.files('./data/', full.names = TRUE)")),
    "a path in full" = list(c("here", as_given), c("here", in_full)),
    "a project that was moved" = list(c("here", in_full), c("there", in_full)),
    "a project that was moved, and a path in full" = list(c("here", as_given), c("there", in_full)),
    "a run from another place" = list(
      c("here", as_given), c("there", sprintf("list.files('%s', full.names = TRUE)", file.path(root, "here", "data")))
    ),
    "a temporary file each" = list(
      c("here", sprintf(fetched, as_given, "tempfile(fileext = '.csv')")),
      c("here", sprintf(fetched, as_given, "tempfile(fileext = '.csv')"))
    ),
    "a temporary directory" = list(
      c("here", sprintf(fetched, as_given, "file.path({ dir.create(to <- tempfile('a')); to }, basename(f))")),
      c("here", sprintf(fetched, sprintf("rev(%s)", as_given), "file.path({ dir.create(to <- tempfile('a')); to }, basename(f))"))
    )
  )
  said <- function(...) {
    said <- pl_compared(run(...))
    said$new <- setdiff(said$new, "absolute_paths")
    said
  }
  for (name in names(cases)) {
    first <- do.call(run, as.list(cases[[name]][[1L]]))
    expect_length(Filter(function(f) f$code == "na_words", first$flags), 2L)
    expect_identical(do.call(said, c(as.list(cases[[name]][[2L]]), list(baseline = first))), pl_says(), label = name)
  }
  # A connection has no such place. One more of them leaves the others alone.
  connected <- "read.csv(file(f), colClasses = c('numeric', 'character'))"
  one_more <- paste0("local({ first <- read.csv(file('data/north.csv'), nrows = 1)\n", as_given, " })")
  expect_identical(said("here", one_more, run("here", as_given, read = connected), connected)$gone, 0L)
})

test_that("what was read is not taken for the same when it is not known what it was", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  tables <- list(north = data.frame(id = 1:3, txt = c("a", "n/a", "c")),
                 south = data.frame(id = 4:6, txt = c("a", "b", "unknown")))
  types <- "colClasses = c('numeric', 'character')"
  # Each read of a file, and whether its call says which one that is.
  reads <- list(
    connection = list(paste0("%1$s <- read.csv(file('%2$s.csv'), ", types, ")"), TRUE),
    variable = list(paste0("con <- file('%2$s.csv')\n%1$s <- read.csv(con, ", types, ")"), FALSE),
    temporary = list(paste0("to <- tempfile()\nfile.copy('%2$s.csv', to)\n%1$s <- read.csv(to, ", types, ")"), FALSE)
  )
  for (name in names(tables)) {
    utils::write.csv(tables[[name]], file.path(dir, paste0(name, ".csv")), row.names = FALSE)
    if (rlang::is_installed("arrow")) {
      # The path is made by a function of the script's, and is not worked out
      # again. Nor is the text examined when it is read, but one step on.
      getExportedValue("arrow", "write_parquet")(tables[[name]], file.path(dir, paste0(name, ".parquet")))
      reads$path <- list("%1$s <- arrow::read_parquet(at('%2$s.parquet')) |> tidyr::drop_na(txt)", TRUE)
    }
  }
  run <- function(read, table, file, baseline = NULL) {
    force(baseline)
    pl_in_dir(dir, pl_run(c("at <- function(f) f", sprintf(read, table, file)), baseline = baseline))
  }
  said <- function(...) {
    said <- pl_compared(run(...))
    said$new <- setdiff(said$new, "absolute_paths")
    said
  }
  other <- pl_says(new = "na_words", gone = 1L)
  for (name in names(reads)) {
    read <- reads[[name]][[1L]]
    first <- run(read, "north", "north")
    expect_identical(said(read, "south", "south", first), other, label = name)
    # The same data by another name, and other data by the same name.
    expect_identical(said(read, "south", "north", first), if (reads[[name]][[2L]]) pl_says() else other,
                     label = paste(name, "of the same data"))
    expect_identical(said(read, "north", "south", first), pl_says(), label = paste(name, "by the same name"))
  }
})

test_that("a table by another name is the same one only if it came from the same place", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  rows <- data.frame(id = 1:6, txt = c("a", "n/a", "c", "a", "b", "unknown"))
  utils::write.csv(rows, file.path(dir, "both.csv"), row.names = FALSE)
  saveRDS(list(north = rows[1:3, ], south = rows[4:6, ]), file.path(dir, "both.rds"))
  part <- paste("read.csv('both.csv', header = FALSE, col.names = c('id', 'txt'),",
                "colClasses = c('numeric', 'character'), nrows = 3, skip = ")
  said <- function(first, second) {
    pl_compared(pl_in_dir(dir, pl_run(second, baseline = pl_run(first))))
  }
  other <- pl_says(new = "na_words", gone = 1L)
  # A file can hold more than one table, as a workbook does.
  expect_identical(said(paste("north <-", part, "1)"), paste("south <-", part, "4)")), other)
  expect_identical(said(paste("north <-", part, "1)"), paste("n <-", part, "1)")), pl_says())
  expect_identical(said(c("from <- 1", paste("north <-", part, "from)")), c("from <- 4", paste("south <-", part, "from)"))),
                   other)
  # Read with something else, and by a path that is a variable.
  expect_identical(
    said(c("p <- 'both.csv'", "both <- read.csv(p, stringsAsFactors = FALSE)"),
         c("p <- 'both.csv'", "b <- read.table(file = p, header = TRUE, sep = ',')")), pl_says()
  )
  # Of `try()` the audit knows no more than that it was called.
  tried <- c("both <- read.csv('both.csv')", "%s <- try(both[both$txt == '%s', ])")
  expect_identical(said(sprintf(tried, "e", "x"), sprintf(tried, "k", "y")), pl_says(new = "empty_result", gone = 1L))
  # The name of a table is not its name everywhere in the code.
  list_of <- "all <- readRDS('both.rds')"
  expect_identical(said(c(list_of, "north <- all$north"), c(list_of, "south <- all$south")), other)
  expect_identical(said(c(list_of, "north <- all[['north']]"), c(list_of, "south <- all[['south']]")), other)
  picked <- c("both <- read.csv('both.csv')", "%1$s <- both[both$txt == '%1$s', ]")
  expect_identical(said(sprintf(picked, "north"), sprintf(picked, "south")), pl_says(new = "empty_result", gone = 1L))
})

# Whether two steps that were given no table made theirs of the same data, by
# their calls and the files.
pl_same_source <- function(a, b, file = "a.xlsx", other = file, reads = TRUE) {
  step <- function(call, file) {
    known <- !startsWith(file, "<") || file == "<unread>"
    list(source = tidyaudit:::.pl_source_of(call, reads, known), file = file,
         moved = "", lone = FALSE, path = "", unread = file == "<unread>", loose = FALSE, given = "")
  }
  tidyaudit:::.pl_same_source(step(a, file), step(b, other))
}

test_that("two calls read the same if they name the same part of a file, or say it all", {
  same <- pl_same_source
  alike <- list(
    c("read.csv('a.csv')", "readr::read_csv(p, show_col_types = FALSE)"),
    c("read_csv(p, col_types = types)", "read_csv(col_types = types, file = p)"),
    c("readxl::read_excel(p, sheet = 'n')", "read_xlsx(p, na = '-', sheet = \"n\")"),
    c("read_excel(path = p, 'n')", "read_excel(p, 'n')")
  )
  apart <- list(
    c("read_excel(p, sheet = 'n')", "read_excel(p, sheet = 's')"),
    c("read_excel(p, 'n')", "read_excel(p, 's')"),
    c("read_excel(path = p, 'n')", "read_excel(path = p, 's')"),
    c("read_excel(p, sheet = s)", "read_excel(p, sheet = s)"),
    c("read.csv(p, nrows = 3)", "read.csv(p, nrows = 3, skip = 4)"),
    c("read.csv(p, ...", "read.csv(p, ...")
  )
  for (calls in alike) expect_true(same(calls[[1L]], calls[[2L]]), label = paste(calls, collapse = " and "))
  for (calls in apart) expect_false(same(calls[[1L]], calls[[2L]]), label = paste(calls, collapse = " and "))
  expect_false(same("read.csv(p)", "read.csv(p)", "a.csv", "b.csv"))
  # It is not known which file it was.
  expect_true(same("read.csv(gzfile('a.gz'))", "utils::read.csv(gzfile('a.gz'))", "<gzfile>"))
  expect_false(same("read.csv(gzfile('a.gz'))", "read.csv(gzfile('b.gz'))", "<gzfile>"))
  expect_false(same("read.csv(con)", "read.csv(con)", "<file>"))
})

test_that("a table sorted by base R is known by its call", {
  sorts <- function(call) .pl_sorts(list(call = call))
  expect_true(sorts("d[order(d$v), ]"))
  expect_true(sorts("d[order(d$v, d$id, decreasing = TRUE), , drop = FALSE]"))
  # Next to the rows it can say which columns there are, and what is in them.
  other <- c("d[order(v), list(txt = note)]", "d[order(names(d))]", "d[d$v > 1, ]", "d[order, ]",
             "d[c(1, 1, 2), ][order(d$v), ]", "head(d[order(d$v), ])", "sort_by()")
  for (call in other) expect_false(sorts(call), label = call)
})

test_that("two steps are not told apart by what one of the runs does not know", {
  # NA where it cannot be told: a value that is not shown, and a path that was
  # not read.
  text <- tidyaudit:::.pl_same_text
  expect_true(text("f(x, `<value>`)", "f(x, `<value>`)"))
  for (other in c("f(x, 1)", "f(x, \"a\")", "f(x, c(1, 2))", "f(x, -1)", "f(x, c(1, `<value>`))")) {
    expect_identical(text(other, "f(x, `<value>`)"), NA)
    expect_identical(text("f(x, `<value>`)", other), NA)
  }
  for (other in c("f(y, 1)", "f(x, g(1))", "f(x, 1, 2)", "f(x, n = 1)", "g(x, 1)", NA)) {
    expect_false(text(other, "f(x, `<value>`)"))
  }
  expect_false(text("f(x, 1)", "f(x, 2)"))
  # Of a call that is not shown to its end.
  expect_identical(text("f(x, `<value>`, 1, \u2026", "f(x, 'a', 1, 2, \u2026"), NA)
  same <- pl_same_source
  expect_identical(same("read.csv(p)", "read.csv(p)", "a.csv", "<unread>"), NA)
  expect_identical(same("read.csv(p)", "read_csv(q)", "<unread>", "<unread>"), NA)
  expect_identical(same("read.csv(p, skip = 1)", "read.csv(p, skip = `<value>`)", "a.csv", "a.csv"), NA)
  expect_identical(same("read.csv(p, skip = `<value>`)", "read.csv(p, skip = `<value>`)", "a.csv", "a.csv"), NA)
  expect_false(same("read.csv(p, skip = 1)", "read.csv(p, skip = `<value>`)", "a.csv", "b.csv"))
  expect_false(same("read.csv(p)", "read.csv(p, skip = 2)", "a.csv", "<unread>"))
  expect_identical(same("tibble(a = `<value>`)", "tibble(a = 1)", "", "", FALSE), NA)
})

test_that("a file that took the place of another in a loop is a new one, looked at or not", {
  skip_if_not_installed("readr")
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  for (i in 1:4) {
    writeLines(c("id,txt", paste0(i, "1,a"), paste0(i, if (i == 4) "2,n/a" else "2,b")), file.path(dir, paste0(i, ".csv")))
  }
  run <- function(files, lazy, baseline = NULL) {
    force(baseline)
    pl_in_dir(dir, pl_run(c(
      sprintf("files <- paste0(c(%s), '.csv')", paste(files, collapse = ", ")),
      sprintf("all <- lapply(files, function(f) readr::read_csv(f, col_types = 'dc', lazy = %s)) |> dplyr::bind_rows()", lazy),
      "all <- dplyr::arrange(all, txt)"
    ), baseline = baseline))
  }
  for (lazy in list(c(FALSE, FALSE), c(TRUE, FALSE), c(FALSE, TRUE))) {
    label <- paste(ifelse(lazy, "lazy", "eager"), collapse = " then ")
    expect_identical(pl_compared(run(c(1, 4, 3), lazy[[2L]], run(1:3, lazy[[1L]]))), pl_says(new = "na_words"), label = label)
    expect_identical(pl_compared(run(1:3, lazy[[2L]], run(c(1, 4, 3), lazy[[1L]]))), pl_says(gone = 1L), label = label)
  }
})

test_that("a problem met again further down is not taken for one in another table's column", {
  skip_if_not_installed("readr")
  # The status of a client is dropped before the join, and not looked at when
  # the file is read lazily. That of an order is met again after the join.
  run <- function(status, lazy, baseline = NULL) {
    files <- list(
      orders.csv = c("id,client,status", "1,c1,paid", "2,c2,n/a", "3,c1,open"),
      clients.csv = c("client,status,segment", "c1,active,a", sprintf("c2,%s,b", status))
    )
    pl_run_on(files, c(
      sprintf("orders <- readr::read_csv('orders.csv', col_types = 'dcc', lazy = %s)", lazy),
      sprintf("clients <- readr::read_csv('clients.csv', col_types = 'ccc', lazy = %s)", lazy),
      "sorted <- dplyr::arrange(orders, status)",
      "all <- dplyr::left_join(sorted, dplyr::select(clients, client, segment), by = 'client')"
    ), baseline)
  }
  said <- function(status, lazy, before) pl_compared(run(status, lazy, before))
  expect_identical(said("n/a", FALSE, run("closed", FALSE)), pl_says(new = "na_words"))
  expect_identical(said("closed", FALSE, run("n/a", FALSE)), pl_says(gone = 1L))
  # That of an order was looked at when the orders were sorted.
  expect_identical(said("n/a", FALSE, run("closed", TRUE)), pl_says(not_before = "na_words"))
  expect_identical(said("closed", TRUE, run("n/a", FALSE)), pl_says(open = 1L))
})

test_that("a problem that may have come from any of several tables is not said to be an old one", {
  skip_if_not_installed("readr")
  run <- function(bad, lazy, steps = NULL, baseline = NULL) {
    files <- lapply(1:2, function(i) c("id,status", "1,paid", if (i %in% bad) "2,n/a" else "2,void", "3,open"))
    read <- sprintf("m%1$d <- readr::read_csv('m%1$d.csv', col_types = 'dc', lazy = %2$s)", 1:2, lazy)
    pl_run_on(stats::setNames(files, c("m1.csv", "m2.csv")), c(read, steps), baseline)
  }
  stacked <- c("all <- dplyr::bind_rows(m1, m2)", "all <- dplyr::arrange(all, status)")
  # The earlier run looked at each table, and this one at what became of them.
  said <- function(before, now, steps) pl_compared(run(now, TRUE, steps, run(before, FALSE)))
  expect_identical(said(1:2, 1:2, stacked), pl_says(open = 2L))
  expect_identical(said(0, 2, stacked), pl_says(new = "na_words"))
  # The first file is the same as it was, or it is not and the second has it now.
  expect_identical(said(1, 1, stacked), pl_says(open = 1L))
  expect_identical(said(1, 2, stacked), pl_says(not_before = "na_words", open = 1L))
  # Of one table it is known, through any number of steps that did not look: what
  # is there after them was there before.
  one <- c("a <- dplyr::arrange(m1, id)", "a <- dplyr::mutate(a, k = id)", "a <- dplyr::filter(a, id > 1)",
           "a <- dplyr::arrange(a, status)")
  expect_identical(said(1, 1, one), pl_says())
  expect_identical(said(0, 1, one), pl_says(new = "na_words"))
})

test_that("a file whose read was cut off was not looked at", {
  skip_if_not_installed("readr")
  # A handler of the script's ends the read when a value does not parse: at
  # once when the file is read into memory, and later, or never, when it is
  # read lazily.
  read <- function(lazy, instead = "NULL") {
    sprintf("d <- tryCatch(readr::read_csv('a.csv', col_types = 'dcd', lazy = %s), warning = function(w) %s)",
            lazy, instead)
  }
  run <- function(line, value, baseline = NULL) {
    pl_run_on(list(a.csv = c("id,txt,v", "1,a,1", paste0("2,n/a,", value), "3,b,3")),
              c(line, "e <- if (is.data.frame(d)) dplyr::arrange(d, txt)"), baseline)
  }
  again <- "readr::read_csv('a.csv', col_types = 'dcc')"
  inline <- function(name, value, lazy) {
    sub("'a.csv'", sprintf("I('id,txt,v\\n1,a,1\\n2,%s,%s\\n')", if (name == "d") "n/a" else "b", value),
        sub("^d", name, read(lazy)), fixed = TRUE)
  }
  cases <- list(
    "the same file, read another way" = list(
      list(read(FALSE), "x"), list(read(TRUE), "x"), pl_says(not_before = "na_words"), pl_says(open = 1L)
    ),
    "a value that parses no longer" = list(
      list(read(FALSE), "2"), list(read(FALSE), "x"), pl_says(open = 1L), pl_says(not_before = "na_words")
    ),
    "a file that was read after all" = list(
      list(read(FALSE), "2"), list(read(FALSE, again), "x"), pl_says(), pl_says()
    ),
    "another file, which is not there" = list(
      list("d <- tryCatch(readr::read_csv('none.csv'), error = function(e) NULL)", "2"),
      list(read(FALSE), "2"), pl_says(new = "na_words"), pl_says(gone = 1L)
    ),
    "a step that is gone, after a file that was read after all" = list(
      list(c(read(FALSE), "g <- dplyr::mutate(d, note = ifelse(id == 3, 'n/a', txt))"), "2"),
      list(read(FALSE, again), "x"), pl_says(gone = 1L), pl_says(new = "na_words")
    ),
    "a file that is no longer read, and that a step failed to write" = list(
      list(read(FALSE), "2"),
      list("d <- tryCatch(readr::write_csv(data.frame(id = 1), 'a.csv', quote = 'no'), error = function(e) NULL)", "2"),
      pl_says(gone = 1L), pl_says(new = "na_words")
    ),
    "data in the script, beside other data" = list(
      list(c(inline("k", "2", FALSE), inline("d", "x", TRUE)), "2"),
      list(c(inline("k", "2", FALSE), inline("d", "x", FALSE)), "2"),
      pl_says(open = 1L), pl_says(not_before = "na_words")
    )
  )
  for (name in names(cases)) {
    case <- cases[[name]]
    first <- do.call(run, case[[1L]])
    second <- do.call(run, case[[2L]])
    expect_identical(pl_compared(do.call(run, c(case[[2L]], list(baseline = first)))), case[[3L]], label = name)
    expect_identical(pl_compared(do.call(run, c(case[[1L]], list(baseline = second)))), case[[4L]],
                     label = paste(name, "(the other way round)"))
  }
})

test_that("a column that was not examined further up is asked about under the name it had there", {
  skip_if_not_installed("readr")
  read <- function(lazy) {
    sprintf("d <- readr::read_csv(I('id,txt\\n1,a\\n2,n/a\\n3,c\\n4,a\\n'), col_types = 'dc', lazy = %s)", lazy)
  }
  renamed <- "r <- dplyr::rename(d, town = txt)"
  used <- list(
    "sorted" = c(renamed, "e <- dplyr::arrange(r, town)"),
    "renamed twice" = c(renamed, "q <- dplyr::rename(r, city = town)", "e <- dplyr::arrange(q, city)"),
    "in memory by the time it is renamed" = c("o <- order(d$txt)", renamed),
    "in one pipe" = "e <- d |> dplyr::rename(town = txt) |> dplyr::arrange(town)"
  )
  for (name in names(used)) {
    longer <- function(...) pl_run(c(read(TRUE), used[[name]]), ...)
    only <- longer()
    expect_identical(pl_codes(only), "na_words", label = name)
    # The earlier run read the table and did not look, or found the problem under the
    # other name, which two full runs say is another finding; and the other way round.
    unread <- pl_run(read(TRUE))
    full <- pl_run(read(FALSE))
    expect_identical(pl_compared(longer(baseline = unread)), pl_says(not_before = "na_words"), label = name)
    expect_identical(pl_compared(longer(baseline = full)), pl_says(not_before = "na_words"), label = name)
    expect_identical(pl_compared(pl_run(read(TRUE), baseline = only)), pl_says(open = 1L), label = name)
    expect_identical(pl_compared(pl_run(read(FALSE), baseline = only)), pl_says(open = 1L), label = name)
  }
  # One that has none is listed by its place.
  for (name in c("''", "NA")) {
    lines <- c(pl_reads("a"), "a <- as.data.frame(a)", sprintf("names(a)[3] <- %s", name), "s <- a[a$v > 1, ]")
    twice <- c("na_words", "na_words")
    pl_ways(paste("a column called", name), lines, lines, list(a.csv = pl_rows(c("a", "b"))), pl_says(new = twice),
            lazy = pl_says(), later = pl_says(), earlier = pl_says(not_before = twice),
            files_after = list(a.csv = pl_rows(c("a", "n/a"))))
  }
})

test_that("what was not looked at in one version of a table is not held against another", {
  skip_if_not_installed("readr")
  # `d` is not in memory when it is read, and the join reads its key. That the
  # join was not checked in either run cannot be said of the table read first.
  joined <- function(rates, baseline = NULL) {
    pl_run(c("d <- readr::read_csv(I('order,g\\n1,x\\n2,x\\n3,y\\n'), col_types = 'dc', lazy = TRUE)",
             sprintf("k <- readr::read_csv(I('g,rate\\n%s\\n'), col_types = 'cd', lazy = TRUE)", rates),
             "d <- dplyr::left_join(d, k, by = 'g')"), baseline = baseline)
  }
  once <- joined("x,1\\ny,2")
  twice <- joined("x,1\\nx,9\\ny,2", once)
  expect_true(isTRUE(pl_flag(twice, "join_many_to_many")$new))
  back <- joined("x,1\\ny,2", twice)
  expect_length(back$drift$resolved, 1L)
  expect_match(back$drift$resolved[[1L]]$title, "added 2 rows", fixed = TRUE)
  expect_length(back$drift$unconfirmed, 0L)

  # One script on one file: a column first examined at another step is no
  # change, whatever the tables are called.
  sorted <- function(lazy, baseline = NULL) {
    pl_run(c(sprintf(paste0("d <- readr::read_csv(I(paste0('id,amt\\n', paste(40:1, ",
                            "replace(as.character(1:40), c(3, 9), 'N/A'), sep = ',', collapse = '\\n'), ",
                            "'\\n')), col_types = 'dc', lazy = %s)"), lazy),
             "b <- dplyr::arrange(d, amt)", "d <- dplyr::arrange(d, amt, id)"), baseline = baseline)
  }
  eager <- sorted(FALSE)
  lazy <- sorted(TRUE)
  expect_true(length(eager$flags) > 0L && length(lazy$flags) > 0L)
  expect_identical(pl_compared(sorted(TRUE, eager)), pl_says())
  expect_identical(pl_compared(sorted(FALSE, lazy)), pl_says())
})

test_that("in a loop over files a finding is about the table of its own file", {
  skip_if_not_installed("readr")
  # The loop over the files `which`, in some of which `txt` has a word for
  # what is missing.
  run <- function(which, words, lazy, baseline = NULL) {
    files <- lapply(which, function(i) c("id,txt", "1,a", if (i %in% words) "2,n/a" else "2,b", "3,c", "4,a"))
    pl_run_on(stats::setNames(files, sprintf("m%d.csv", which)), c(
      sprintf("for (f in sprintf('m%%d.csv', c(%s))) {", paste(which, collapse = ", ")),
      sprintf("  d <- readr::read_csv(f, col_types = 'dc', lazy = %s)", lazy),
      "  x <- dplyr::arrange(d, txt)", "}"
    ), baseline)
  }
  file_of <- function(audit, f) {
    n <- audit$nodes[[f$node]]
    while (is.null(n$file)) n <- audit$nodes[[n$parents[[1L]]]]
    basename(audit$files[[n$file]]$display)
  }
  for (lazy in c(TRUE, FALSE)) {
    label <- paste("lazy =", lazy)
    # The third file is the last one of the earlier run, and is not of this
    # one: its table has a name of its own in the first only.
    before <- run(1:3, words = 3, lazy)
    expect_identical(pl_compared(run(2:4, words = 3, lazy, before)), pl_says(), label = label)
    # The same files, and a problem one of them had, in another one as well.
    before <- run(1:3, words = 1, lazy)
    after <- run(1:3, words = 1:2, lazy, before)
    expect_identical(pl_compared(after), pl_says(new = "na_words"), label = label)
    fresh <- Filter(function(f) isTRUE(f$new), after$flags)[[1L]]
    expect_identical(file_of(after, fresh), "m2.csv", label = label)
    expect_identical(pl_compared(run(1:3, words = 1, lazy, after)), pl_says(gone = 1L), label = label)
  }
})

test_that("a script that was only written another way has nothing new, and nothing gone", {
  table <- "d <- data.frame(id = 1:6, g = c('a', 'b', 'a', 'b', 'a', 'b'), v = c(1, NA, 3, 4, 5, 6))"
  apart <- c(table, "x <- dplyr::mutate(d, g = ifelse(id == 2, 'n/a', g))", "y <- dplyr::filter(x, id > 1)")
  piped <- c(table, "y <- d |> dplyr::mutate(g = ifelse(id == 2, 'n/a', g)) |> dplyr::filter(id > 1)")
  longer <- append(apart, "z <- dplyr::filter(d, v > 0)", 1L)
  expect_true("na_words" %in% pl_codes(pl_run(apart)))
  expect_identical(pl_compared(pl_run(piped, baseline = pl_run(apart))), pl_says())
  expect_identical(pl_compared(pl_run(apart, baseline = pl_run(piped))), pl_says())
  # A step put in between is the only thing there is to say.
  expect_identical(pl_compared(pl_run(longer, baseline = pl_run(apart))), pl_says(new = "filter_na"))
})

test_that("a step that was replaced by another does not say what was in the file", {
  skip_if_not_installed("readr")
  # `amt` is not in memory when it is read. One script mends it there and then,
  # and the other sorts by it: each makes `d` of `d`.
  run <- function(step, lazy = TRUE, words = "n/a", baseline = NULL) {
    pl_run(c(sprintf("d <- readr::read_csv(I('id,amt\\n1,5\\n2,%s\\n3,7\\n'), col_types = 'dc', lazy = %s)", words, lazy),
             paste("d <-", step)), baseline = baseline)
  }
  mend <- "dplyr::mutate(d, amt = sub('n/a', '6', amt))"
  sorted <- "dplyr::arrange(d, amt)"
  expect_false("na_words" %in% pl_codes(run(mend)))
  expect_true("na_words" %in% pl_codes(run(sorted)))
  # What was mended was found clean, and that says nothing of the file.
  expect_identical(pl_compared(run(sorted, baseline = run(mend))), pl_says(not_before = "na_words"))
  expect_identical(pl_compared(run(mend, baseline = run(sorted))), pl_says(open = 1L))
  # The file itself does, when it was looked into.
  expect_identical(pl_compared(run(sorted, baseline = run(mend, lazy = FALSE))), pl_says())
  expect_identical(pl_compared(run(sorted, baseline = run(mend, lazy = FALSE, words = "6"))),
                   pl_says(new = "na_words"))
  expect_identical(pl_compared(run(mend, lazy = FALSE, words = "6", baseline = run(sorted))),
                   pl_says(gone = 1L))
  # And so does the same step in a table by another name.
  renamed <- function(...) {
    run <- pl_run(c(sprintf("k <- readr::read_csv(I('id,amt\\n1,5\\n2,%s\\n3,7\\n'), col_types = 'dc', lazy = TRUE)", ..1),
                    "e <- dplyr::arrange(k, amt)"), baseline = ..2)
  }
  expect_identical(pl_compared(renamed("n/a", run(sorted, words = "6"))), pl_says(new = "na_words"))
  expect_identical(pl_compared(renamed("n/a", run(sorted))), pl_says())
  expect_identical(pl_compared(renamed("6", run(sorted))), pl_says(gone = 1L))
})

test_that("a step added above, taken out or replaced leaves a table the same table", {
  skip_if_not_installed("readr")
  # `txt` is not in memory before `d` is sorted by it.
  run <- function(steps, baseline = NULL) {
    rows <- paste0("\n", 1:9, ",", replace(letters[1:9], 2L, "n/a"), ",", c(9, 1:8), collapse = "")
    pl_run(c(sprintf("d <- readr::read_csv(I('id,txt,val%s\n'), col_types = 'dcd', lazy = TRUE)", rows),
             steps, "d <- dplyr::arrange(d, txt)"), baseline = baseline)
  }
  by_id <- "d <- d[order(d$id), ]"
  moved <- "d <- dplyr::relocate(d, val)"
  has_it <- list(by_id, moved, c(by_id, moved))
  has_not <- list(
    c(by_id, "d <- dplyr::mutate(d, txt = sub('n/a', 'x', txt))"),
    c(by_id, "d <- dplyr::filter(d, val > 1)"), "d <- dplyr::slice_max(d, id, n = 5)"
  )
  for (one in has_it) for (other in has_it) {
    expect_identical(pl_compared(run(one, run(other))), pl_says())
  }
  # What was taken out before anything was looked at is not known to be new when
  # it is left in, for all that the file had it in both runs.
  for (one in has_it) for (other in has_not) {
    expect_identical(pl_compared(run(one, run(other))), pl_says(not_before = "na_words"))
    expect_identical(pl_compared(run(other, run(one))), pl_says(open = 1L))
  }
})

test_that("where a table went another way decides what the other run can say of it", {
  skip_if_not_installed("readr")
  env <- pl_env()
  env$parquet <- tempfile(fileext = ".parquet")
  env$january <- tempfile("january-", fileext = ".csv")
  env$february <- tempfile("february-", fileext = ".csv")
  on.exit(unlink(c(env$parquet, env$january, env$february)), add = TRUE)
  for (csv in c(env$january, env$february)) writeLines(c("id,txt", "1,a", "2,n/a", "3,c"), csv)
  read <- "%s <- readr::read_csv(p, col_types = 'dc', lazy = TRUE) |> dplyr::arrange(txt)"
  file <- function(words, lazy) {
    rows <- paste0("\n", 1:9, ",", replace(letters[1:9], 2L, words), ",", c(9, 1:8), collapse = "")
    sprintf("d <- readr::read_csv(I('id,txt,val%s\n'), col_types = 'dcd', lazy = %s)", rows, lazy)
  }
  few <- c("e <- dplyr::filter(d, val < 9)", "e <- dplyr::arrange(e, txt)")
  words <- "dplyr::mutate(%s, txt = ifelse(id == 2, 'n/a', txt))"
  made <- "%s <- data.frame(id = %s, txt = letters[1:9]) |> dplyr::mutate(txt = ifelse(id %%%% 9 == 2, 'n/a', txt))"
  # Two runs, the second of which has the problem, or both.
  cases <- list(
    # One found it in the file, and the other in what it kept of the file.
    "a filter between the file and what was looked at" = list(
      c(file("n/a", TRUE), few), c(file("n/a", FALSE), few), pl_says(), pl_says()
    ),
    # Each brought it in, on rows of its own.
    "the same step on fewer rows, in a table by another name" = list(
      c(file("b", FALSE), paste("a <-", sprintf(words, "d"))),
      c(file("b", FALSE), "k <- dplyr::filter(d, val < 9)", paste("k <-", sprintf(words, "k"))),
      pl_says(new = "na_words", gone = 1L), pl_says(new = "na_words", gone = 1L)
    ),
    "a table by another name, made of one that kept its name" = list(
      c(file("b", FALSE), "d <- dplyr::filter(d, val < 9)", paste("a <-", sprintf(words, "d"))),
      c(file("b", FALSE), "d <- dplyr::filter(d, val < 8)", paste("k <-", sprintf(words, "d"))),
      pl_says(), pl_says()
    ),
    "the same step on other data, in a table by another name" = list(
      sprintf(made, "a", "1:9"), sprintf(made, "b", "10:18"),
      pl_says(new = "na_words", gone = 1L), pl_says(new = "na_words", gone = 1L)
    ),
    # Of `try()` the audit knows no more than that it was called.
    "the same step, of which only the verb is on record" = list(
      c(file("b", TRUE), "try(d <- d[order(d$txt), ], silent = TRUE)"),
      c(file("n/a", TRUE), "try(d <- d[order(d$txt), ], silent = TRUE)"),
      pl_says(not_before = "na_words"), pl_says(open = 1L)
    ),
    "another file, in a table by another name" = list(
      c("p <- january", sprintf(read, "a")), c("p <- february", sprintf(read, "b")),
      pl_says(new = "na_words", gone = 1L), pl_says(new = "na_words", gone = 1L)
    ),
    "the same file, in a table by another name" = list(
      c("p <- january", sprintf(read, "a")), c("p <- january", sprintf(read, "b")), pl_says(), pl_says()
    ),
    "another way to sort, and another name" = list(
      c(file("b", TRUE), "e <- d[order(d$id), ]", "e <- dplyr::arrange(e, txt)"),
      c(file("n/a", TRUE), "k <- dplyr::arrange(d, id)", "k <- dplyr::arrange(k, txt)"),
      pl_says(new = "na_words"), pl_says(gone = 1L)
    )
  )
  if (rlang::is_installed("arrow")) {
    # Fetched by name: arrow is not among the packages the tests declare.
    getExportedValue("arrow", "write_parquet")(data.frame(id = 1:9, txt = letters[1:9]), env$parquet)
    # arrow brings what is picked from a column into memory, and not the column.
    cases[["nothing found in the nearest table both have"]] <- list(
      c("d <- arrow::read_parquet(parquet)", "e <- d[order(d$id), ]"),
      c(file("n/a", TRUE), "e <- d[order(d$id), ]", "k <- dplyr::arrange(e, txt)"),
      pl_says(new = "na_words"), pl_says(new = "absolute_paths", gone = 1L)
    )
  }
  for (name in names(cases)) {
    case <- cases[[name]]
    first <- pl_run(case[[1L]], env = env)
    second <- pl_run(case[[2L]], env = env)
    expect_identical(pl_compared(pl_run(case[[2L]], env = env, baseline = first)), case[[3L]], label = name)
    expect_identical(pl_compared(pl_run(case[[1L]], env = env, baseline = second)), case[[4L]],
                     label = paste(name, "(the other way round)"))
  }
})

test_that("tables made of one file by the same steps are told apart", {
  skip_if_not_installed("readr")
  # What an audit says of the missing values spelled out in the rows of the
  # regions `bad`, by table.
  run <- function(lines, bad = character(), baseline = NULL, lazy = TRUE) {
    region <- rep(c("north", "east", "south", "west"), 10L)
    txt <- replace(rep(letters[1:5], 8L), region %in% bad & 1:40 > 36, "n/a")
    read <- sprintf("d <- readr::read_csv('all.csv', col_types = 'dcc', lazy = %s)", lazy)
    pl_run_on(list(all.csv = c("id,region,txt", paste(1:40, region, txt, sep = ","))), c(read, lines), baseline)
  }
  said <- function(audit) {
    table <- function(fs) sub(" .*", "", vapply(fs, `[[`, character(1L), "table"))
    found <- Filter(function(f) identical(f$code, "na_words"), audit$flags)
    mark <- vapply(found, function(f) {
      if (isTRUE(f$new)) "new" else if (isTRUE(f$not_checked_before)) "not checked before" else "known"
    }, character(1L))
    out <- c(paste(table(found), mark, recycle0 = TRUE),
             paste(table(audit$drift$resolved), "gone", recycle0 = TRUE),
             paste(table(audit$drift$unconfirmed), "not looked for", recycle0 = TRUE))
    sort(out)
  }
  # In steps of their own, or in a pipe.
  apart <- function(table, region) {
    c(sprintf("%s <- dplyr::filter(d, region == '%s')", table, region),
      sprintf("%s <- dplyr::select(%s, -id)", table, table),
      sprintf("%s <- dplyr::arrange(%s, txt)", table, table))
  }
  piped <- function(table, region) {
    sprintf("%s <- d |> dplyr::filter(region == '%s') |> dplyr::select(-id) |> dplyr::arrange(txt)",
            table, region)
  }
  first <- c(apart("north", "north"), apart("south", "south"))
  # Another table between them, another order, other names.
  rewritten <- list(
    north = c(piped("north", "north"), piped("east", "east"), piped("south", "south")),
    north = c(piped("south", "south"), piped("east", "east"), piped("north", "north")),
    n = c(piped("s", "south"), apart("e", "east"), apart("n", "north"))
  )
  # What a step has put into one of the tables, and was not in the file.
  put <- function(lines, tables, region) {
    c(lines, sprintf("%1$s <- dplyr::mutate(%1$s, txt = replace(txt, region == '%2$s' & dplyr::row_number() == 2, 'n/a'))",
                     tables, region))
  }
  before <- c("north", "south")
  for (i in seq_along(rewritten)) {
    lines <- rewritten[[i]]
    north <- names(rewritten)[[i]]
    east <- if (identical(north, "n")) "e" else "east"
    now <- if (identical(north, "n")) c("n", "s") else before
    expect_identical(said(run(lines, "north", run(first, "north"))), paste(north, "known"))
    # The file had it, in other rows of the column.
    expect_identical(said(run(lines, "north", run(first, "south"))), paste(north, "known"))
    for (lazy in c(TRUE, FALSE)) {
      expect_identical(said(run(put(lines, now, "north"), lazy = lazy, baseline = run(put(first, before, "north"), lazy = lazy))),
                       paste(north, "known"))
      expect_identical(said(run(put(lines, now, "north"), lazy = lazy, baseline = run(put(first, before, "south"), lazy = lazy))),
                       sort(c(paste(north, "new"), "south gone")))
    }
    # The earlier run did not look at the rows of `east`.
    expect_identical(said(run(lines, "east", run(first))), paste(east, "not checked before"))
  }
  # As two runs that examined everything say.
  full <- function(lines, bad, baseline = NULL) run(lines, bad, baseline, lazy = FALSE)
  expect_identical(said(full(first, "north", full(first, "south"))), "d known")
})

test_that("a problem that a step brought in is not one of the table it was given", {
  skip_if_not_installed("readr")
  # `mutate()` writes "n/a", and the filter after it meets a missing value.
  made <- function(table, region) {
    c(sprintf("%s <- dplyr::filter(d, region == '%s')", table, region),
      sprintf("%s <- dplyr::mutate(%s, txt = ifelse(txt == 'z', 'n/a', txt))", table, table),
      sprintf("%s <- dplyr::filter(%s, val > 0)", table, table))
  }
  run <- function(lines, lazy, baseline = NULL) {
    rows <- "\n1,north,a,\n2,south,b,\n3,north,z,4\n4,south,z,5\n5,north,c,6\n6,south,d,7\n"
    pl_run(c(sprintf("d <- readr::read_csv(I('id,region,txt,val%s'), col_types = 'dccd', lazy = %s)", rows, lazy),
             lines), baseline = baseline)
  }
  for (lazy in c(FALSE, TRUE)) {
    north <- run(made("north", "north"), lazy)
    expect_true(all(c("filter_na", "na_words") %in% pl_codes(north)))
    # The same steps on other rows, under another name.
    said <- pl_compared(run(made("south", "south"), lazy, north))
    expect_identical(said, if (lazy) {
      pl_says(new = c("filter_most", "filter_na"), not_before = "na_words", gone = 1L, open = 1L)
    } else {
      pl_says(new = c("filter_most", "filter_na", "na_words"), gone = 2L)
    })
    expect_identical(pl_compared(run(made("n", "north"), lazy, north)), pl_says())
  }

  # What is so of some rows need not be so of the file they are from.
  file <- function(others, lazy) {
    code <- c("x", 2:20, paste0(others, 21:40))
    rows <- paste0("\n", rep(c("a", "b"), each = 20L), ",", code, collapse = "")
    sprintf("d <- readr::read_csv(I('g,code%s\n'), col_types = 'cc', lazy = %s)", rows, lazy)
  }
  steps <- c("e <- dplyr::filter(d, g == 'a')", "e <- dplyr::arrange(e, code)")
  few <- pl_run(c(file("w", TRUE), steps))
  expect_true("text_number" %in% pl_codes(few))
  expect_false("text_number" %in% pl_codes(pl_run(file("w", FALSE))))
  expect_identical(pl_compared(pl_run(file("", FALSE), baseline = few))$not_before, "text_number")
})

test_that("a file read with another function, and a table made with another verb, are what they were", {
  skip_if_not_installed("readr")
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  utils::write.csv(data.frame(id = 1:30, txt = c("a", "n/a", "b", "B", "c"), v = c(-999, 2:30)),
                   file, row.names = FALSE)
  readers <- c(
    "utils::read.csv(file)", "readr::read_csv(file, col_types = 'dcd', lazy = TRUE)",
    "readr::read_csv(file, col_types = 'dcd', lazy = FALSE)",
    "readr::read_delim(file, delim = ',', col_types = 'dcd', lazy = TRUE)"
  )
  if (rlang::is_installed("vroom")) {
    readers <- c(readers, "vroom::vroom(file, delim = ',', col_types = 'dcd')")
  }
  scripts <- list(
    named = function(read) c(paste("d <-", read), "e <- dplyr::arrange(d, txt, v)"),
    piped = function(read) paste("e <-", read, "|> dplyr::arrange(txt, v) |> dplyr::filter(id > 0)"),
    loop = function(read) c("for (i in 1:2) {", paste("  d <-", read), "  e <- dplyr::arrange(d, txt, v)", "}")
  )
  run <- function(lines, ...) {
    env <- pl_env()
    env$file <- file
    pl_run(lines, env = env, ...)
  }
  for (name in names(scripts)) {
    earlier <- lapply(readers, function(read) run(scripts[[name]](read)))
    expect_true(all(vapply(earlier, function(a) {
      all(c("category_variants", "na_words", "sentinel") %in% pl_codes(a))
    }, logical(1L))))
    for (i in seq_along(readers)) for (j in seq_along(readers)) {
      now <- run(scripts[[name]](readers[[j]]), baseline = earlier[[i]])
      said <- pl_compared(now)
      # Nothing but how the types were settled can differ.
      said$new <- setdiff(said$new, "types_guessed")
      expect_identical(said, pl_says(), label = paste(name, readers[[i]], "then", readers[[j]]))
    }
  }

  table <- "d <- data.frame(id = 1:6, g = c('a', 'n/a', 'b', 'B', 'a', 'c'))"
  same <- list(
    c("x <- dplyr::mutate(d, w = paste0(g, ''))", "y <- dplyr::filter(x, id > 1)"),
    c("x <- transform(d, w = paste0(g, ''))", "y <- subset(x, id > 1)"),
    # The tables go by other names.
    c("k <- dplyr::mutate(d, w = paste0(g, ''))", "z <- dplyr::filter(k, id > 1)"),
    "y <- d |> transform(w = paste0(g, '')) |> subset(id > 1)"
  )
  expect_true(all(c("d", "x") %in% vapply(pl_run(c(table, same[[1L]]))$flags, `[[`, "", "table")))
  for (i in seq_along(same)) for (j in seq_along(same)) {
    now <- pl_run(c(table, same[[j]]), baseline = pl_run(c(table, same[[i]])))
    expect_identical(pl_compared(now), pl_says(), label = paste(i, "then", j))
  }
})

# An audit as it was saved before there were records of what was not examined.
pl_older <- function(audit) {
  audit[c("late", "stopped", "dir", "unreadable", "unchecked", "unexamined")] <- NULL
  kept <- c("node", "table", "severity", "code", "area", "title", "detail", "columns", "where", "id")
  audit$flags <- lapply(audit$flags, function(f) f[intersect(names(f), kept)])
  audit
}

test_that("an audit saved before there were records of what was not examined can be compared with", {
  run <- function(txt, baseline = NULL) {
    pl_run(c(sprintf("d <- data.frame(id = 1:4, txt = c('a', '%s', 'c', 'a'))", txt),
             "k <- dplyr::filter(d, id > 0)"), baseline = baseline)
  }
  worse <- run("n/a", pl_older(run("b")))
  expect_length(worse$notes, 0L)
  expect_identical(pl_compared(worse), pl_says(new = "na_words"))
  better <- run("b", pl_older(run("n/a")))
  expect_length(better$notes, 0L)
  expect_identical(pl_compared(better), pl_says(gone = 1L))
  expect_identical(pl_compared(run("n/a", pl_older(run("n/a")))), pl_says())

  # It examined every table when it was read, or knew no more of a problem than
  # where it was first met. Now that is further down.
  skip_if_not_installed("readr")
  sorted <- function(lazy, baseline = NULL) {
    pl_run(c(sprintf("d <- readr::read_csv(I('id,txt\\n1,a\\n2,n/a\\n3,A\\n4,a\\n'), col_types = 'dc', lazy = %s)", lazy),
             "e <- dplyr::arrange(d, txt)", "k <- dplyr::filter(e, id > 0)"), baseline = baseline)
  }
  for (then in c(TRUE, FALSE)) for (now in c(TRUE, FALSE)) {
    before <- sorted(then)
    before$flags <- lapply(before$flags, function(f) f[setdiff(names(f), "also_at")])
    expect_identical(pl_compared(sorted(now, before)), pl_says(), label = paste(then, "then", now))
    if (!then) {
      expect_identical(pl_compared(sorted(now, pl_older(before))), pl_says(), label = paste("older, then", now))
    }
  }
})

test_that("a file is the same one next to an older audit when the project was in a temporary folder", {
  files <- list(jan.csv = pl_rows(c("a", "n/a")), feb.csv = pl_rows(c("n/a", "b"), id = 3:4))
  read <- "files <- c('jan.csv', 'feb.csv')"
  for (lines in list(c(read, "l <- lapply(files, utils::read.csv, na.strings = '')", "s <- dplyr::bind_rows(l)"),
                     c(read, "s <- dplyr::bind_rows(lapply(files, utils::read.csv, na.strings = ''))"))) {
    # Each run is in a folder of its own.
    earlier <- pl_run_on(files, lines)
    expect_true("na_words" %in% pl_codes(earlier))
    expect_identical(pl_compared(pl_run_on(files, lines, pl_older(earlier))), pl_says(), label = lines[[2L]])
    expect_identical(pl_compared(pl_run_on(files, lines, earlier)), pl_says(), label = lines[[2L]])
  }
  # A path in full is still known by what comes after that folder.
  called <- function(display, dir = NULL) {
    at <- "/tmp/RtmpAbC123/proj/a.csv"
    run <- list(files = list(f1 = list(key = at, display = display, kind = "file")), dir = dir, unchecked = list())
    other <- list(files = list(), dir = "/home/proj", unchecked = list())
    unname(tidyaudit:::.pl_called_files(run, other)$now)
  }
  expect_identical(called("a.csv"), "a.csv")
  expect_identical(called("/tmp/RtmpAbC123/proj/a.csv"), "proj/a.csv")
  expect_identical(called("a.csv", dir = "/tmp/RtmpAbC123/proj"), "a.csv")
})

test_that("a file written twice, or over its own source, is no change when a path was not read", {
  skip_if_not_installed("readr")
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  out <- gsub("\\\\", "/", file.path(dir, "out.csv"))
  raw <- gsub("\\\\", "/", file.path(dir, "raw.csv"))
  utils::write.csv(data.frame(id = 1:3), raw, row.names = FALSE)
  path_of <- function(file, lazy) {
    sprintf("p <- readr::read_csv(I('path\\n%s\\n'), col_types = 'c', lazy = %s)$path", file, lazy)
  }
  scripts <- list(
    written_twice = function(lazy) c(
      path_of(out, lazy), "x <- data.frame(id = 1:2)", "readr::write_csv(x, p)",
      sprintf("readr::write_csv(x, '%s')", out)
    ),
    raw_overwritten = function(lazy) c(
      path_of(raw, lazy), "d <- utils::read.csv(p)", "x <- data.frame(id = 1:3)",
      sprintf("readr::write_csv(x, '%s')", raw)
    )
  )
  for (code in names(scripts)) {
    eager <- pl_run(scripts[[code]](FALSE))
    lazy <- pl_run(scripts[[code]](TRUE))
    expect_true(code %in% pl_codes(eager), label = code)
    expect_false(code %in% pl_codes(lazy), label = code)
    now <- pl_run(scripts[[code]](FALSE), baseline = lazy)
    expect_false(isTRUE(pl_flag(now, code)$new), label = code)
    expect_true(isTRUE(pl_flag(now, code)$not_checked_before), label = code)
    now <- pl_run(scripts[[code]](TRUE), baseline = eager)
    expect_length(now$drift$resolved, 0L)
    expect_length(now$drift$unconfirmed, 1L)
  }
  # Of a file that is written twice over its own source it is known that it was
  # written twice, and that is not another finding.
  over <- function(files, read = "utils::read.csv(p)") {
    c("p <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)$path", paste("d <-", read),
      sprintf("readr::write_csv(d, '%s.csv')", files))
  }
  files <- list(cfg.csv = c("path", "in.csv"), in.csv = c("id", "1", "2"))
  raw <- "raw_overwritten"
  twice <- "written_twice"
  own <- c("in", "in")
  pl_ways("over it twice", over(own), over(own), files, later = pl_says(open = 2L),
          earlier = pl_says(not_before = c(raw, raw)))
  pl_ways("over it once, then twice", over("in"), over(own), files,
          lazy = pl_says(not_before = twice), later = pl_says(open = 1L),
          earlier = pl_says(not_before = c(raw, raw)))
  # Another file that is written twice is not the one that was written over.
  new <- pl_says(new = twice)
  pl_ways("another file twice now", over("in"), over(c("out", "out")), files,
          pl_says(new = twice, gone = 1L), lazy = new, later = pl_says(new = twice, open = 1L),
          earlier = new)
  pl_ways("another file twice before", over(c("out", "out")), over("in"), files,
          pl_says(new = raw, gone = 1L), lazy = pl_says(gone = 1L), later = pl_says(gone = 1L),
          earlier = pl_says(not_before = raw, gone = 1L))
  # A reader that keeps its path says that this file was one which was read.
  by_readr <- over("in", "readr::read_csv(p, col_types = 'd', lazy = FALSE)")
  pl_ways("by a reader that keeps its path", by_readr, by_readr, files)
  expect_true(raw %in% pl_codes(pl_audit_of(files, gsub("LAZY", "TRUE", by_readr))))
})

test_that("a file named by a call is not known when the call names a value that is not in memory", {
  skip_if_not_installed("readr")
  # The reviewer's case: a base writer turns its `file` into a connection, so
  # the path is put together again from the call, which names `p`.
  files <- list(cfg.csv = c("p", "in.csv"), in.csv = c("id,v", "1,10", "2,20", "3,30"))
  run <- function(lines, lazy, baseline = NULL) {
    pl_run_on(files, c(
      sprintf("p <- readr::read_csv('cfg.csv', col_types = 'c', lazy = %s)$p", lazy), lines
    ), baseline = baseline)
  }
  table <- c("d <- read.csv('in.csv')", "d$w <- d$v * 2")
  cases <- list(
    file.path = c(table, "write.csv(d, file.path('.', p), row.names = FALSE)"),
    paste0 = c(table, "write.table(d, paste0('./', p), sep = ',')"),
    sprintf = c(table, "write.csv(d, sprintf('./%s', p), row.names = FALSE)"),
    normalizePath = c(table, "write.csv(d, file = normalizePath(p), row.names = FALSE)"),
    placed = c(table, "eval(bquote(write.csv(d, file.path('.', .(p)), row.names = FALSE)))"),
    input = c("d <- read.table(file.path('.', p), header = TRUE, sep = ',')",
              "write.csv(d, 'in.csv', row.names = FALSE)")
  )
  for (name in names(cases)) {
    eager <- run(cases[[name]], FALSE)
    lazy <- run(cases[[name]], TRUE)
    expect_length(lazy$notes, 0L)
    expect_true("raw_overwritten" %in% pl_codes(eager), label = name)
    expect_false("raw_overwritten" %in% pl_codes(lazy), label = name)
    # On record, where the value is named.
    expect_length(Filter(function(u) length(u$paths) > 0L, lazy$unchecked), 1L)
    now <- run(cases[[name]], TRUE, eager)
    expect_length(now$drift$resolved, 0L)
    expect_match(now$drift$unconfirmed[[1L]]$title, "a file this pipeline read as input",
                 fixed = TRUE, label = name)
    back <- pl_flag(run(cases[[name]], FALSE, lazy), "raw_overwritten")
    expect_false(isTRUE(back$new), label = name)
    expect_true(isTRUE(back$not_checked_before), label = name)
  }
  # A path that something else keeps from being known is not on record as this.
  own <- run(c(table, "at <- function(p) file.path('.', p)", "write.csv(d, at(p))"), TRUE)
  expect_length(Filter(function(u) length(u$paths) > 0L, own$unchecked), 0L)
})

test_that("what a finding rests on is known of an audit saved by an earlier version", {
  skip_if_not_installed("readr")
  # Such an audit says nothing of it, and here has no finding but one that rests
  # on the paths of the files.
  files <- list(cfg.csv = c("p", "in.csv"), in.csv = c("id,v", "1,10", "2,20", "3,30"))
  run <- function(lazy, baseline = NULL) {
    pl_run_on(files, c(
      sprintf("p <- readr::read_csv('cfg.csv', col_types = 'c', lazy = %s)$p", lazy),
      "d <- read.csv(p)", "d$w <- d$v * 2", "write.csv(d, 'in.csv', row.names = FALSE)"
    ), baseline = baseline)
  }
  eager <- run(FALSE)
  expect_true("raw_overwritten" %in% pl_codes(eager))
  for (baseline in list(eager, pl_older(eager))) {
    after <- run(TRUE, baseline)
    expect_length(after$drift$resolved, 0L)
    expect_match(after$drift$unconfirmed[[1L]]$title, "a file this pipeline read as input",
                 fixed = TRUE)
  }
})

# The codes of the findings that the rules named here raise, each with the area
# of the report it belongs to, read off the rules themselves.
pl_rule_areas <- function(...) {
  found <- character()
  text <- function(e) if (is.character(e)) e else if (is.call(e)) unlist(lapply(as.list(e)[-1L], text))
  walk <- function(e) {
    if (!is.call(e)) return(invisible(NULL))
    if (identical(e[[1L]], quote(add)) && length(e) > 4L) {
      codes <- text(e[[4L]])
      found[codes] <<- e[[5L]]
    }
    for (i in seq_along(e)) if (!rlang::is_missing(e[[i]])) walk(e[[i]])
  }
  for (rule in c(...)) walk(body(get(rule, asNamespace("tidyaudit"))))
  found
}
pl_rule_codes <- function(...) names(pl_rule_areas(...))

test_that("every finding is known by what it rests on", {
  # A rule that is added has to be given a place in the table, unless what it
  # finds rests on what a step did.
  basis <- function(codes) {
    unique(vapply(codes, function(code) tidyaudit:::.pl_basis(list(code = code)), character(1L)))
  }
  step <- pl_rule_codes(".pl_rules_join", ".pl_rules_filter", ".pl_rules_rows", ".pl_rules_mutate",
                        ".pl_rules_summarise", ".pl_rules_bind", ".pl_rules_read")
  expect_true(all(c("join_many_to_many", "filter_na", "distinct", "types_guessed") %in% step))
  expect_identical(basis(step), "step")
  others <- list(
    table = pl_rule_codes(".pl_rules_step"),
    column = pl_rule_codes(".pl_rules_columns", ".pl_near_unique"),
    paths = pl_rule_codes(".pl_rules_files", ".pl_rule_write"),
    run = pl_rule_codes(".pl_flags", ".pl_rule_code")
  )
  for (name in names(others)) {
    expect_setequal(tidyaudit:::.pl_resting_on[[name]], others[[name]])
    expect_identical(basis(others[[name]]), name)
  }
})

test_that("the findings a value can be wanted for are the ones the rules raise", {
  # Each of them in the area the rule gives it.
  areas <- pl_rule_areas(".pl_rules_join", ".pl_rules_filter", ".pl_rules_rows",
                         ".pl_rules_summarise", ".pl_rules_read", ".pl_rules_files", ".pl_rule_write")
  wanted <- tidyaudit:::.pl_value_codes
  for (area in names(wanted)) {
    expect_identical(unique(unname(areas[wanted[[area]]])), area)
  }
  # All that is said of a join rests on its keys, but for these two.
  expect_setequal(c(wanted$joins, "join_cartesian", "join_implicit_by"), pl_rule_codes(".pl_rules_join"))
})

# Evaluates `code` with every vector that has an attribute `held` taken for one
# that is not in memory, on its own or written into an expression. No reader puts
# off a column of TRUE and FALSE, so a flag has to be made one.
pl_holding <- function(code, held = TRUE) {
  real <- tidyaudit:::.pl_in_memory
  away <- function(x) {
    if (missing(x)) return(FALSE)
    if (!is.call(x)) return(!is.null(attr(x, "held")))
    any(vapply(seq_along(x), function(i) away(x[[i]]), logical(1L)))
  }
  testthat::with_mocked_bindings(
    code, .pl_in_memory = function(x) !(held && away(x)) && real(x), .package = "tidyaudit"
  )
}

# Runs `lines` on the files `files`. The values `values` are variables in it, each
# a column of `cfg`, a table of one row that was read lazily or not.
pl_run_cfg <- function(values, lines, files, lazy, baseline = NULL) {
  cfg <- list(cfg.csv = c(paste(names(values), collapse = ","), paste(values, collapse = ",")))
  read <- c(sprintf("cfg <- readr::read_csv('cfg.csv', col_types = '%s', lazy = %s)",
                    strrep("c", length(values)), lazy), sprintf("%1$s <- cfg$%1$s", names(values)))
  pl_run_on(c(cfg, files), c(read, lines), baseline = baseline)
}

test_that("a check that has no need of a value that was not in memory was made", {
  skip_if_not_installed("readr")
  # The reviewer's case is the first: where a table was written is not known, and
  # the join that made the table was checked. So was each of the others.
  values <- c(out = "out.csv", input = "in.csv", none = "none", na = "na", all = "all",
              drop = "drop", end = ".x")
  left <- c("id,v", "1,10", "1,20", "2,30")
  tables <- function(right) list(l.csv = left, r.csv = right)
  once <- tables(c("id,w", "1,a", "2,b"))
  twice <- tables(c("id,w", "1,a", "1,b", "2,c"))
  few <- tables(c("id,w", "1,a", "9,b"))
  good <- list(in.csv = c("id,v", "1,10", "2,20"))
  bad <- list(in.csv = c("id,v", "1,10", "2,oops"))
  read <- c("l <- utils::read.csv('l.csv')", "r <- utils::read.csv('r.csv')")
  join <- function(call) c(read, sprintf("j <- suppressWarnings(%s)", call))
  by_id <- "dplyr::left_join(l, r, by = 'id')"
  cases <- list(
    "where it is written" = list(
      c(join(by_id), "readr::write_csv(j, out)"), once, twice, "join_many_to_many"
    ),
    "where it is written, by base R" = list(
      c(join(by_id), "write.csv(j, file.path('.', out))"), once, twice, "join_many_to_many"
    ),
    "where it is written, without a name" = list(
      c(read, sprintf("readr::write_csv(suppressWarnings(%s), out)", by_id)), once, twice, "join_many_to_many"
    ),
    "how missing keys match, and none is missing" = list(
      join("dplyr::left_join(l, r, by = 'id', na_matches = na)"), once, twice, "join_many_to_many"
    ),
    "which match to keep" = list(
      join("dplyr::left_join(l, r, by = 'id', multiple = all)"), once, twice, "join_many_to_many"
    ),
    "what to do without a match" = list(
      join("dplyr::inner_join(l, r, by = 'id', unmatched = drop)"), once, few, "join_rows_lost"
    ),
    "an argument merge() does not have" = list(
      join("merge(l, r, by = 'id', note = end)"), once, few, "join_rows_lost"
    ),
    "the file it is read from" = list(
      "d <- suppressWarnings(readr::read_csv(input, col_types = 'dd'))", good, bad, "parse_problems"
    ),
    "the file it is read from, without a name" = list(
      "readr::write_csv(suppressWarnings(readr::read_csv(input, col_types = 'dd')), 'out.csv')", good, bad,
      "parse_problems"
    ),
    "the words for a missing value" = list(
      "d <- suppressWarnings(readr::read_csv('in.csv', col_types = 'dd', na = none))", good, bad, "parse_problems"
    )
  )
  for (name in names(cases)) for (lazy in c(TRUE, FALSE)) {
    case <- cases[[name]]
    label <- paste0(name, if (lazy) ", read lazily")
    run <- function(files, baseline = NULL) pl_run_cfg(values, case[[1L]], files, lazy, baseline)
    first <- run(case[[2L]])
    worse <- run(case[[3L]], first)
    expect_length(worse$notes, 0L)
    expect_identical(pl_compared(worse), pl_says(new = case[[4L]]), label = label)
    expect_identical(pl_compared(run(case[[2L]], worse)), pl_says(gone = 1L), label = label)
  }
  # In the reviewer's words: with 3, 5 and 3 rows.
  rows <- function(files) pl_named(pl_run_cfg(values, cases[[1L]][[1L]], files, TRUE), "j")$nrow
  expect_identical(c(rows(once), rows(twice)), c(3L, 5L))
})

test_that("a finding is asked about where its table may have come by the problem", {
  skip_if_not_installed("readr")
  read <- "d <- readr::read_csv('d.csv', col_types = 'ddc', lazy = LAZY)"
  sorted <- "d <- dplyr::arrange(d, id)"
  twice <- list(d.csv = c("id,amt,txt", "1,5,a", "1,6,b", "2,7,d", "3,8,c"))
  # A declared key is looked for in every version of its table, and no version
  # says anything of one that was not looked at.
  key <- list(d = "id")
  pl_expect_ways(read, c(read, sorted), twice, keys = key, label = "a step added",
                 both_lazy = pl_says(not_before = "key_invalid"), later_lazy = pl_says(),
                 earlier_lazy = pl_says(not_before = rep("key_invalid", 2L)), both_full = pl_says())
  pl_expect_ways(c(read, sorted), read, twice, keys = key, label = "a step taken out",
                 both_lazy = pl_says(open = 1L), later_lazy = pl_says(open = 2L),
                 earlier_lazy = pl_says(), both_full = pl_says())
  # One that holds in the very version it is asked about is a key that holds.
  joined <- c("b <- readr::read_csv('b.csv', col_types = 'dd', lazy = LAZY)", read,
              "j <- dplyr::left_join(dplyr::arrange(d, id), b, by = 'id')")
  files <- function(row) list(d.csv = c("id,amt,txt", row, "2,7,d", "3,8,c"), b.csv = c("id,w", "8,1", "8,2", "1,3", "2,4", "3,5"))
  repeats <- "suppressWarnings(rlang::inject(dplyr::left_join(dplyr::arrange(d, id), b, by = 'id')))"
  pl_expect_ways(sub("j <- .*", paste("j <-", repeats), joined), sub("j <- .*", paste("j <-", repeats), joined),
                 files(c("1,5,a", "1,6,b")), files_after = files("1,5,a"), keys = list(j = "id"),
                 label = "a key that holds now",
                 both_lazy = pl_says(gone = 1L), later_lazy = pl_says(gone = 1L), earlier_lazy = pl_says(gone = 1L),
                 both_full = pl_says(gone = 1L))
  # What a later step kept was in the table it was given, and there the problem
  # is what it was. What it left out was not seen by a run that did not look there.
  kept <- c(read, "s <- dplyr::filter(d, amt > 5)", "s <- dplyr::arrange(s, txt)")
  words <- function(row) {
    list(d.csv = c("id,amt,txt", row, "2,7,a", "3,8,b", "4,1,c", "5,9,a", "6,7,b", "7,8,a"))
  }
  out <- words("1,2,n/a")
  within <- words("1,9,n/a")
  pl_expect_ways(kept, kept, out, files_after = within, label = "a row that is kept now",
                 both_lazy = pl_says(new = "na_words"), later_lazy = pl_says(),
                 earlier_lazy = pl_says(not_before = "na_words"), both_full = pl_says())
  pl_expect_ways(kept, kept, within, files_after = out, label = "a row that is left out now",
                 both_lazy = pl_says(gone = 1L), later_lazy = pl_says(open = 1L),
                 earlier_lazy = pl_says(), both_full = pl_says())
})

test_that("a table is known by its name when the path of its file was not read", {
  skip_if_not_installed("readr")
  path <- "p <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)$path"
  read <- function(name, from = "'m.csv'", types = "'ddc'") {
    sprintf("%s <- readr::read_csv(%s, col_types = %s, lazy = LAZY)", name, from, types)
  }
  files <- list(cfg.csv = c("path", "m.csv"), m.csv = c("id,amt,txt", "1,5,a", "1,5,a", "2,6,n/a"))
  both <- function(n) rep(c("duplicate_rows", "na_words"), each = n)
  twice <- c(path, read("x", "p"), read("d"))
  pl_expect_ways(twice, twice, files, label = "one file in two tables",
                 later_lazy = pl_says(open = 4L), earlier_lazy = pl_says(not_before = both(2L)))
  once <- c(read("d"), "x <- dplyr::filter(d, amt > 5)")
  again <- c(once, read("d"), "u <- dplyr::filter(d, amt < 6)")
  key <- list(d = "id")
  pl_expect_ways(once, again, files, keys = key, label = "read once more", later_lazy = pl_says(open = 3L),
                 earlier_lazy = pl_says(not_before = c("duplicate_rows", "duplicate_rows", "key_invalid",
                                                       "key_invalid", "na_words", "na_words")))
  pl_expect_ways(again, once, files, keys = key, label = "read once less", later_lazy = pl_says(open = 6L),
                 earlier_lazy = pl_says(not_before = c("duplicate_rows", "key_invalid", "na_words")))
  # What is read into a table that was not there is new in that one alone.
  guess <- function(name) sprintf("%s <- readr::read_csv('m.csv', lazy = LAZY)", name)
  pl_expect_ways(guess("d"), c(guess("raw"), read("d")), files, keys = key, label = "read under another name first",
                 both_lazy = pl_says(new = "types_guessed"),
                 later_lazy = pl_says(new = "types_guessed", open = 3L),
                 earlier_lazy = pl_says(new = c(both(1L), "types_guessed"),
                                        not_before = c("duplicate_rows", "key_invalid", "na_words")),
                 both_full = pl_says(new = c(both(1L), "types_guessed")))
  # The same is done to the data of one file, under the name of another table.
  gap <- list(a.csv = c("id,g,txt", "1,x,a", "2,NA,b", "3,y,c"), c.csv = c("id,g,txt", "4,x,d", "5,y,e", "6,x,f"))
  kept <- function(name, table) sprintf("%s <- %s |> dplyr::arrange(txt) |> dplyr::filter(g == 'x')", name, table)
  pl_expect_ways(c(read("t1", "'a.csv'", "'dcc'"), read("t2", "'c.csv'", "'dcc'"), kept("r1", "t1"), kept("r2", "t2")),
                 c(read("t2", "'a.csv'", "'dcc'"), kept("r1", "t2")), gap, label = "done to another table",
                 later_lazy = pl_says(open = 1L), earlier_lazy = pl_says(not_before = "filter_na"))
  # A table by another name is known by its file, at any step.
  value <- function(name) read(name, "p", "'dd'")
  code <- list(cfg.csv = c("path", "m.csv"), m.csv = c("id,v", paste(1:12, c(5:9, 999, 4:9), sep = ",")))
  used <- c(path, value("b"), "w <- dplyr::arrange(b, v)")
  sentinel <- pl_says(not_before = "sentinel")
  lost <- pl_says(open = 1L)
  pl_ways("another name now", c(path, value("a")), used, code, lazy = sentinel, earlier = sentinel)
  pl_ways("another name before", used, c(path, value("a")), code, lazy = lost, later = lost)
  # So are the turns of a loop, when the step was edited too.
  loop <- function(most) {
    c("cfg <- readr::read_csv('cfg.csv', col_types = 'cc', lazy = LAZY)", "for (at in list(cfg$p, cfg$q)) {",
      "  d <- readr::read_csv(at, col_types = 'dd', lazy = FALSE)",
      sprintf("  d <- dplyr::filter(d, id > %s)", most), "}")
  }
  rows <- function(from) c("id,v", paste(from + 1:2, 5:6, sep = ","))
  pl_expect_ways(loop(5), loop(6), list(cfg.csv = c("p,q", "a.csv,c.csv"), a.csv = rows(0), c.csv = rows(6)),
                 label = "a step in a loop, edited")
  # What the table that has the name of another now says is not said of that one.
  words <- c("id,amt,txt", "1,5,a", "3,6,n/a", "2,7,c")
  pl_expect_ways(c(read("t1", "'a.csv'"), "t2 <- utils::read.csv('c.csv')"),
                 c(read("t2", "'a.csv'"), "t1 <- utils::read.csv('c.csv')", read("t2", "'a.csv'")),
                 list(a.csv = words, c.csv = sub("n/a", "b", words)), label = "two names swapped, and one read again",
                 later_lazy = pl_says(open = 1L), earlier_lazy = pl_says(not_before = c("na_words", "na_words")))
  # A table can take over the file of one that is gone. When both are read by a
  # function of the script, the call does not say so.
  cfg <- list(cfg.csv = c("p,q", "a.csv,c.csv"), a.csv = sub("n/a", "b", words), c.csv = words)
  top <- "cfg <- readr::read_csv('cfg.csv', col_types = 'cc', lazy = LAZY)"
  both <- c(top, read("t1", "cfg$p"), read("t2", "cfg$q"))
  open <- pl_says(open = 1L)
  unsure <- pl_says(not_before = "na_words")
  pl_expect_ways(both, c(top, read("t1", "cfg$q")), cfg, later_lazy = open, earlier_lazy = unsure,
                 label = "a file read into another table now")
  pl_expect_ways(c(top, read("t1", "cfg$q")), both, cfg, later_lazy = open, earlier_lazy = unsure,
                 label = "a file read into another table before")
  top <- c(top, "get <- function(f) readr::read_csv(f, col_types = 'ddc', lazy = LAZY)")
  both <- c(top, "t1 <- get(cfg$p)", "t2 <- get(cfg$q)")
  pl_expect_ways(both, c(top, "t1 <- get(cfg$p)"), cfg, later_lazy = pl_says(gone = 1L),
                 both_full = pl_says(gone = 1L), label = "a table that is gone, read by a function")
  pl_expect_ways(c(top, "t1 <- get(cfg$p)"), both, cfg, earlier_lazy = pl_says(new = "na_words"),
                 both_full = pl_says(new = "na_words"), label = "a table that is new, read by a function")
  # A step in the middle says nothing of what is looked for where a table comes in.
  again <- list(m.csv = c("id,amt,txt", "1,5,a", "1,5,a", "2,7,c"))
  pl_expect_ways(paste(read("d"), "|> dplyr::arrange(txt)"), c(read("d"), read("d")), again, label = "read again",
                 later_lazy = pl_says(open = 1L), earlier_lazy = pl_says(not_before = c("duplicate_rows", "duplicate_rows")))
  # Nor does the function that a file is read again by.
  base <- "d <- utils::read.csv('m.csv', colClasses = c('numeric', 'numeric', 'character'))"
  pl_expect_ways(read("d"), c(read("d"), base), again, label = "read again by another function",
                 both_lazy = pl_says(not_before = "duplicate_rows"),
                 earlier_lazy = pl_says(not_before = c("duplicate_rows", "duplicate_rows")))
  # `replace_na()` hands its input on when there is nothing to replace, and the
  # table it is given is then the one that is read.
  fill <- c("cfg <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)",
            "d <- tidyr::replace_na(readr::read_csv(cfg$p, col_types = 'ddc', lazy = FALSE), list(amt = 0))",
            "d <- dplyr::filter(d, id > 0)")
  gap <- list(cfg.csv = c("p", "m.csv"), m.csv = c("id,amt,txt", "1,,a", "2,6,n/a"))
  filled <- replace(gap, "m.csv", list(sub("1,,", "1,5,", gap$m.csv)))
  pl_ways("a gap that was filled", fill, fill, gap, files_after = filled)
  # A file that is read for no table is not one of those that a loop read.
  loop <- c("cfg <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)",
            "for (i in 1:2) n <- nrow(readr::read_csv(cfg$p[i], col_types = 'cc', lazy = FALSE))")
  one <- function(file) c(loop, sprintf("n <- nrow(utils::read.csv('%s', colClasses = 'character'))", file))
  data <- function(text) c("id,txt", "1,a", paste0("2,", text))
  pl_ways("read beside a loop", one("c.csv"), one("d.csv"),
          list(cfg.csv = c("p", "a.csv", "b.csv"), a.csv = data("b"), b.csv = data("n/a"),
               c.csv = data("c"), d.csv = data("n/a")), pl_says(new = "na_words"))
})

test_that("a step is not another one for being done twice, or after another", {
  skip_if_not_installed("readr")
  joins <- list(cfg.csv = c("path", "l.csv"), l.csv = c("id,v", "1,1", "1,2", "2,3"),
                r.csv = c("id,w", "1,1", "1,2", "2,3"))
  tables <- c("p <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)$path",
              "a <- readr::read_csv(p, show_col_types = FALSE)",
              "r <- readr::read_csv('r.csv', show_col_types = FALSE)")
  join <- "j <- merge(a, r, by = 'id')"
  pl_expect_ways(c(tables, join, join), c(tables, join), joins, label = "joined twice before")
  pl_expect_ways(c(tables, join), c(tables, join, join), joins, label = "joined twice now")
  read <- function(name, types = "'dc'") {
    sprintf("%1$s <- readr::read_csv('%1$s.csv', col_types = %2$s, lazy = LAZY)", name, types)
  }
  bind <- "all <- dplyr::bind_rows(c, b)"
  words <- list(b.csv = c("id,txt", "1,n/a", "2,b"), c.csv = c("id,txt", "3,c", "4,d"))
  for (times in list(1:2, 2:1)) {
    pl_expect_ways(c(read("b"), read("c"), rep(bind, times[[1L]])), c(read("b"), read("c"), rep(bind, times[[2L]])),
                   words, label = paste("stacked", times[[2L]], "times, and", times[[1L]], "before"),
                   later_lazy = pl_says(open = 1L), earlier_lazy = pl_says(not_before = "na_words"))
  }
  # What was found clean in the first of two reads is not asked of the second,
  # which was not looked at.
  d <- pl_reads("d", "'d.csv'")
  again <- c(d, "s <- dplyr::arrange(d, txt)", d)
  clean <- list(d.csv = pl_rows(c("a", "b")))
  bad <- list(d.csv = pl_rows(c("a", "n/a")))
  word <- pl_says(new = "na_words")
  pl_ways("read twice", again, again, clean, pl_says(new = rep("na_words", 2L)), lazy = word,
          later = word, earlier = pl_says(new = "na_words", not_before = "na_words"),
          files_after = bad)
  pl_ways("read twice, and gone", again, again, bad, pl_says(gone = 2L), lazy = pl_says(gone = 1L),
          later = pl_says(gone = 1L, open = 1L), earlier = pl_says(gone = 1L), files_after = clean)
  # One that is given another version of its table now does what it did.
  part <- "s <- sum(dplyr::arrange(dplyr::filter(d, v > 2), txt)$v)"
  more <- "d <- dplyr::filter(d, id > 1)"
  file <- function(text) list(d.csv = c("id,txt,v", "1,a,5", paste0("2,", text, ",6"), "3,b,7", "4,c,1"))
  pl_expect_ways(c(read("d", "'dcd'"), part), c(read("d", "'dcd'"), more, part), file("n/a"), label = "a step added")
  pl_expect_ways(c(read("d", "'dcd'"), more, part), c(read("d", "'dcd'"), part), file("n/a"), label = "a step taken out")
  # The step that was added may be what took the problem out.
  pl_expect_ways(c(read("d", "'dcd'"), part), c(read("d", "'dcd'"), more, part), file("n/a"), files_after = file("k"),
                 label = "a step added, and the problem gone", both_lazy = pl_says(open = 1L),
                 later_lazy = pl_says(open = 1L), earlier_lazy = pl_says(gone = 1L), both_full = pl_says(gone = 1L))
  # Nothing is known of the table a turn of a loop is given here, and one more
  # file puts the turns out of step.
  loop <- function(files) {
    c(sprintf("out <- lapply(paste0(c('%s'), '.csv'), function(f) {", paste(files, collapse = "', '")),
      "  d <- readr::read_csv(f, col_types = 'dcdc', lazy = LAZY)", "  d <- d[order(d$id), ]",
      "  d <- dplyr::filter(d, v > 1)", "  tidyr::drop_na(d, txt)", "})")
  }
  turn <- function(second) c("id,txt,v,note", "1,a,1,x", paste0("2,", second, ",2,y"), "3,b,3,z")
  turns <- list(a.csv = turn("b"), b.csv = turn("NA"), c.csv = turn("c"), d.csv = turn("d"))
  skip_if_not_installed("tidyr")
  pl_expect_ways(loop(c("a", "b", "c")), loop(c("a", "d", "b", "c")), turns, label = "a file more")
  pl_expect_ways(loop(c("a", "d", "b", "c")), loop(c("a", "b", "c")), turns, label = "a file less")
  pl_expect_ways(loop(c("a", "b", "c")), loop(c("b", "a", "c")), turns, label = "in another order")
})

test_that("a declared key is asked about in the versions of the table it is declared for", {
  skip_if_not_installed("readr")
  read <- function(name, file = "a") {
    sprintf("%s <- readr::read_csv('%s.csv', col_types = 'ddc', lazy = LAZY)", name, file)
  }
  repeats <- c("id,v,txt", "1,5,a", "1,6,b", "2,7,c")
  holds <- c("id,v,txt", "1,5,a", "3,6,b", "2,7,c")
  files <- list(a.csv = repeats, c.csv = repeats, b.csv = c("id,w", "1,3", "2,4", "3,5"))
  one <- rep("key_invalid", 1L)
  two <- rep("key_invalid", 2L)
  # A step that goes by no name has no key.
  pipe <- function(...) paste(c(read("d"), ...), collapse = " |> ")
  pl_expect_ways(pipe("dplyr::arrange(txt)", "dplyr::select(-v)"), pipe("dplyr::select(-v)", "dplyr::arrange(txt)"),
                 files, keys = list(d = "id"), label = "another order in one pipe",
                 later_lazy = pl_says(open = 1L), earlier_lazy = pl_says(not_before = one))
  # The key of one table can stand for that of another, but for one alone.
  keys <- list(t1 = "id", t2 = "id")
  apart <- c(read("t1"), read("t2", "c"))
  pl_expect_ways(apart, read("t2"), files, keys = keys, label = "the name of another table now",
                 later_lazy = pl_says(open = 2L), earlier_lazy = pl_says(not_before = one),
                 both_full = pl_says(gone = 1L))
  pl_expect_ways(read("t2"), apart, files, keys = keys, label = "the name of another table before",
                 later_lazy = pl_says(open = 1L), earlier_lazy = pl_says(not_before = two),
                 both_full = pl_says(new = one))
  # What another table's key says is no answer.
  base <- c(read("a"), "b <- readr::read_csv('b.csv', col_types = 'dd')")
  joined <- c(base, "j <- dplyr::left_join(a, b, by = 'id')")
  keys <- list(a = "id", j = "id")
  pl_expect_ways(base, joined, files, keys = keys, label = "a table made of it now",
                 both_lazy = pl_says(new = one), later_lazy = pl_says(new = one, open = 1L),
                 earlier_lazy = pl_says(new = one, not_before = one), both_full = pl_says(new = one))
  pl_expect_ways(joined, base, files, keys = keys, label = "a table made of it before",
                 both_lazy = pl_says(gone = 1L), later_lazy = pl_says(gone = 1L, open = 1L),
                 earlier_lazy = pl_says(gone = 1L, not_before = one), both_full = pl_says(gone = 1L))
  # A version that was looked at speaks for itself, and when it has all the rows
  # of the one it was made of, for that one too. One that is not there in the
  # other run is as much, or as little, known as the ones that are.
  sorted <- c(read("d"), "d <- dplyr::arrange(d, id)")
  pl_expect_ways(sorted, sorted, list(a.csv = holds), files_after = files, keys = list(d = "id"),
                 label = "it holds no longer", both_lazy = pl_says(new = one), later_lazy = pl_says(new = one),
                 earlier_lazy = pl_says(new = two), both_full = pl_says(new = two))
  pl_expect_ways(sorted, sorted, files, files_after = list(a.csv = holds), keys = list(d = "id"),
                 label = "it holds now", both_lazy = pl_says(gone = 1L), later_lazy = pl_says(gone = 2L),
                 earlier_lazy = pl_says(gone = 1L), both_full = pl_says(gone = 2L))
  more <- c(read("d"), "d <- dplyr::filter(d, v < 7)")
  pl_expect_ways(read("d"), more, files, keys = list(d = "id"), label = "a version more",
                 later_lazy = pl_says(open = 1L), earlier_lazy = pl_says(not_before = two))
  pl_expect_ways(more, read("d"), files, keys = list(d = "id"), label = "a version less",
                 later_lazy = pl_says(open = 2L), earlier_lazy = pl_says(not_before = one))
  pl_expect_ways(c(read("d"), "d <- dplyr::select(d, -id)"), more, files, keys = list(d = "id"),
                 label = "a version without the column", both_lazy = pl_says(gone = 1L),
                 later_lazy = pl_says(gone = 1L, open = 1L), earlier_lazy = pl_says(gone = 1L, not_before = two),
                 both_full = pl_says(gone = 1L))
  # Nor is it known of one that a step has made which was added, when the table
  # of that name was not looked at before.
  pl_expect_ways(read("d"), c(read("d"), "d <- dplyr::bind_rows(d, d[1, ])"), list(a.csv = holds), keys = list(d = "id"),
                 label = "a version that a step made", both_lazy = pl_says(not_before = one),
                 later_lazy = pl_says(new = one), earlier_lazy = pl_says(not_before = one),
                 both_full = pl_says(new = one))
  # Whatever lies between it and the one it was made from.
  by_way <- c(read("d"), "e <- dplyr::select(d, -v)", "d <- dplyr::arrange(e, id)")
  pl_expect_ways(read("d"), by_way, files, keys = list(d = "id"), label = "a version more, by way of another table",
                 both_lazy = pl_says(not_before = one), earlier_lazy = pl_says(not_before = two))
  # One table can go by two names, each with a key of its own.
  named <- function(by) c(read("a"), sprintf("a <- dplyr::arrange(a, %s)", by), "b <- a")
  pl_expect_ways(named("id"), named("v"), list(a.csv = repeats), keys = list(a = "id", b = "v"),
                 files_after = list(a.csv = c("id,v,txt", "1,5,a", "3,5,b", "2,7,c")), label = "two keys",
                 both_lazy = pl_says(not_before = one, open = 1L), later_lazy = pl_says(new = one, open = 2L),
                 earlier_lazy = pl_says(not_before = one, gone = 1L), both_full = pl_says(new = one, gone = 2L))
  # That the one was not looked at says nothing of the other.
  pl_expect_ways(named("id"), named("id"), list(a.csv = holds), keys = list(a = "id", b = "v"),
                 files_after = files, label = "one of two keys", both_lazy = pl_says(new = one),
                 later_lazy = pl_says(new = one), earlier_lazy = pl_says(new = two), both_full = pl_says(new = two))
})

test_that("what was found of one step is not said of another one too", {
  skip_if_not_installed("readr")
  read <- function(name, from) {
    sprintf("%s <- readr::read_csv('%s.csv', col_types = 'dc', lazy = LAZY)", name, from)
  }
  part <- function(name, from) {
    sprintf("%s <- dplyr::mutate(dplyr::filter(%s, grp == 'g1'), w = id * 2)", name, from)
  }
  group <- function(n) c("id,grp", paste(seq_len(n), rep(c("g1", "g2"), c(3L, n - 3L)), sep = ","))
  files <- list(a.csv = group(9L), b.csv = group(10L))
  most <- pl_says(new = "filter_most")
  # Each table was made of the other one, and `y` is now made of its own by the
  # call that made `x`.
  own <- c(read("x", "a"), read("y", "b"), part("x", "x"), part("y", "y"))
  crossed <- c(read("y", "a"), read("x", "b"), part("x", "y"), part("y", "x"))
  pl_ways("each made of the other", crossed, own, files, most)
  pl_ways("one made of the other", crossed[1:3], own, files, most)
  # A step that got another name is what it was, and a second one is not.
  one <- c(read("a", "a"), part("x", "a"))
  pl_ways("another name", one, c(read("a", "a"), part("y", "a")), files)
  pl_ways("one more, of the same table", one, c(one, part("y", "a")), files, most)
})

test_that("names that move on by one file do not hide a problem", {
  skip_if_not_installed("readr")
  read <- function(name, file) {
    sprintf("%s <- readr::read_csv('%s.csv', col_types = 'dc', lazy = LAZY)", name, file)
  }
  use <- function(name) sprintf("s_%1$s <- dplyr::arrange(%1$s, txt)", name)
  # The tables `names`, each of one of the files `of`.
  tables <- function(names, of) c(read(names, of), use(names))
  months <- c("jan", "feb", "mar", "apr")
  # Which months have a missing value spelled out.
  year <- function(bad) {
    stats::setNames(lapply(months %in% bad, function(is) pl_rows(c("a", if (is) "n/a" else "b"))),
                    paste0(months, ".csv"))
  }
  word <- pl_says(new = "na_words")
  gone <- pl_says(gone = 1L)
  for (names in list(c("prev", "cur"), c("m1", "m2", "m3"))) {
    n <- length(names)
    first <- tables(names, months[seq_len(n)])
    then <- tables(names, months[seq_len(n) + 1L])
    last <- months[[n + 1L]]
    move <- function(label, bad, says = pl_says()) {
      pl_ways(paste(n, "months,", label), first, then, year(bad), says)
    }
    # One finding less than it has now, and by its name the last file has it.
    move("since the second", months[-1L], word)
    move("up to the last but one", months[seq_len(n)], gone)
    move("in all", months)
    move("in the second", "feb")
    move("in the last", last, word)
    move("in the first", "jan", gone)
  }
  # The names are swapped, or one of them goes to the file of the other.
  before <- tables(c("x", "y"), c("feb", "jan"))
  for (now in list(tables(c("x", "y"), c("jan", "feb")), tables(c("x", "z"), c("jan", "feb")))) {
    pl_ways("one of two, as before", before, now, year("feb"))
    pl_ways("both, as before", before, now, year(c("jan", "feb")))
    pl_ways("both now", before, now, year("feb"), word, files_after = year(c("jan", "feb")))
    pl_ways("both before", before, now, year(c("jan", "feb")), gone, files_after = year("feb"))
  }
  # Of two columns, the file that has the name now has a problem in one.
  two <- function(name, file) {
    c(sprintf("%s <- readr::read_csv('%s.csv', col_types = 'dcc', lazy = LAZY)", name, file),
      sprintf("s_%1$s <- dplyr::arrange(%1$s, txt, note)", name))
  }
  pl_ways("two columns", two("cur", "jan"), c(two("prev", "jan"), two("cur", "feb")),
          list(jan.csv = c("id,txt,note", "1,a,c", "2,n/a,n/a"),
               feb.csv = c("id,txt,note", "1,a,c", "2,n/a,d")), word)
  # The same with paths from a list, and when that is another one now.
  top <- "cfg <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)"
  files <- c(list(cfg.csv = c("path", names(year("feb")))), year(c("feb", "mar")))
  longer <- replace(files, "cfg.csv", list(c("path", names(year("feb")), "jan.csv")))
  for (lazy in c("LAZY", "FALSE")) {
    turn <- function(name, from) {
      c(sprintf("%s <- readr::read_csv(cfg$path[%d], col_types = 'dc', lazy = %s)", name, from,
                lazy),
        use(name))
    }
    first <- c(top, turn("old", 3), turn("cur", 2))
    then <- c(top, turn("prev", 2), turn("cur", 3))
    pl_ways(paste("a name that goes to a path not read", lazy), first, then, files)
    pl_ways(paste("and the list is another one", lazy), first, then, files, files_after = longer)
  }
})

test_that("a problem in a table that was stacked can be from any of its files", {
  skip_if_not_installed("readr")
  # The files, of which the one named has a missing value spelled out.
  files <- function(bad) {
    all <- list(a.csv = pl_rows(c("a", "b")), b.csv = pl_rows(c("a", "c")), c.csv = pl_rows(c("b", "c")))
    replace(all, bad, list(pl_rows(c("a", "n/a"))))
  }
  # What is read into two tables, which are stacked, or joined, and used by themselves as well.
  lines <- function(prev, cur, all) {
    c(pl_reads("prev", sprintf("'%s.csv'", prev)), pl_reads("cur", sprintf("'%s.csv'", cur)), all,
      "prev <- dplyr::arrange(prev, txt)", "cur <- dplyr::arrange(cur, txt)")
  }
  both <- list(
    stacked = "all <- dplyr::bind_rows(prev, cur) |> dplyr::arrange(txt)",
    joined = "all <- dplyr::full_join(prev, cur, by = c('id', 'txt')) |> dplyr::arrange(txt)"
  )
  for (how in names(both)) {
    first <- lines("a", "b", both[[how]])
    then <- lines("b", "a", both[[how]])
    for (bad in c("a.csv", "b.csv")) {
      pl_ways(paste(how, "the other way round,", bad), first, then, files(bad))
    }
    # When the bad one goes, or comes, that is said of the stack and of the table by itself in a
    # run that has looked at both.
    without <- lines("b", "c", both[[how]])
    twice <- pl_says(gone = 2L)
    pl_ways(paste(how, "without it"), first, without, files("a.csv"), pl_says(gone = 1L), twice, earlier = twice)
    twice <- pl_says(new = c("na_words", "na_words"))
    pl_ways(paste(how, "with it"), without, first, files("a.csv"), pl_says(new = "na_words"), twice, later = twice)
  }
  # The bad one has another place, and a good one its place.
  pl_ways("moved on", lines("a", "b", both$stacked), lines("b", "c", both$stacked), files("b.csv"))
})

test_that("a name that went on to another file does not say which one it had", {
  skip_if_not_installed("readr")
  months <- c("jan", "feb", "mar")
  # Which months have a missing value spelled out, and the list of the files.
  year <- function(bad) {
    c(list(cfg.csv = c("path", paste0(months, ".csv"))),
      stats::setNames(lapply(months %in% bad, function(is) pl_rows(c("a", if (is) "n/a" else "b"))),
                      paste0(months, ".csv")))
  }
  read <- function(name, path) {
    c(sprintf("%s <- readr::read_csv(%s, col_types = 'ddc', lazy = LAZY)", name, path),
      sprintf("s_%1$s <- dplyr::arrange(%1$s, txt)", name))
  }
  top <- c("cfg <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)",
           "load <- function(p) {",
           "  x <- readr::read_csv(p, col_types = 'ddc', lazy = LAZY)",
           "  dplyr::arrange(x, txt)",
           "}")
  # The path of month `k`: written out, or one of those in the file of paths.
  written <- function(name, k) read(name, sprintf("'%s.csv'", months[[k]]))
  given <- function(name, k) read(name, sprintf("cfg$path[%d]", k))
  by_function <- function(name, k) sprintf("%s <- load(cfg$path[%d])", name, k)
  by_variable <- function(name, k) c(sprintf("f <- cfg$path[%d]", k), read(name, "f"))
  word <- pl_says(new = "na_words")
  again <- pl_says(not_before = "na_words")
  unsure <- pl_says(not_before = "na_words", open = 1L)
  # `cur` was the first month, and is the second one now that the first is `prev`: how each of
  # them is given.
  cases <- list(
    "written out since" = list(given, written, written),
    "no longer written out" = list(written, given, given),
    "one written out since" = list(given, written, given),
    "in the call" = list(given, given, given),
    "in a variable" = list(by_variable, by_variable, by_variable)
  )
  for (case in names(cases)) {
    this <- cases[[case]]
    ways <- function(label, bad, full = pl_says()) {
      pl_ways(paste(case, label), c(top, this[[1L]]("cur", 1)),
              c(top, this[[2L]]("prev", 1), this[[3L]]("cur", 2)), year(bad), full)
    }
    ways("in the first", "jan")
    ways("in both", c("jan", "feb"), word)
    ways("in the second", "feb", word)
  }
  # The file says which table each of them is, whatever it is called and read by. In a function
  # every table is read by one call. Of a file that is not known nothing is said by the name.
  twice <- pl_says(not_before = c("na_words", "na_words"), open = 2L)
  moved <- function(label, first, then, bad, unsure = NULL) {
    pl_by_path(label, c(top, first), c(top, then), year(bad), unsure = unsure)
  }
  moved("in a function", by_function("cur", 1), c(by_function("prev", 1), by_function("cur", 2)),
        "jan", unsure)
  both <- list(c(by_function("prev", 1), by_function("cur", 2)),
               c(by_function("prev", 2), by_function("cur", 3)))
  moved("both names", both[[1L]], both[[2L]], "feb", unsure)
  pl_ways("both names, the first two", c(top, both[[1L]]), c(top, both[[2L]]),
          year(c("jan", "feb")), pl_says(gone = 1L))
  for (how in list(given, by_function, by_variable)) {
    moved("one name goes on, the other goes", c(how("prev", 1), how("cur", 2)),
          c(how("prev", 2), how("d", 1)), c("jan", "feb"),
          if (identical(how, by_function)) twice else unsure)
    moved("swapped", c(how("x", 2), how("y", 1)), c(how("x", 1), how("y", 2)), "feb", unsure)
  }
  pl_ways("in a function, all of them", c(top, by_function("cur", 1)),
          c(top, by_function("prev", 1), by_function("cur", 2)), year(c("jan", "feb")), word)
  loaded <- function(name, k) sprintf("%s <- load('%s.csv')", name, months[[k]])
  pl_ways("swapped, both now", c(top, loaded("x", 2), loaded("y", 1)),
          c(top, loaded("x", 1), loaded("y", 2)), year("feb"), word,
          files_after = year(c("jan", "feb")))
  pl_ways("swapped, both before", c(top, loaded("x", 2), loaded("y", 1)),
          c(top, loaded("x", 1), loaded("y", 2)), year(c("jan", "feb")), pl_says(gone = 1L),
          files_after = year("feb"))
  # It is new in the first month, which is `x` now, and nothing is said of `y`.
  swapped <- function(bad, ...) pl_audit_of(year(bad), gsub("LAZY", "TRUE", c(top, ...)))
  expect_identical(pl_next_to(swapped(c("jan", "feb"), loaded("x", 1), loaded("y", 2)),
                              swapped("feb", loaded("x", 2), loaded("y", 1)), but = "x"), pl_says())
  # What the script says of how a file is read is no part of which one it is.
  told <- c("lazily <- LAZY",
            "load <- function(p, lazy) {",
            "  x <- readr::read_csv(p, col_types = 'ddc', lazy = lazy)",
            "  dplyr::arrange(x, txt)",
            "}")
  by_switch <- function(name, k) sprintf("%s <- load(cfg$path[%d], lazy = lazily)", name, k)
  moved("lazily or not", c(told, by_switch("prev", 1), by_switch("cur", 2)),
        c(told, by_switch("prev", 2), by_switch("cur", 3)), "feb")
  # A name that has gone from one file to another says nothing of the next one.
  both <- list(c(loaded("prev", 1), by_function("cur", 2)),
               c(loaded("prev", 2), by_function("cur", 3)))
  moved("one that is written out", both[[1L]], both[[2L]], "feb")
  moved("one that is written out (back)", both[[2L]], both[[1L]], "feb")
  # Nor does it stand in the way of a table that another function reads.
  other <- c(loaded("old", 2), given("d", 1))
  moved("a name that has another file", loaded("old", 1), other, "jan")
  moved("a name that had another file", other, loaded("old", 1), "jan")
  # A table can get another name and be read by another function at once.
  for (how in list(given, by_variable)) {
    moved("another name and function", by_function("cur", 1), how("raw", 1), "jan", unsure)
    moved("and another table has the name", by_function("cur", 1),
          c(how("raw", 1), by_function("cur", 2)), "jan", unsure)
  }
  # Where two tables are read by one statement, one of them can be left as it was.
  both <- c(top[[1L]], "f <- cfg$path[1]", pl_reads("a", "f"), pl_reads("b", "f"))
  pl_ways("two tables of one path", both,
          sub("(b <- .*)", "\\1 |> dplyr::mutate(w = 1)", both), year("jan"),
          later = pl_says(open = 2L), earlier = pl_says(not_before = c("na_words", "na_words")))
  # The table that has the name is asked before the one that is made by the same call.
  for (how in list(given, by_variable)) {
    other_way <- c(how("d", 2), by_function("cur", 1))
    moved("another table is read by the function", by_function("d", 2), other_way, "feb", unsure)
    pl_ways("another table, and both", c(top, by_function("d", 2)), c(top, other_way),
            year(c("jan", "feb")), word)
  }
  # The table that has the name now may be one that the other run did not look at.
  in_memory <- function(path) {
    sprintf("readr::read_delim(%s, ',', col_types = 'ddc', lazy = FALSE)", path)
  }
  two <- function(x, y) {
    c(top[[1L]], sprintf("%s <- %s", x, in_memory("cfg$path[2]")), pl_reads(y, "cfg$path[3]"))
  }
  pl_ways("one of the two was not looked at", two("nxt", "old"), two("cur", "nxt"),
          year(c("feb", "mar")), later = pl_says(open = 1L), earlier = again)
  functions <- c(top, "load_all <- function(p) {", sprintf("  x <- %s", in_memory("p")),
                 "  dplyr::arrange(x, txt)", "}")
  pl_ways("the tables change their functions",
          c(functions, "old <- load_all(cfg$path[1])", pl_reads("cur", "cfg$path[2]")),
          c(functions, "old <- load(cfg$path[1])", "cur <- load_all(cfg$path[2])"), year("jan"))
  # So it does when a table is added, whatever the others have.
  one_more <- c(by_function("a", 1), by_function("b", 2))
  pl_by_path("one more", c(top, by_function("a", 1)), c(top, one_more), year("jan"),
             pl_says(new = "na_words", gone = 1L), unsure, files_after = year("feb"))
  pl_ways("one more, all of them", c(top, by_function("a", 1)), c(top, one_more),
          year(c("jan", "feb")), word)
  # But what is read once more is the same file.
  pl_ways("once more", c(top, by_function("d", 1)),
          c(top, by_function("d", 1), "d <- load(cfg$path[1]) |> dplyr::mutate(w = 1)"), year("jan"))
})

test_that("a name does not say which file it is when the file of paths has changed", {
  skip_if_not_installed("readr")
  clean <- pl_rows(c("a", "b"))
  # With the first of its rows left out the problem is seen in `late` alone.
  late <- pl_rows(c("a", "n/a"))
  early <- pl_rows(c("n/a", "b"))
  # The files, and which of them the paths are.
  on <- function(paths, ...) c(list(cfg.csv = c("path", paste0(paths, ".csv"))), list(...))
  top <- "cfg <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)"
  by_index <- function(names) unlist(lapply(seq_along(names), function(k) pl_reads(names[[k]], sprintf("cfg$path[%d]", k))))
  sorted <- function(names) sprintf("s_%1$s <- dplyr::arrange(%1$s, txt)", names)
  word <- "na_words"
  unsure <- pl_says(not_before = word, open = 1L)
  # What was `cur` last month is `prev` now, and the script is the same.
  scripts <- list(
    "sorted" = c(by_index(c("prev", "cur")), sorted(c("prev", "cur"))),
    "in a variable" = c("p <- cfg$path[1]", pl_reads("prev", "p"), "p <- cfg$path[2]",
                        pl_reads("cur", "p"), sorted(c("prev", "cur"))),
    "joined" = c("u <- data.frame(id = as.numeric(1:4), w = 1:4)", by_index(c("prev", "cur")),
                 "l_prev <- dplyr::left_join(u, prev, by = 'id')", "s_prev <- dplyr::arrange(l_prev, txt)",
                 "l_cur <- dplyr::left_join(u, cur, by = 'id')", "s_cur <- dplyr::arrange(l_cur, txt)")
  )
  year <- list(jan.csv = clean, feb.csv = late, mar.csv = pl_rows(c("c", "d")))
  for (way in names(scripts)) {
    lines <- c(top, scripts[[way]])
    says <- function(label, ...) pl_by_path(paste(way, label, sep = ", "), lines, lines, ...)
    first <- do.call(on, c(list(c("jan", "feb")), year))
    says("moved on by one", first, unsure = unsure,
         files_after = do.call(on, c(list(c("feb", "mar")), year)))
    says("swapped", first, unsure = unsure,
         files_after = do.call(on, c(list(c("feb", "jan")), year)))
    # A problem that none of them had is new.
    new <- pl_says(new = word)
    says("a new one", do.call(on, c(list(c("jan", "mar")), year)), new, new,
         files_after = do.call(on, c(list(c("mar", "feb")), year)))
    # Of two files with the same names one has got the problem and the other has lost it.
    says("the same paths", first, pl_says(new = word, gone = 1L), unsure,
         files_after = on(c("jan", "feb"), jan.csv = late, feb.csv = clean, mar.csv = clean))
  }
  # Nobody has looked at the table that the file went to.
  lines <- c(top, by_index(c("prev", "cur")), sorted("prev"))
  year$feb.csv <- clean
  year$jan.csv <- late
  pl_ways("not looked at", lines, lines, do.call(on, c(list(c("jan", "feb")), year)),
          lazy = pl_says(open = 1L), later = pl_says(open = 1L), earlier = pl_says(),
          files_after = do.call(on, c(list(c("feb", "jan")), year)))
  # Stacked with another table the problem is found once more, and that takes no other's name.
  # Whether `three` has a new one rests on `one`, at which the earlier run did not look.
  names <- c("one", "two", "three")
  lines <- c(top, by_index(names), "all <- dplyr::bind_rows(one, two)", "all <- dplyr::arrange(all, txt)",
             sorted(c("two", "three")))
  year <- list(a.csv = clean, b.csv = late, c.csv = early, d.csv = pl_rows(c("c", "d")))
  again <- pl_says(not_before = word)
  pl_ways("in a stack", lines, lines, do.call(on, c(list(c("b", "c", "d")), year)), lazy = again,
          earlier = again, files_after = do.call(on, c(list(c("a", "b", "c")), year)))
  # The one that has the name now can be of a file whose problem nobody has seen before.
  some <- function(name) sprintf("s_%1$s <- dplyr::arrange(dplyr::filter(%1$s, v > 1), txt)", name)
  lines <- c(top, by_index(names), some("one"), sorted("two"), some("three"))
  pl_ways("not seen before", lines, lines, do.call(on, c(list(c("a", "b", "c")), year)),
          lazy = again, later = again, earlier = again,
          files_after = do.call(on, c(list(c("b", "c", "d")), year)))
})

test_that("a problem goes by the table that a run which looks at every table would find it in", {
  skip_if_not_installed("readr")
  top <- c("cfg <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)",
           "u <- data.frame(id = as.numeric(1:60), w = 'k')", "v <- data.frame(id = 0, txt = 'a')")
  read <- function(k) sprintf("readr::read_csv(cfg$path[%d], col_types = 'ddc', lazy = LAZY)", k)
  two <- function(how) c(top, sprintf(how, "prev", read(1)), sprintf(how, "cur", read(2)))
  # Three files with values of their own, the first `n` of them clean and the others `bad`.
  files <- function(paths, is_bad, bad = c("a", "n/a"), good = c("a", "b")) {
    names <- sprintf("f%d.csv", 1:3)
    rows <- Map(function(k, is) pl_rows(if (is) bad else good, id = 20 * (k - 1) + seq_along(good)),
                1:3, is_bad)
    c(list(cfg.csv = c("path", names[paths])), stats::setNames(rows, names))
  }
  word <- "na_words"
  # The tables that the paths lead to are joined onto a table of the script, or stacked with it, and
  # the list goes on by one file.
  joined <- two("%s <- dplyr::left_join(u, %s, by = 'id') |> dplyr::arrange(txt)")
  scripts <- list(
    "joined" = joined,
    "joined, and looked at later" = c(two("%s <- dplyr::left_join(u, %s, by = 'id')"),
                                      "s <- dplyr::arrange(prev, txt)", "t <- dplyr::arrange(cur, txt)"),
    "stacked" = two("%s <- dplyr::bind_rows(v, %s) |> dplyr::arrange(txt)")
  )
  for (way in names(scripts)) {
    lines <- scripts[[way]]
    ways <- function(label, before, after, ...) {
      pl_ways(paste0(way, ", ", label), lines, lines, before, ..., files_after = after)
    }
    first <- files(1:2, c(FALSE, TRUE, TRUE))
    then <- files(2:3, c(FALSE, TRUE, TRUE))
    ways("a new file has it too", first, then, pl_says(new = word))
    ways("a file that has it is gone", then, first, pl_says(gone = 1L))
    ways("one had it, and another one has", files(1:2, c(TRUE, FALSE, FALSE)),
         files(2:3, c(FALSE, TRUE, FALSE)), pl_says(new = word, gone = 1L))
    ways("nothing has changed", then, then)
  }
  # So does a table that a function looks at and gives back, which has the name it gets there.
  back <- c(top, "one <- function(p) {", pl_reads("  d", "p"), "  s <- dplyr::arrange(d, txt)", "  d", "}",
            "prev <- one(cfg$path[1])", "cur <- one(cfg$path[2])")
  pl_ways("given back", back, back, first, pl_says(new = word), files_after = then)
  pl_ways("given back (the other way round)", back, back, then, pl_says(gone = 1L), files_after = first)
  # It is the new file that is said to be new, and not the one that was there before.
  new_at <- function(before, after, files, files_after) {
    ways <- list(c("TRUE", "TRUE"), c("FALSE", "TRUE"), c("TRUE", "FALSE"), c("FALSE", "FALSE"))
    unique(vapply(ways, function(way) {
      audit <- pl_audit_of(files_after, gsub("LAZY", way[[2L]], after))
      marked <- tidyaudit:::.pl_mark_new(audit, pl_audit_of(files, gsub("LAZY", way[[1L]], before)))
      new <- Filter(function(f) isTRUE(f$new) && f$code == word, marked$flags)
      paste(vapply(new, function(f) audit$nodes[[f$node]]$stmt, character(1L)), collapse = ", ")
    }, character(1L)))
  }
  expect_length(new_at(joined, joined, first, then), 1L)
  load <- c("load <- function(p) {", pl_reads("  d", "p"), "  dplyr::arrange(d, txt)", "}")
  once <- c(load, "cur <- load('f2.csv')")
  twice <- c(load, "prev <- load('f2.csv')", "cur <- load('f3.csv')")
  expect_length(new_at(once, twice, first, first), 1L)
  # One that is about most of the values can have come about in the join.
  share <- function(paths, is_bad) files(paths, is_bad, c(1:19, "x"), rep(c("p", "q"), 10))
  code <- "text_number"
  pl_ways("in most of the values", joined, joined, share(1:2, c(FALSE, TRUE, TRUE)),
          pl_says(new = code), lazy = pl_says(not_before = c(code, code), open = 1L),
          later = pl_says(not_before = code, open = 1L),
          earlier = pl_says(new = code, not_before = code, open = 1L),
          files_after = share(2:3, c(FALSE, TRUE, TRUE)))
})

test_that("files that change places take their problems along, stacked with others or not", {
  skip_if_not_installed("readr")
  names <- sprintf("m%d", 1:3)
  top <- c("cfg <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)",
           "u <- data.frame(id = as.numeric(1:60), w = 'k')", pl_reads(names, sprintf("cfg$path[%d]", 1:3)))
  stack <- function(of) sprintf("all <- dplyr::bind_rows(%s) |> dplyr::arrange(txt)", of)
  sorted <- sprintf("s_%1$s <- dplyr::arrange(%1$s, txt)", names)
  joined <- c(top, stack("m1, m2"),
              sprintf("%1$s <- dplyr::left_join(%1$s, u, by = 'id') |> dplyr::arrange(txt)", names))
  # Four files, those that are `bad` with the problem, and a list of three of them.
  files <- function(paths, bad) {
    rows <- lapply(1:4, function(k) pl_rows(c("a", if (k %in% bad) "n/a" else "c"), id = 10 * k + 0:1))
    c(list(cfg.csv = c("path", sprintf("f%d.csv", paths))), stats::setNames(rows, sprintf("f%d.csv", 1:4)))
  }
  word <- "na_words"
  new <- pl_says(new = word)
  gone <- pl_says(gone = 1L)
  # The list has the files of `then` first and those of `now` after that, and the other way round.
  both <- function(label, lines, bad, now, says = pl_says(), back = pl_says(), then = 1:3) {
    pl_ways(label, lines, lines, files(then, bad), says, files_after = files(now, bad))
    pl_ways(paste(label, "(the other way round)"), lines, lines, files(now, bad), back,
            files_after = files(then, bad))
  }
  # The one that is `m2` now was `m3`, and there is an `m3` with a problem as well.
  both("in another order", joined, c(1, 3), c(2, 3, 1))
  both("in another order, sorted", c(top, stack("m1, m2"), sorted), c(1, 3), c(2, 3, 1))
  both("one file further, and one more has it", joined, 2:4, 2:4, new, gone)
  both("one file further, and one less has it", c(top, stack("m1, m2"), sorted), 1:2, 2:4, gone, new)
  both("one file back, and one more has it", c(top, sorted, stack("m1, m2, m3")), c(1, 4), c(4, 1, 2),
       new, gone)
  # Nobody has looked at `m1` and `m2` themselves.
  pl_ways("only stacked", c(top, stack("m1, m2"), sorted[[3L]]), c(top, stack("m1, m2"), sorted[[3L]]),
          files(1:3, 1:2), lazy = pl_says(not_before = word), later = pl_says(open = 1L),
          earlier = pl_says(not_before = c(word, word)), files_after = files(c(2, 3, 1), 1:2))
  # It is the problem of the file that nobody had read before which is new.
  for (lazily in list(c("TRUE", "TRUE"), c("FALSE", "TRUE"), c("TRUE", "FALSE"), c("FALSE", "FALSE"))) {
    base <- pl_audit_of(files(1:3, c(2, 4)), gsub("LAZY", lazily[[1L]], joined))
    audit <- pl_audit_of(files(c(4, 1, 2), c(2, 4)), gsub("LAZY", lazily[[2L]], joined))
    flags <- Filter(function(f) isTRUE(f$new), tidyaudit:::.pl_mark_new(audit, base)$flags)
    expect_match(vapply(flags, function(f) f$table, character(1L)), "m1$")
  }
  # A step without a name goes by the table that it leads to, also when the problem was first looked
  # for further down. So `a` still has it, made in another way.
  made <- function(call) c(pl_reads(c("x", "z")), paste("a <-", call), "a <- dplyr::arrange(a, txt)")
  code <- "text_number"
  pl_ways("a step without a name",
          made("dplyr::mutate(x, k = 1:14) |> dplyr::filter(k < 13) |> dplyr::select(-k)"),
          made("rbind(as.data.frame(x), z)"),
          list(x.csv = pl_rows(c(1:11, "x", 12, "y"), id = 1:14), z.csv = pl_rows(20:32, id = 21:33)),
          pl_says(), lazy = pl_says(open = 1L))
})

test_that("a read without a name is asked about by its verb when it has another file now", {
  skip_if_not_installed("readr")
  word <- "na_words"
  made <- function(name, then = "s") {
    c("p <- readr::read_lines('cfg.txt', lazy = LAZY)", "u <- data.frame(id = as.numeric(1:4), w = 'k')",
      sprintf("%s <- dplyr::left_join(u, %s, by = 'id')", name, sub("^ <- ", "", pl_reads("", "p[1]"))),
      sprintf("%s <- dplyr::mutate(%s, txt = toupper(txt))", then, name))
  }
  files <- list(f1.csv = pl_rows(c("a", "n/a", "b")), f2.csv = pl_rows(c("a", "n/a", "b", "c")),
                f3.csv = pl_rows(c("a", "n/a", "b", "d")), f4.csv = pl_rows(c("a", "b", "c", "n/a")))
  now <- function(file) c(files, cfg.txt = file)
  # The table that was made of it has another name. The join hands on the unread text when the rows
  # of `u` have their matches in order, and has looked at it when one is missing.
  pl_ways("a table that has another name", made("a"), made("b"), now("f1.csv"),
          pl_says(gone = 1L), lazy = pl_says(gone = 1L, open = 1L), later = pl_says(gone = 1L, open = 1L),
          earlier = pl_says(gone = 1L), files_after = now("f2.csv"))
  # Nobody has looked at the text before it was changed, so it may have been in the file.
  pl_ways("a changed table that has another name", made("a", "a"), made("b", "b"), now("f2.csv"),
          pl_says(), lazy = pl_says(not_before = word, open = 1L), later = pl_says(open = 1L),
          earlier = pl_says(not_before = word), files_after = now("f3.csv"))
  # The table is still there, and was clean, but some of the rows of the file never got there.
  stack <- c(made("a")[[1L]], "v0 <- data.frame(id = 0, txt = 'a')",
             sprintf("a <- dplyr::bind_rows(v0, dplyr::slice_head(%s, n = 3))",
                     sub("^ <- ", "", pl_reads("", "p[1]"))))
  pl_ways("a stack of some of its rows", stack, stack, now("f4.csv"), pl_says(),
          lazy = pl_says(not_before = word), earlier = pl_says(not_before = word),
          files_after = now("f3.csv"))
})

test_that("a table that is read in the call of another step is the same, lazily or not", {
  # A column can be called `lazy` as well.
  strip <- function(text) tidyaudit:::.pl_lazily_or_not(text, nested = TRUE)
  expect_identical(strip("left_join(u, readr::read_csv(f('a)b'), n_max = 3, lazy = TRUE), by = 'id')"),
                   "left_join(u, readr::read_csv(f('a)b'), n_max = 3), by = 'id')")
  expect_identical(strip("bind_rows(vroom(\"a\", altrep = lazily), b, lazy = 1)"), "bind_rows(vroom(\"a\"), b, lazy = 1)")
  for (same in c("mutate(d, lazy = a)", "f(read_csv(p, lazy = TRUE", "")) expect_identical(strip(same), same)
  skip_if_not_installed("readr")
  joined <- function(name) {
    c("u <- data.frame(id = as.numeric(1:9), w = 1)",
      sprintf("%s <- dplyr::left_join(u, readr::read_csv('a.csv', col_types = 'ddc', lazy = LAZY), by = 'id')", name))
  }
  before <- pl_audit_of(list(a.csv = pl_rows(c("a", "b"))), gsub("LAZY", "TRUE", joined("j")))
  expect_true("join_unmatched" %in% pl_codes(before))
  pl_ways("another name", joined("j"), joined("k"), list(a.csv = pl_rows(c("a", "b"))))
})

test_that("a table is known by its file, whatever reads it and whatever it is called", {
  skip_if_not_installed("readr")
  paths <- c("jan.csv", "feb.csv", "mar.csv", "apr.csv", "may.csv")
  reader <- function(name, call) {
    c(paste(name, "<- function(p) {"),
      sprintf("  x <- readr::%s, col_types = 'ddc', lazy = LAZY)", call), "  dplyr::arrange(x, txt)", "}")
  }
  top <- c("cfg <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)",
           "paths <- readr::read_lines('cfg.txt', lazy = LAZY)",
           reader("load", "read_csv(p"), reader("load2", "read_delim(p, delim = ','"))
  # The files, of which those of the months `bad` have a missing value spelled out, and the
  # lists of them.
  files <- function(bad) {
    c(list(cfg.csv = c("path", paths), cfg.txt = paths),
      stats::setNames(lapply(substr(paths, 1, 3) %in% bad, function(is) pl_rows(c("a", if (is) "n/a" else "b"))),
                      paths))
  }
  ways <- function(label, before, after, bad, ...) {
    pl_ways(label, c(top, before), c(top, after), files(bad), ...)
  }
  # Compares the scripts in this order and in the other one.
  both <- function(label, one, two, bad, new = character(), gone = character()) {
    ways(label, one, two, bad, pl_says(new = new, gone = length(gone)))
    ways(paste(label, "(back)"), two, one, bad, pl_says(new = gone, gone = length(new)))
  }
  known <- function(name, k) sprintf("%s <- load('%s')", name, paths[[k]])
  given <- function(name, k, by = "load") sprintf("%s <- %s(cfg$path[%s])", name, by, k)
  # Both functions read other files too.
  rest <- c(given("z", 4), given("y", 5, "load2"))
  loop <- function(name, by = "load") sprintf("for (p in cfg$path[1:2]) %s <- %s(p)", name, by)
  for (bad in list("jan", c("jan", "feb"))) {
    both("another function in a loop", c(rest, loop("cur")), c(rest, loop("cur", "load2")), bad)
    both("another name and function in a loop", c(rest, loop("cur")), c(rest, loop("raw", "load2")),
         bad)
  }
  by_index <- function(name, by = "load", k = "1:2") {
    sprintf("for (i in %s) %s <- %s(cfg$path[i])", k, name, by)
  }
  both("by index, another function", c(rest, by_index("cur")), c(rest, by_index("cur", "load2")),
       "jan")
  both("by index, another name and function", c(rest, by_index("cur")),
       c(rest, by_index("raw", "load2")), "feb")
  both("by index, and one by itself", c(rest, by_index("cur")), c(rest, given("raw", 2, "load2")),
       "feb")
  both("another name and function", c(rest, given("cur", 1)), c(rest, given("raw", 1, "load2")),
       "jan")
  both("and another table has the name", c(rest, given("cur", 1)),
       c(rest, "k <- 1", "f <- cfg$path[k]", "raw <- load2(f)", given("cur", 2)), "jan")
  both("two loops, the first goes", c(by_index("a"), by_index("b", k = "3:4")),
       by_index("b", k = "3:4"), "apr")
  both("a table, and a loop next to it", known("d", 1), c(known("x", 1), by_index("d", k = "2:1")),
       "jan", new = "na_words")
  # What is read into a list has no table's name.
  both("a list, and a loop by index", c(rest, "all <- lapply(cfg$path[1:2], load)"),
       c(rest, by_index("cur", "load2")), "jan")
  # One file that was read in two ways.
  two_ways <- function(names) {
    sprintf("%s <- readr::read_csv('jan.csv', col_types = '%s')", names, c("ddc", "dd_"))
  }
  both("read in two ways", two_ways(c("a", "b")), rev(two_ways(c("c", "d"))), "jan")
  # Two tables of one name are of two files.
  twice <- c(given("x", 1), given("x", 2))
  ways("one name twice", twice, twice, "jan", pl_says(new = "na_words", gone = 1L),
       files_after = files("feb"))
  # The name goes to the file of another table.
  both("the name goes to the file of another", c(known("x", 3), given("cur", 2)),
       known("cur", 3), "mar")
  stays <- paste(known("x", 3), "|> dplyr::mutate(w = 1)")
  both("and that one stays", c(stays, given("cur", 2)), c(stays, known("cur", 3)), c("feb", "mar"),
       new = "na_words", gone = "na_words")
  # What a step makes of a table goes by the table.
  ratio <- function(name, k) {
    c(given(name, k), sprintf("%1$s <- dplyr::mutate(%1$s, r = 1 / v)", name))
  }
  zeros <- replace(files(character()), c("jan.csv", "feb.csv"), list(pl_rows(c("a", "b"), v = 0:1)))
  pl_ways("what a step makes of it", c(top, ratio("prev", 1), ratio("cur", 2)),
          c(top, ratio("prev", 2), ratio("d", 1)), zeros)
  # The list of the paths need not be a table.
  text <- list(
    in_the_call = function(name, k) sprintf("%s <- load(paths[%d])", name, k),
    in_a_variable = function(name, k) {
      c(sprintf("f <- paths[%d]", k), sprintf("%s <- load(f)", name))
    }
  )
  for (way in names(text)) {
    from <- text[[way]]
    by_other <- function(name, k) sub("load", "load2", from(name, k), fixed = TRUE)
    others <- c(from("z", 4), by_other("y", 5))
    both(paste("one more", way), from("a", 1), c(from("a", 1), from("b", 5)), "may",
         new = "na_words")
    both(paste("moved on", way), c(from("prev", 1), from("cur", 2)),
         c(from("prev", 2), from("cur", 3)), "feb")
    both(paste("another name and function", way), c(others, from("cur", 1)),
         c(others, by_other("raw", 1)), "jan")
    both(paste("one renamed, and one more", way), c(from("a", 1), from("b", 1)),
         c(from("a", 1), from("c", 1), from("d", 2)), c("jan", "feb"), new = "na_words")
  }
})

test_that("a step on the way to a table goes by the table where one run has no such step", {
  skip_if_not_installed("readr")
  rows <- function(w) c("id,v,w", "1,5,2", paste0("2,6,", w), "3,8,4")
  files <- list(cfg.csv = c("path", "a.csv"), a.csv = rows(0))
  mended <- replace(files, "a.csv", list(rows(3)))
  read <- "readr::read_csv(%s, col_types = 'ddd', lazy = LAZY)"
  cfg <- "cfg <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)"
  for (path in c("'a.csv'", "cfg$path[1]")) {
    # The problem comes in at a step inside of the function, or at the last one.
    inside <- c(cfg, "load <- function(p) {", paste("  x <-", sprintf(read, "p")),
                "  dplyr::mutate(dplyr::mutate(x, r = v / w), z = 1)", "}",
                sprintf("cur <- load(%s)", path))
    apart <- c(cfg, paste("cur <-", sprintf(read, path), "|> dplyr::filter(id > 1)"),
               "cur <- dplyr::mutate(cur, r = v / w)")
    pl_ways(paste("no function now", path), inside, apart, files)
    pl_ways(paste("a function now", path), apart, inside, files)
    gone <- pl_says(gone = 1L)
    pl_ways(paste("no function now, and mended", path), inside, apart, files, gone,
            files_after = mended)
    pl_ways(paste("a function now, and mended", path), apart, inside, files, gone,
            files_after = mended)
    new <- pl_says(new = "infinite")
    pl_ways(paste("no function now, and worse", path), inside, apart, mended, new,
            files_after = files)
    pl_ways(paste("a function now, and worse", path), apart, inside, mended, new,
            files_after = files)
  }
})

test_that("a name that goes to another step does not hide a problem", {
  skip_if_not_installed("readr")
  files <- list(a.csv = pl_rows(c("a", "c", "b")),
                b.csv = pl_rows(c("a", "n/a", "b"), id = 4:6))
  word <- "na_words"
  new <- pl_says(new = word)
  gone <- pl_says(gone = 1L)
  unsure <- pl_says(not_before = word)
  lost <- pl_says(open = 1L)
  put <- function(name, letter) {
    sprintf("%s <- dplyr::mutate(d, txt = sub('%s', 'n/a', txt))", name, letter)
  }
  one <- c(pl_reads("d", "'a.csv'"), put("k", "a"))
  moved <- c(pl_reads("d", "'a.csv'"), put("m", "a"), put("k", "c"))
  pl_ways("another step has the name", one, moved, files, new, unsure, unsure, unsure)
  pl_ways("another step had the name", moved, one, files, gone, lost, lost, lost)
  pl_ways("names that move on by one step", c(one, put("l", "c")), moved, files)
  part <- pl_says(not_before = word, gone = 1L)
  pl_ways("and one that is gone", c(one, put("z", "b")), moved, files,
          pl_says(new = word, gone = 1L), lazy = pl_says(not_before = word, open = 1L),
          later = part, earlier = part)
  # What the other run met with again further down can have the name too.
  sorted <- function(name, from) sprintf("%s <- dplyr::arrange(%s, txt)", name, from)
  files$a.csv <- pl_rows(c("a", "n/a", "b"))
  before <- c(pl_reads("d", "'a.csv'"), sorted("k", "d"))
  now <- c(pl_reads("d2", "'a.csv'"), pl_reads("k", "'b.csv'"), sorted("k", "k"))
  expect_identical(pl_in_full(before, now, files), new)
  expect_identical(pl_in_full(now, before, files), gone)
})

test_that("a loop over files and a statement for each of them are set against each other", {
  skip_if_not_installed("readr")
  new <- pl_says(new = "na_words")
  gone <- pl_says(gone = 1L)
  # Files with a missing value spelled out, but for those that are clean.
  months <- function(...) {
    names <- c("jan", "feb", "mar")
    bad <- names %in% c(...)
    stats::setNames(Map(function(word, from) pl_rows(c("a", word, "b"), id = from + 1:3),
                        ifelse(bad, "n/a", "c"), c(0, 3, 6)), paste0(names, ".csv"))
  }
  sorted <- function(name) sprintf("%1$s <- dplyr::arrange(%1$s, txt)", name)
  one <- function(name, month) c(pl_reads(name, sprintf("'%s.csv'", month)), sorted(name))
  loop <- function(...) {
    files <- toString(sprintf("'%s.csv'", c(...)))
    c(sprintf("for (p in c(%s)) {", files), pl_reads("d", "p"), sorted("d"), "}")
  }
  # The name of the table in the loop is that of another file now.
  apart <- c(one("x", "feb"), one("d", "mar"))
  pl_ways("a loop before", loop("jan", "feb"), apart, months("feb", "mar"), new)
  pl_ways("a loop now", apart, loop("jan", "feb"), months("feb", "mar"), gone)
  more <- c(one("y", "jan"), loop("feb", "mar"))
  pl_ways("one before, and a loop now", one("d", "jan"), more, months("jan", "mar"), new)
  pl_ways("a loop before, and one now", more, one("d", "jan"), months("jan", "mar"), gone)
  # Some steps of the loop make a table that the audit knows of nothing further up.
  fewer <- loop("feb", "jan")
  more <- append(fewer, c("d <- d[!is.na(d$v), ]", "d <- dplyr::mutate(d, w = v * 2)"), 3L)
  pl_ways("steps that were taken out of a loop", more, fewer, months("jan"))
  pl_ways("steps that were put into a loop", fewer, more, months("jan"))
  by_id <- function(name, month) sub("txt)", "txt, id)", one(name, month), fixed = TRUE)
  pl_ways("another call now", loop("jan", "feb"), c(by_id("x", "feb"), by_id("d", "mar")),
          months("feb", "mar"), new)
  # The same steps in a function that is called for each file.
  load <- c("load <- function(p) {", pl_reads("d", "p"), "dplyr::arrange(d, txt)", "}")
  call <- function(name, month) sprintf("%s <- load('%s.csv')", name, month)
  once <- c(load, call("cur", "jan"))
  twice <- c(load, call("prev", "jan"), call("cur", "feb"))
  pl_ways("once, then for two", once, twice, months("jan", "feb"), new)
  pl_ways("for two, then once", twice, once, months("jan", "feb"), gone)
  pl_ways("another file by the name", once, c(load, call("cur", "feb")), months("jan", "feb"))
  given <- function(name) {
    c(pl_reads("jan"), pl_reads("feb"), pl_reads("mar"),
      "none <- function(x) {", "y <- dplyr::filter(x, v > 9)", "dplyr::arrange(y, id)", "}",
      "a <- none(jan)", sprintf("b <- none(%s)", name))
  }
  pl_ways("given another table", given("feb"), given("mar"), months())
  # The filter was done with one file twice, and is done with each of two now.
  untold <- function(name) {
    c(pl_reads("jan"), pl_reads("feb"),
      "none <- function(x) {", "y <- dplyr::filter(x, v > 9)", "y[!is.na(y$v), ]", "}",
      sprintf("a <- none(%s)", name), "b <- none(feb)")
  }
  other <- pl_says(new = "empty_result", gone = 1L)
  pl_ways("given one more table", untold("feb"), untold("jan"), months(), other)
  # A turn is that of another table when it has read the same file, and is not known to be when the
  # reader keeps nothing of the path.
  top <- c("cfg <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)",
           "few <- function(p) {", pl_reads("d", "p"), "dplyr::filter(d, v < 9)", "}")
  files <- c(list(cfg.csv = c("path", "jan.csv", "feb.csv", "mar.csv")), months())
  files$feb.csv <- pl_rows(c("a", "c", "b"), v = 11:13)
  each <- c(top, sprintf("%s <- few(cfg$path[%d])", c("x", "y", "z"), 1:3))
  one_name <- c(top, sprintf("d <- few(cfg$path[%d])", 1:3))
  unsure <- pl_says(not_before = c("empty_result", "filter_none", "filter_none"), open = 1L)
  pl_by_path("one name now", each, one_name, files, unsure = unsure)
  pl_by_path("one name before", one_name, each, files, unsure = unsure)
  # So is the one that `x` was read from.
  none <- function(name, path, first = "arrange(%s, v)") {
    c(pl_reads(name, path), sprintf(paste0("%s <- dplyr::", first), name, name),
      sprintf("%1$s <- dplyr::filter(%1$s, v > 9)", name))
  }
  alone <- c(top[[1L]], none("d", "'jan.csv'"))
  for (first in c("arrange(%s, v)", "mutate(%s, w = v * 2)")) {
    and_all <- c(top[[1L]], none("x", "'jan.csv'"), "for (i in 1:2) {",
                 none("d", "cfg$path[i]", first), "}")
    for (paths in list(c("jan.csv", "feb.csv"), c("feb.csv", "jan.csv"))) {
      two <- c(list(cfg.csv = c("path", paths)), months())
      twice <- rep("empty_result", 2L)
      pl_ways("one of them by itself, and all now", alone, and_all, two, pl_says(new = twice))
      pl_ways("one of them by itself, and all before", and_all, alone, two, pl_says(gone = 2L))
    }
  }
  # What one of them did is new when there is one more of them.
  turns <- c(top, "for (i in seq_len(nrow(cfg))) d <- few(cfg$path[i])")
  files$cfg.csv <- c("path", "mar.csv", "feb.csv")
  longer <- replace(files, "cfg.csv", list(c("path", "jan.csv", "mar.csv", "feb.csv")))
  pl_by_path("one more file in front", turns, turns, files, pl_says(new = "filter_none"), unsure,
             files_after = longer)
})

test_that("one problem that was met with in two tables is one", {
  skip_if_not_installed("readr")
  bad <- list(a.csv = pl_rows(c("a", "n/a", "b")), b.csv = pl_rows(c("a", "n/a", "b"), id = 4:6),
              c.csv = pl_rows(c("a", "n/a", "b"), id = 7:9))
  lines <- c(pl_reads("a"), "a <- dplyr::arrange(a, txt)", "g <- dplyr::group_by(a, id, v)",
             "h <- dplyr::ungroup(g) |> dplyr::filter(txt != 'zz')")
  pl_ways("in a table and in what is made of it", lines, lines, bad)
  # The parts of one table, of which another one has it now.
  parts <- c(pl_reads("d"), "one <- function(g) dplyr::arrange(dplyr::filter(d, v == g), txt)",
             "x <- one(1)", "y <- one(2)")
  part <- function(...) list(d.csv = pl_rows(c(...), v = c(1, 2, 1, 2)))
  pl_ways("in the other part", parts, parts, part("n/a", "b", "c", "e"),
          files_after = part("a", "n/a", "c", "e"))
  pl_ways("in both parts", parts, parts, part("n/a", "n/a", "c", "e"))
  # Two tables that were stacked, by a call that tells which they are and by one
  # that does not.
  stack <- function(call, second = "b") {
    c(pl_reads("a"), pl_reads("b", sprintf("'%s.csv'", second)),
      sprintf("s <- dplyr::bind_rows(%s)", call))
  }
  told <- function(label, before, after) {
    pl_ways(label, before, after, bad, later = pl_says(open = 2L),
            earlier = pl_says(not_before = rep("na_words", 2L)))
  }
  told("stacked by name now", stack("list(a, b)"), stack("a, b"))
  told("stacked from a list now", stack("a, b"), stack("list(a, b)"))
  told("another one of them", stack("list(a, b)"), stack("a, b", "c"))
  # A table that is written and read again, and the path of it not on record: `y`
  # had the problem before too, by way of `x`.
  skip_if_not_installed("vroom")
  again <- function(from, to) {
    read <- function(name, path) {
      sprintf("%s <- vroom::vroom(%s, col_types = 'ddc', altrep = FALSE)", name, path)
    }
    c("cfg <- utils::read.csv('cfg.csv')", read("x", from), sprintf("readr::write_csv(x, %s)", to),
      read("y", to), "y <- dplyr::arrange(y, txt)")
  }
  files <- c(list(cfg.csv = c("path", "a.csv", "tmp.csv")), bad["a.csv"])
  ways <- list(again("'a.csv'", "'tmp.csv'"), again("cfg$path[1]", "cfg$path[2]"))
  expect_identical(pl_in_full(ways[[1L]], ways[[2L]], files), pl_says())
  expect_identical(pl_in_full(ways[[2L]], ways[[1L]], files), pl_says())
})

test_that("what two runs found is not set against each other over and over", {
  skip_if_not_installed("readr")
  asked <- 0L
  counted <- function(name) {
    real <- get(name, asNamespace("tidyaudit"))
    function(...) {
      asked <<- asked + 1L
      real(...)
    }
  }
  testthat::local_mocked_bindings(
    .pl_alike = counted(".pl_alike"), .pl_may_stand_for = counted(".pl_may_stand_for"),
    .package = "tidyaudit"
  )
  expect_few <- function(before, after, files, files_after = files) {
    earlier <- pl_run_on(files, gsub("LAZY", "FALSE", before))
    asked <<- 0L
    audit <- pl_run_on(files_after, gsub("LAZY", "TRUE", after), earlier)
    expect_length(audit$notes, 0L)
    expect_lt(asked, 5 * length(audit$nodes))
  }
  # Loops over files, some of which have the problem, that come in another order.
  names <- sprintf("f%02d.csv", 1:16)
  files <- lapply(1:16, function(i) {
    pl_rows(c("a", if (i %% 3 == 0 || i == 1) "n/a" else "c"), id = 2 * i + 1:2)
  })
  files <- stats::setNames(files, names)
  loop <- c("for (i in seq_len(nrow(cfg))) {", "d <- utils::read.csv(cfg$path[i])",
            "d <- dplyr::filter(d, v > 0)", "}")
  lines <- c("cfg <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)", rep(loop, 3L))
  paths <- function(names) c(files, list(cfg.csv = c("path", names)))
  expect_few(lines, lines, paths(names), paths(rev(names)))
  # Tables made of one that has it, whose names all move on by one.
  parts <- function(from) {
    each <- "t%1$d <- dplyr::arrange(dplyr::filter(d, id > %2$d), txt)"
    c(pl_reads("d"), sprintf(each, from + 1:20, 1:20))
  }
  expect_few(parts(0L), parts(1L), list(d.csv = pl_rows(rep(c("n/a", "b", "c"), 20))))
})

test_that("two findings of one kind are one only when they say the same", {
  skip_if_not_installed("readr")
  read <- function(types) sprintf("d <- readr::read_csv('d.csv', col_types = '%s', lazy = LAZY)", types)
  rows <- list(d.csv = c("id,day,note", "1,3,a", "1,2,b", "2,1,c", "3,5,d"))
  kept <- pl_says(new = "distinct_arbitrary")
  pl_expect_ways(c(read("ddc"), "u <- dplyr::distinct(d, id)"),
                 c(read("ddc"), "u <- dplyr::distinct(d, id, .keep_all = TRUE)"), rows, kept, kept, kept, kept,
                 label = "whether the other columns are kept")
  merged <- c("a <- readr::read_csv('l.csv', col_types = 'cc', lazy = LAZY)", "b <- utils::read.csv('r.csv')",
              "j <- merge(a, b, by = 'code')")
  codes <- function(code) list(l.csv = c("code,v", "11,x", "12,y"), r.csv = c("code,w", paste0(code, ",p"), "12,q"))
  type <- c("join_key_type", "types_guessed")
  pl_expect_ways(merged, merged, codes("11a"), files_after = codes("11"), label = "the type of a key",
                 both_lazy = pl_says(new = type), later_lazy = pl_says(new = type, open = 1L),
                 earlier_lazy = pl_says(new = type), both_full = pl_says(new = type, gone = 1L))
  amounts <- list(d.csv = c("id,amt", "1,5", "2,n/a", "3,-1", "4,8"))
  made <- function(f) c(read("dc"), sprintf("d <- dplyr::mutate(d, amt = %s(amt))", f))
  pl_expect_ways(made("trimws"), made("as.numeric"), amounts, label = "what a change of type did",
                 both_lazy = pl_says(new = c("type_changed", "warning"), open = 1L),
                 later_lazy = pl_says(new = c("type_changed", "warning"), open = 1L),
                 earlier_lazy = pl_says(new = c("coercion_na", "warning")),
                 both_full = pl_says(new = c("coercion_na", "warning")))
  # The columns whose types were guessed are known, but for those that lost
  # their zeros, for which the file is read again.
  guess <- c("p <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)$path",
             "d <- readr::read_csv(p, show_col_types = FALSE)")
  ids <- function(...) list(cfg.csv = c("path", "m.csv"), m.csv = c(...))
  number <- ids("id,v", "1,5", "2,6")
  text <- ids("id,v", "001,5", "002,6")
  other <- ids("id,zip,v", "1,3,5", "2,4,6")
  new <- pl_says(new = "types_guessed")
  open <- pl_says(not_before = "types_guessed")
  pl_expect_ways(guess, guess, number, label = "a column that was guessed")
  pl_expect_ways(guess, guess, number, open, new, open, new, files_after = text, label = "one less")
  pl_expect_ways(guess, guess, other, open, new, open, new, files_after = number, label = "one of two less")
  pl_expect_ways(guess, guess, number, earlier_lazy = new, both_full = new, files_after = other, label = "one more")
  # Where the types were declared, none was guessed.
  declared <- sub("show_col_types = FALSE", "col_types = 'cd'", guess, fixed = TRUE)
  pl_expect_ways(declared, guess, text, new, new, new, new, label = "none before")
})

test_that("a finding in a table that was not looked at before the end is asked about up to where it was read", {
  skip_if_not_installed("readr")
  steps <- c("d <- readr::read_csv('d.csv', col_types = 'dDc', lazy = LAZY)", "d <- dplyr::group_by(d, id, day)",
             "d <- dplyr::ungroup(d)", "d <- dplyr::arrange(d, txt)")
  row <- c("1,2020-01-02,a", "2,2020-01-03,n/a", "3,2020-01-04,c")
  file <- function(...) list(d.csv = c("id,day,txt", ...))
  new <- pl_says(new = "na_words")
  unsure <- pl_says(not_before = "na_words")
  # The dates that the rows are grouped by are not in memory, and so the grouped table
  # is one that the audit does not follow: it can have had rows more.
  pl_ways("grouped", steps, steps, file(sub("n/a", "b", row)), new, lazy = unsure, earlier = unsure,
          files_after = file(row))
  cut <- append(steps, "d <- d[1, ]", 2L)
  pl_ways("a row that was there", cut, cut, file(row), lazy = unsure, earlier = unsure,
          files_after = file(row[c(2, 1, 3)]))
  open <- pl_says(open = 1L)
  pl_ways("a row that is there", cut, cut, file(row[c(2, 1, 3)]), lazy = open, later = open,
          files_after = file(row))
})

test_that("a column that was out of sight is asked about where it was last seen", {
  skip_if_not_installed("readr")
  skip_if_not_installed("tidyr")
  file <- function(...) list(d.csv = pl_rows(c(...), id = c(1, 1, 2)))
  there <- file("a", "n/a", "c")
  first <- file("n/a", "a", "c")
  # Each leaves the first row of a group, or of all.
  ways <- list(
    "in a table" = "e <- d |> tidyr::nest(.by = id) |> dplyr::mutate(data = lapply(data, head, 1)) |> tidyr::unnest(data)",
    "in a list" = "e <- d |> dplyr::summarise(txt = list(txt[1]), .by = id) |> tidyr::unnest(txt)",
    "in a list of its name" = "e <- d |> dplyr::mutate(txt = as.list(txt)) |> dplyr::slice(1) |> tidyr::unnest(txt)",
    "step by step" = c("e <- tidyr::nest(d, .by = id)", "e$data <- lapply(e$data, head, 1)", "e <- tidyr::unnest(e, data)")
  )
  unsure <- pl_says(not_before = "na_words")
  new <- pl_says(new = "na_words")
  # What a full run found in the file could not be looked for in one that did not read it.
  open <- pl_says(open = 1L)
  for (name in names(ways)) {
    lines <- c(pl_reads("d"), ways[[name]])
    pl_ways(name, lines, lines, there, lazy = unsure, later = open, earlier = unsure, files_after = first)
    pl_ways(paste(name, "(back)"), lines, lines, first, lazy = open, later = open, earlier = unsure,
            files_after = there)
    pl_ways(paste(name, "(new)"), lines, lines, file("b", "a", "c"), new, lazy = unsure, earlier = unsure,
            files_after = first)
  }
  # The values were in another column for a while, which has the problem too.
  long <- "e <- d |> dplyr::mutate(w = 'b') |> tidyr::pivot_longer(c(txt, w)) |> dplyr::slice(1:2) |> tidyr::pivot_wider()"
  lines <- c(pl_reads("d"), long)
  pl_ways("among others", lines, lines, there, lazy = unsure, later = open, earlier = unsure, files_after = first)
  # A column made anew is another one, but goes by the same name.
  anew <- c(pl_reads("d"), "e <- d |> dplyr::mutate(u = paste0(txt, '')) |> dplyr::select(-txt) |> dplyr::slice(1)",
            "e <- dplyr::mutate(e, txt = u)")
  pl_ways("made anew", anew, anew, there, lazy = unsure, earlier = unsure, files_after = first,
          later = pl_says(not_before = "na_words", open = 1L))
  # When none went by its name before, it is known.
  other <- c(pl_reads("d"), "e <- dplyr::mutate(dplyr::slice(d, 1), u = paste0(txt, ''))", "e <- dplyr::select(e, -txt)")
  pl_ways("another name", other, other, there, new, files_after = first, later = pl_says(new = "na_words", open = 1L),
          earlier = pl_says(new = "na_words", not_before = "na_words"))
})

test_that("what was found clean in a table goes for one that it has all of", {
  skip_if_not_installed("readr")
  read <- c(pl_reads("a"), pl_reads("b"))
  keys <- list(a = "id", s = "id")
  words <- "na_words"
  both <- c("key_invalid", words)
  says <- function(clean, worse, all, ways) {
    for (way in names(ways)) {
      said <- pl_says_above(read, paste("s <-", way), clean, worse, keys)
      expect_identical(said,
                       list(known = as.character(ways[[way]]), open = setdiff(all, ways[[way]])),
                       label = way)
    }
  }
  b <- pl_rows(c("u", "v", "w"), id = 4:6)
  clean <- list(a.csv = pl_rows(c("x", "y", "z")), b.csv = b)
  # For each way to make a clean `s`, what that says of `a`.
  says(clean, list(a.csv = pl_rows(c("x", "n/a", "z"), id = c(1, 2, 2)), b.csv = b), both, list(
    "dplyr::bind_rows(a, b)" = both, "dplyr::union_all(a, b)" = both, "dplyr::arrange(a, id, txt)" = both,
    "dplyr::full_join(a, b, by = c('id', 'txt'))" = both, "dplyr::left_join(a, b, by = c('id', 'txt'))" = both,
    "dplyr::right_join(b, a, by = c('id', 'txt'))" = both, "merge(a, b, by = c('id', 'txt'), all = TRUE)" = both,
    "dplyr::left_join(b, a, by = c('id', 'txt'))" = NULL, "dplyr::right_join(a, b, by = c('id', 'txt'))" = NULL,
    "dplyr::inner_join(a, b, by = c('id', 'txt'))" = NULL, "merge(a, b, by = c('id', 'txt'))" = NULL,
    "dplyr::count(a, txt)" = words, "dplyr::distinct(a, txt)" = words, "dplyr::intersect(a, a)" = NULL
  ))
  # Of a row that is there twice these leave one, and with it a key that holds.
  says(list(a.csv = c(clean$a.csv, "3,3,z"), b.csv = b),
       list(a.csv = pl_rows(c("x", "n/a", "z", "z"), c(1:3, 3), c(1:3, 3)), b.csv = b),
       c("duplicate_rows", both), list(
    "dplyr::union(a, b)" = words, "dplyr::distinct(a)" = words, "dplyr::count(a, id, txt)" = words,
    "dplyr::count(a, id)" = NULL, "dplyr::distinct(a, id, .keep_all = TRUE)" = NULL,
    "dplyr::distinct(a, id, txt = tolower(txt))" = NULL
  ))
  # It takes two values for these, and nearly all of them for those.
  pair <- "category_variants"
  says(clean, list(a.csv = pl_rows(c("Rome", "ROME", "z")), b.csv = b), pair, list(
    "dplyr::bind_rows(a, b)" = pair, "dplyr::count(a, txt)" = pair,
    "dplyr::inner_join(a, b, by = c('id', 'txt'))" = NULL
  ))
  b <- pl_rows(letters)
  says(list(a.csv = pl_rows(letters[1:20]), b.csv = b),
       list(a.csv = pl_rows(c(1:19, "x")), b.csv = b), "text_number", list(
    "dplyr::bind_rows(a, b)" = NULL, "dplyr::arrange(a, txt)" = "text_number"
  ))
})

test_that("a clean table says nothing of what was left out of it, or only looked at", {
  skip_if_not_installed("readr")
  read <- c(pl_reads("a"), pl_reads("b"))
  bad <- c("x", "y", "n/a")
  unsure <- pl_says(not_before = "na_words")
  # The row with the word was dropped, for there was one with that `v`.
  dropped <- "s <- dplyr::distinct(a, v, .keep_all = TRUE) |> dplyr::arrange(txt)"
  files <- list(a.csv = pl_rows(bad, v = c(1, 2, 2)), b.csv = pl_rows(letters[1:3]))
  gone <- pl_says(gone = 1L)
  pl_ways("rows that were dropped", c(read, dropped), read, files, gone,
          later = pl_says(gone = 1L, open = 1L),
          earlier = pl_says(not_before = "na_words", gone = 1L))
  # As many rows as `b` has, and none of them.
  beside <- "s <- dplyr::filter(a, !id %in% b$id) |> dplyr::arrange(txt)"
  stacked <- "s <- dplyr::bind_rows(a, b) |> dplyr::arrange(txt)"
  files <- list(a.csv = pl_rows(letters[1:3]), b.csv = pl_rows(bad, id = 5:7))
  pl_ways("a table that a filter looked at", c(read, beside), c(read, stacked), files,
          lazy = unsure, later = pl_says(not_before = "na_words", open = 1L), earlier = unsure)
  # A step that changes nothing is part of the next one, and nothing is said of
  # it, whatever there is.
  skip_if_not_installed("tidyr")
  read <- pl_reads("a")
  pipe <- c(read, paste("k <- tidyr::replace_na(a, list(txt = '')) |>",
                        "dplyr::mutate(txt = toupper(txt))"))
  pl_ways("a step that is part of another", pipe, pipe, list(a.csv = pl_rows(bad)),
          later = pl_says(open = 1L), earlier = unsure)
  pl_ways("and new", pipe, pipe, list(a.csv = pl_rows(letters[1:3])), pl_says(new = "na_words"),
          earlier = unsure, files_after = list(a.csv = pl_rows(bad)))
})

test_that("a table that is clean for the rows it has says nothing of the ones it does not", {
  skip_if_not_installed("readr")
  read <- "a <- readr::read_csv('a.csv', col_types = 'dcc', lazy = LAZY)"
  file <- function(...) list(a.csv = c("id,txt,grp", paste(1:4, c(...), c("x", "x", "y", "y"), sep = ",")))
  files <- file("n/a", "b", "c", "d")
  # These make as many rows as there were, and not the same ones, or give the
  # column values of their own.
  steps <- c(
    "a row twice" = "dplyr::slice(a, c(2, 2, 3, 4))",
    "a row twice, by order()" = "a[order(a$id)[c(2, 2, 3, 4)], ]",
    "a group without rows" = "dplyr::reframe(a, id = id[id > 2], .by = txt)",
    "a column made by a call" = "dplyr::count(a, dplyr::across(txt, ~ dplyr::na_if(.x, 'n/a')))",
    "a column under a name that is put in" = "dplyr::distinct(a, !!'txt' := dplyr::na_if(txt, 'n/a'))"
  )
  for (name in names(steps)) {
    pl_unseen(name, c(read, paste("s <-", steps[[name]], "|> dplyr::arrange(txt)")), files)
  }
  pl_unseen("a value that is mended in its place", c(read, "a[order(a$id)[1], 'txt'] <- 'b'"), files)
  for (rows in c("a[c(2, 2, 3, 4), ]", "a[c(2, 2, 3, 4), ][order(a$id), ]")) {
    pl_unseen(rows, c(read, paste("s <-", rows), "k <- dplyr::count(s, txt)"), files)
  }
  # Nor do parts that have as many rows together as the table: one of them can be
  # there twice, and so can a row.
  part <- function(name, what) sprintf("%s <- dplyr::arrange(dplyr::filter(a, %s), txt)", name, what)
  half <- c(part("s", "grp == 'y'"), part("w", "grp == 'y'"))
  pl_unseen("a part, twice", c(read, half), files)
  pl_unseen("each part once", c(read, part("s", "grp == 'x' & id > 1"), part("w", "grp == 'y'")), files)
  pl_unseen("a pair of which each part has one", c(read, part("s", "grp == 'x'"), part("w", "grp == 'y'")),
            file("Rome", "b", "ROME", "d"), "category_variants")
})

test_that("a check that saw a part of a column says nothing of all of it", {
  skip_if_not_installed("readr")
  opts <- tidyaudit:::.pl_default_opts()
  few <- list(sample_above = 9L, sample_size = 3L, max_variants = 4L)
  testthat::local_mocked_bindings(.pl_default_opts = function() utils::modifyList(opts, few),
                                  .package = "tidyaudit")
  read <- c(pl_reads("a"), pl_reads("b"))
  # Of a table with more rows a sample is read: the word is in the one of `a`, and
  # not in the one of `s`.
  many <- list(a.csv = pl_rows(c("n/a", "a", "b", sprintf("w%02d", 4:12))))
  pl_unseen("a sample of the rows", c(read[1], "s <- dplyr::arrange(a, txt)"), many)
  # Sorted the other way round it is in that one.
  middle <- list(a.csv = pl_rows(c("n/a", sprintf("a%02d", 1:6), sprintf("w%02d", 1:5))))
  pl_ways("another sample of the rows", c(read[1], "s <- dplyr::arrange(a, txt)"),
          c(read[1], "s <- dplyr::arrange(a, dplyr::desc(txt))"), middle,
          lazy = pl_says(not_before = "na_words"), earlier = pl_says(not_before = "na_words"))
  # The spellings of too many categories are not compared.
  stack <- c(read, "s <- dplyr::bind_rows(a, b)")
  pl_unseen("too many categories", stack,
            list(a.csv = pl_rows(c("Rome", "ROME", "c")), b.csv = pl_rows(c("d", "e", "f"))),
            "category_variants")
  # That a number is too large to be exact is said of a column of whole ones.
  whole <- gsub("ddc", "dd", stack)
  pl_unseen("next to fractions", whole, list(a.csv = c("id,v", "1,100000000000000000", "2,5"),
                                             b.csv = c("id,v", "3,1.5", "4,2.5")), "inexact_number")
})

test_that("a column of one table is not that of another by the same name", {
  skip_if_not_installed("readr")
  read <- c("a <- readr::read_csv('a.csv', col_types = 'ccc', lazy = LAZY)",
            "b <- readr::read_csv('b.csv', col_types = 'cc', lazy = LAZY)")
  # `j` has the `txt` of `a`, and the one of `b` is another column of it.
  lines <- c(read, "j <- dplyr::full_join(a, b, by = c(cust = 'id'), suffix = c('', '.b'))",
             "j <- dplyr::arrange(j, txt)", "j <- dplyr::select(j, id, txt)")
  pl_unseen("a column of the first table", lines,
            list(a.csv = c("id,cust,txt", "1,k7,p", "2,k8,q"), b.csv = c("id,txt", "k7,n/a", "k8,x")), n = 2L)
  # They are joined by the `id` of `b`, and `j` has the one of `a`. In `a` it is the same
  # when each row of that has its match, and in `b` it has another name.
  lines <- c(read, "j <- dplyr::right_join(a, b, by = c(cust = 'id'))", "j <- dplyr::arrange(j, id)")
  keys <- function(...) list(a.csv = c("id,cust,memo", "p1,k7,p", ...), b.csv = c("id,txt", "k7,x", "n/a,y"))
  pl_unseen("a key that goes by the other name", lines, keys("p2,n/a,q"), n = 1L)
  pl_unseen("a key that goes by the other name, and not all match", lines, keys("p2,n/a,q", "p3,k9,r"), n = 2L)
  # The names of the tables take the place of `txt`.
  lines <- c(sub("ccc", "cc", read), "s <- dplyr::bind_rows(x = a, y = b, .id = 'txt')",
             "s <- dplyr::arrange(s, id)")
  names_of <- list(a.csv = c("id,txt", "k1,n/a", "k2,b"), b.csv = c("id,txt", "k3,c", "k4,d"))
  pl_unseen("the names of the tables", lines, names_of)
  lines <- c(sub("ccc", "cc", read), "from <- 'txt'",
             "s <- dplyr::bind_rows(x = dplyr::arrange(a, id), y = dplyr::arrange(b, id), .id = from)")
  pl_unseen("the names of the tables, by a variable", lines, names_of)
  lines <- c("s <- c(x = 'a.csv', y = 'b.csv') |>",
             "  lapply(function(p) dplyr::arrange(readr::read_csv(p, col_types = 'cc', lazy = LAZY), id)) |>",
             "  dplyr::bind_rows(.id = 'txt')", "k <- dplyr::count(s, txt)")
  pl_unseen("the names of the files", lines, names_of)
  # What the key of `j` holds can have come with either table.
  read <- c("a <- readr::read_csv('a.csv', col_types = 'cd', lazy = LAZY)", read[2])
  files <- function(cust) {
    list(a.csv = c("cust,amt", paste(cust, 1:3, sep = ",")), b.csv = c("id,name", "k1,x", "k2,y", "n/a,z"))
  }
  made_by <- function(join, ...) {
    lines <- c(read, paste("j <-", join))
    pl_ways(join, lines, lines, files(c("k1", "k2", "k3")), pl_says(new = "na_words", gone = 1L), ...,
            files_after = files(c("k1", "k2", "n/a")))
  }
  twice <- c("na_words", "na_words")
  for (join in c("right_join", "full_join")) {
    made_by(sprintf("dplyr::%s(a, b, by = c(cust = 'id'))", join),
            lazy = pl_says(not_before = "na_words", gone = 1L),
            later = pl_says(not_before = "na_words", gone = 1L, open = 1L),
            earlier = pl_says(not_before = twice, gone = 1L))
  }
  # merge() reads no key that vroom can tell apart by itself.
  made_by("merge(a, b, by.x = 'cust', by.y = 'id', all = TRUE)", lazy = pl_says(open = 1L),
          later = pl_says(open = 3L), earlier = pl_says(not_before = twice))
})

test_that("a step that was given a table which is not on record says nothing of where it comes from", {
  skip_if_not_installed("readr")
  read <- c(pl_reads("a"), pl_reads("b"))
  files <- list(a.csv = pl_rows(c("a", "n/a", "c")), b.csv = pl_rows(c("d", "e", "f"), id = 4:6))
  words <- "na_words"
  # Which tables are in a list that is written as a call is not on record.
  stack <- "s <- dplyr::bind_rows(list(a, b))"
  pl_ways("a list", read, c(read, stack), files, pl_says(new = words), lazy = pl_says(not_before = words),
          later = pl_says(new = words, open = 1L), earlier = pl_says(not_before = c(words, words)))
  pl_unseen("a list, in both", c(read, stack), files)
  # `s` was made of `a`, and is made of `e` now, which came from `b`.
  again <- c(read, "e <- dplyr::count(b, id)", "s <- dplyr::arrange(a, id)", "s <- e[order(e$n), ]")
  pl_unseen("a name that is used again", again, files)
  # Of rbind() no more than the verb is on record: under another name it can be
  # another step, and the pair in it another one.
  read <- c(read, "p <- dplyr::arrange(dplyr::filter(b, id < 5), txt)")
  files <- list(a.csv = pl_rows(c("x", "y")), b.csv = pl_rows(c("X", "x"), id = 4:5))
  either <- pl_says(not_before = "category_variants", open = 1L)
  pl_ways("rbind() under another name", c(read, "e <- rbind(a, p)"), c(read, "k <- rbind(a, p)"), files,
          lazy = either, later = either, earlier = either)
})

test_that("a problem may have come from any table further up that a step names", {
  skip_if_not_installed("readr")
  # The row with the word was left out, the rest was looked at, and is clean. Then
  # a statement goes back to the first table, of which it is not on record.
  read <- c(pl_reads("a"), "b <- dplyr::arrange(dplyr::filter(a, v > 1), txt)")
  files <- list(a.csv = pl_rows(c("n/a", "p", "q", "r")))
  clean <- list(a.csv = pl_rows(c("s", "p", "q", "r")))
  back <- list(
    "a row in a bind" = "b <- dplyr::bind_rows(b, a[1, ])",
    "a row in a bind, before the rest" = "b <- dplyr::bind_rows(a[1, ], b)",
    "a row in a bind of three" = c("p <- dplyr::filter(a, v > 1)",
                                   "b <- dplyr::bind_rows(b, p, a[1, ])"),
    "a value in a mutate" = "b <- dplyr::mutate(b, txt = dplyr::coalesce(a$txt[id - 1], txt))",
    "rows in a loop" = "for (i in 1:2) b <- rbind(b, a[i, ])",
    "a function of the script" = c("look <- function(i) paste0(a$txt[i], '')",
                                   "b <- dplyr::mutate(b, txt = look(id - 1))"),
    "a value kept by an earlier statement" = c("x <- paste0(a$txt, '')",
                                               "b <- dplyr::mutate(b, txt = x[id - 1])")
  )
  for (name in names(back)) {
    pl_ways(name, read, c(read, back[[name]]), files, lazy = pl_says(not_before = "na_words"),
            later = pl_says(open = 1L), earlier = pl_says(not_before = "na_words"))
    unsure <- pl_says(not_before = "na_words")
    pl_ways(paste(name, "(the word is new)"), c(read, back[[name]]), c(read, back[[name]]), clean,
            pl_says(new = "na_words"), lazy = unsure, earlier = unsure, files_after = files)
  }
  # One that names no other table brought the word in itself. A name is that of the
  # last table that was called so, however it was made.
  pl_ways("a word in the script", read, c(read, "b <- dplyr::mutate(b, txt = replace(txt, 1, 'n/a'))"),
          clean, pl_says(new = "na_words"))
  for (name in c("a", "b")) {
    lines <- c(pl_reads("a"), paste(name, "<- dplyr::arrange(dplyr::filter(a, v > 1), txt)"))
    row <- sprintf("%1$s <- rbind(%1$s, data.frame(id = 9, v = 9, txt = 'n/a'))", name)
    pl_ways(paste("a row in the script:", name), lines, c(lines, row), clean, pl_says(new = "na_words"))
  }
  # One that chooses rows by another table takes no values from it. Which ones it left
  # out is not known, and nobody looked at these.
  chosen <- c(pl_reads("a"), pl_reads("d"), "p <- dplyr::arrange(dplyr::filter(a, v > 1), txt)",
              "b <- dplyr::left_join(dplyr::select(p, id), d, by = 'id')",
              "b <- dplyr::arrange(dplyr::filter(b, id %in% a$id), txt)")
  pl_ways("rows chosen by another table", chosen, chosen, c(files, list(d.csv = clean$a.csv)),
          pl_says(new = "na_words"), lazy = pl_says(not_before = "na_words"),
          later = pl_says(new = "na_words", open = 1L),
          earlier = pl_says(not_before = c("na_words", "na_words")),
          files_after = c(files, list(d.csv = pl_rows(c("s", "n/a", "q", "r")))))
})

test_that("a part of a table that is cut in a call has not all that is in the table", {
  skip_if_not_installed("readr")
  read <- c(pl_reads("d"), pl_reads("z"))
  file <- function(...) list(d.csv = pl_rows(c(...)), z.csv = pl_rows(c("x", "y"), id = 8:9))
  unsure <- pl_says(not_before = "na_words")
  # The table it is put into has the name of the one it was cut from, by which two full
  # runs say that the problem was there. The audit does not know that it is made of it.
  for (step in c("d <- dplyr::bind_rows(d[1, ], z)", "d <- dplyr::bind_rows(d[1, ], z[1, ])",
                 "d <- dplyr::bind_rows(list(z, d[1, ]))", "d <- d[1, ]\nd <- dplyr::bind_rows(list(d, z))")) {
    lines <- c(read, step)
    # Of `z` it is known that it went into it, and by the name alone it may be from there.
    whole <- step == "d <- dplyr::bind_rows(d[1, ], z)"
    pl_ways(step, lines, lines, file("a", "n/a"), lazy = unsure, files_after = file("n/a", "a"),
            later = if (whole) pl_says(not_before = "na_words", open = 1L) else pl_says(),
            earlier = pl_says(not_before = c("na_words", "na_words")))
  }
  # Whole ones are known when what they were put into is.
  lines <- c(read, "s <- dplyr::bind_rows(list(d, z))")
  new <- pl_says(new = "na_words")
  pl_ways("whole tables", lines, lines, file("a", "b"), pl_says(new = c("na_words", "na_words")), lazy = new,
          later = new, earlier = pl_says(new = "na_words", not_before = "na_words"), files_after = file("n/a", "b"))
})

test_that("a function of the script that reads a file may give no more than a part of it", {
  skip_if_not_installed("readr")
  read <- "readr::read_csv(f, col_types = 'ddc', lazy = LAZY)"
  top <- "files <- c('jan.csv', 'feb.csv')"
  two <- function(...) list(jan.csv = pl_rows(c(...)), feb.csv = pl_rows(c("d", "e"), id = 8:9))
  one <- function(...) paste("one <- function(f)", sprintf(..., read))
  new <- pl_says(new = "na_words")
  gone <- pl_says(gone = 1L)
  unsure <- pl_says(not_before = "na_words")
  lost <- pl_says(open = 1L)
  stacks <- c(
    "s <- dplyr::bind_rows(lapply(files, one))", "s <- dplyr::bind_rows(lapply(files, function(f) one(f)))",
    "s <- dplyr::bind_rows(one('jan.csv'), one('feb.csv'))", "s <- do.call(rbind, lapply(files, one))",
    "all <- function(p) {\n  l <- lapply(p, one)\n  dplyr::bind_rows(l)\n}\ns <- all(files)"
  )
  # The word is in the first row of the file, and then in the second. What the function
  # gives has it only then, so a run that looked at no more does not know about the file.
  cuts <- c("rows by their place" = one("{\n  d <- %s\n  d[-1, ]\n}"), "the last rows" = one("utils::tail(%s, 2)"),
            "a value" = one("{\n  d <- %s\n  d$txt[1] <- 'ok'\n  d\n}"))
  for (name in names(cuts)) for (stack in stacks) {
    # A table of its own that is cut, and has the word now, is known by itself.
    if (startsWith(stack, "all") && name != "a value") next
    lines <- c(top, cuts[[name]], stack)
    pl_ways(paste(name, "|", stack), lines, lines, two("n/a", "b", "c"), lazy = unsure,
            later = pl_says(not_before = "na_words", open = 1L), earlier = unsure, files_after = two("a", "n/a", "c"))
    pl_ways(paste(name, "|", stack, "(back)"), lines, lines, two("a", "n/a", "c"), lazy = lost, later = lost,
            earlier = pl_says(not_before = "na_words", open = 1L), files_after = two("n/a", "b", "c"))
  }
  # One that does no more than read gives all of it, and so does what a verb gives.
  hands_on <- c("no more" = one("%s"), "in braces" = one("{\n  suppressWarnings(%s)\n}"),
                "by another one" = paste0(sub("^one", "get", one("%s")), "\none <- function(p) get(p)"))
  for (name in names(hands_on)) for (stack in stacks) {
    lines <- c(top, hands_on[[name]], stack)
    pl_ways(paste(name, "|", stack), lines, lines, two("a", "b", "c"), new, files_after = two("a", "n/a", "c"))
    pl_ways(paste(name, "|", stack, "(back)"), lines, lines, two("a", "n/a", "c"), gone, files_after = two("a", "b", "c"))
  }
  lines <- c(top, one("dplyr::mutate(%s, file = f)"), stacks[[1L]])
  pl_ways("and a verb", lines, lines, two("a", "b", "c"), new, files_after = two("a", "n/a", "c"))
  # The one that was called is the one the script had made by then.
  late <- c(top, "one <- NULL", "source('one.R')", stacks[[1L]], one("%s"))
  cut <- gsub("LAZY", "lazy", cuts[["the last rows"]], fixed = TRUE)
  files <- function(...) c(two(...), list(one.R = cut))
  late <- c("lazy <- LAZY", late)
  pl_ways("made again later", late, late, files("n/a", "b", "c"), lazy = unsure,
          later = pl_says(not_before = "na_words", open = 1L), earlier = unsure, files_after = files("a", "n/a", "c"))
})

test_that("a stack says which of its tables it was given for certain", {
  skip_if_not_installed("readr")
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  for (f in c("a.csv", "b.csv")) writeLines(pl_rows(c("x", "y")), file.path(dir, f))
  given <- function(stack) {
    audit <- pl_in_dir(dir, pl_run(c(
      "one <- function(f) readr::read_csv(f, col_types = 'ddc')", "part <- function(f) one(f)[1, ]",
      "z <- one('b.csv')", "l <- list(z, one('a.csv'))", paste("s <-", stack)
    )))
    node <- pl_named(audit, "s")
    x <- c(audit, list(rules = new.env(parent = emptyenv())))
    assign("code", lapply(audit$statements, function(st) st$code), envir = x$rules)
    vapply(node$parents, function(up) tidyaudit:::.pl_was_given(x, node, up), logical(1L), USE.NAMES = FALSE)
  }
  expect_identical(given("dplyr::bind_rows(z, one('a.csv'))"), c(TRUE, TRUE))
  expect_identical(given("dplyr::bind_rows(z, part('a.csv'))"), c(TRUE, FALSE))
  expect_identical(given("dplyr::bind_rows(l)"), c(TRUE, TRUE))
  expect_identical(given("dplyr::bind_rows(z, dplyr::filter(z, v > 1))"), c(TRUE, TRUE))
  expect_identical(given("dplyr::bind_rows(z, dplyr::filter(z, v > 1)[1, ])"), c(TRUE, FALSE))
  expect_identical(given("dplyr::bind_rows(lapply(c('a.csv', 'b.csv'), one))"), c(TRUE, TRUE))
  expect_identical(given("dplyr::bind_rows(lapply(c('a.csv', 'b.csv'), function(f) one(f)))"), c(TRUE, TRUE))
  expect_identical(given("dplyr::bind_rows(lapply(c('a.csv', 'b.csv'), function(f) part(f)))"), c(FALSE, FALSE))
})

test_that("with no step to ask, the name says in which tables a problem may be now", {
  skip_if_not_installed("readr")
  read <- pl_reads("x")
  word <- "x <- dplyr::mutate(x, txt = replace(txt, 3, 'n/a'))"
  use <- "s <- dplyr::filter(x, v > 1)"
  file <- function(..., y = "h") list(x.csv = pl_rows(c(...)), y.csv = pl_rows(c("e", "f", "g", y)))
  clean <- file("a", "b", "d", "c")
  bad <- file("a", "b", "n/a", "c")
  new <- pl_says(new = "na_words")
  gone <- pl_says(gone = 1L)
  unsure <- pl_says(not_before = "na_words")
  lost <- pl_says(open = 1L)
  # A step of the script writes the word. Then that is gone, and the file has it.
  for (after in list(use, NULL, c("x <- dplyr::mutate(x, v = 1)", use))) {
    before <- append(c(read, after), word, max(1L, length(after)))
    label <- paste("in the file now:", paste(after, collapse = "; "))
    pl_ways(label, before, c(read, after), clean, lazy = lost, later = lost, files_after = bad)
    pl_ways(paste(label, "(back)"), c(read, after), before, bad, lazy = unsure, earlier = unsure,
            files_after = clean)
  }
  # The table had it before, as a step without a name found, from the file or not.
  pipe <- c(read, "x <- x |> dplyr::mutate(txt = trimws(txt)) |> dplyr::filter(v > 0)")
  pl_ways("had it before", pipe, c(pipe, word), bad, lazy = unsure, earlier = unsure, files_after = clean)
  pl_ways("had it before (back)", c(pipe, word), pipe, clean, lazy = lost, later = lost, files_after = bad)
  # What such a step made of a file that is the same is not what another step makes of it.
  made <- sub("trimws(txt)", "replace(txt, 2, 'n/a')", pipe, fixed = TRUE)
  both <- pl_says(not_before = "na_words", open = 1L)
  pl_ways("made it before", made, c(pipe, word), clean, pl_says(new = "na_words", gone = 1L), lazy = both,
          earlier = both)
  # The same file has what it had, and a run that looked at it then knows.
  pl_ways("the same file", c(read, word, use), c(read, use), clean, gone, lazy = lost)
  pl_ways("the same file (back)", c(read, use), c(read, word, use), clean, new, lazy = unsure)
  # A table that had the name before is another one.
  second <- c(read, "x <- readr::read_csv('y.csv', col_types = 'ddc', lazy = LAZY)")
  pl_ways("another table before", c(second, word), second, clean, gone, lazy = lost)
  pl_ways("that has it now", c(second, word), second, clean, lazy = lost, later = lost,
          files_after = file("a", "b", "d", "c", y = "n/a"))
})

test_that("a name does not say of a problem that it was there when it may be from another table", {
  skip_if_not_installed("readr")
  # `x` is a file first, and then that file with `z` below it, where the word always was.
  read <- c(pl_reads("x"), pl_reads("z"))
  file <- function(...) list(x.csv = pl_rows(c(...)), z.csv = pl_rows(c("d", "n/a"), id = 8:9))
  clean <- file("a", "b", "c")
  bad <- file("a", "n/a", "c")
  unsure <- pl_says(not_before = "na_words")
  both_unsure <- pl_says(not_before = c("na_words", "na_words"))
  new <- pl_says(new = "na_words")
  gone <- pl_says(gone = 1L)
  stacked <- "x <- dplyr::bind_rows(x, z)"
  for (stack in c(stacked, "x <- Reduce(rbind, list(x, z))", "both <- function(a, b) rbind(a, b)\nx <- both(x, z)",
                  "x <- dplyr::mutate(dplyr::bind_rows(x, z), txt = trimws(txt))")) {
    lines <- c(read, stack, "s <- dplyr::arrange(x, txt)")
    pl_ways(stack, lines, lines, clean, new, lazy = pl_says(), later = pl_says(open = 1L),
            earlier = both_unsure, files_after = bad)
    pl_ways(paste(stack, "(back)"), lines, lines, bad, gone, lazy = pl_says(),
            later = pl_says(open = 2L), earlier = unsure, files_after = clean)
  }
  # When it is found in the second `x` by itself, that one had it, and the first one did not.
  whole <- c(read, stacked, "s <- dplyr::arrange(x, txt)")
  pieces <- sub("x, z", "x[1:3, ], z[1:2, ]", whole, fixed = TRUE)
  pl_ways("in pieces now", whole, pieces, clean, new, lazy = pl_says(), later = pl_says(open = 1L),
          earlier = both_unsure, files_after = bad)
  pl_ways("in pieces before", pieces, whole, bad, gone, lazy = pl_says(),
          later = pl_says(open = 2L), earlier = unsure, files_after = clean)
  # With no other table that it may be from the name says that it was there.
  lines <- c(pl_reads("x"), "x <- dplyr::arrange(x, txt)")
  pl_ways("one table", lines, lines, bad)
  # A table that is read in the call of a step is a part of the one that the step makes.
  top <- c("cfg <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)",
           "u <- data.frame(id = 1:9, w = 9:1)")
  joined <- function(name, k) {
    sprintf(paste0("%s <- dplyr::left_join(u, readr::read_csv(cfg$path[%d], col_types = 'ddc', ",
                   "lazy = LAZY), by = 'id')"), name, k)
  }
  paths <- function(...) list(cfg.csv = c("path", ...))
  lines <- c(top, joined("a", 1), joined("b", 2))
  pl_ways("read in a call", lines, lines, c(paths("x.csv", "z.csv"), clean), new,
          files_after = c(paths("x.csv", "z.csv"), bad))
  # The reads, which have no name, are told by their files.
  pl_ways("read in a call, by other paths", lines, lines, c(paths("x.csv", "z.csv"), clean), new,
          files_after = c(paths("x.csv", "z.csv", "x.csv"), bad))
})

test_that("the name of a table that a problem only passed through does not say that it was there", {
  skip_if_not_installed("readr")
  # `txt` had it before, and `note` has it now, which is called `txt` further down.
  reads <- "d <- readr::read_csv('d.csv', col_types = 'dcc', lazy = LAZY)"
  lines <- c(reads, "d <- d |> dplyr::select(id, txt = note, note = txt) |> dplyr::arrange(id)",
             "e <- dplyr::mutate(d, txt = paste0(txt, ''))")
  bad <- list(na_words = c("n/a", rep("b", 19)), text_number = c("x", 1:19))
  file <- function(...) list(d.csv = c("id,txt,note", paste(1:20, ..., sep = ",")))
  for (code in names(bad)) {
    unsure <- pl_says(not_before = code)
    twice <- c(code, code)
    pl_ways(paste("another column:", code), lines, lines, file(bad[[code]], letters[1:20]),
            pl_says(new = twice, gone = 2L), lazy = unsure, later = pl_says(not_before = code, open = 2L),
            earlier = pl_says(not_before = twice), files_after = file(letters[1:20], bad[[code]]))
  }
})

test_that("what a step may have made is not taken for what was found further up", {
  skip_if_not_installed("readr")
  read <- "d <- readr::read_csv('d.csv', col_types = 'dcc', lazy = LAZY)"
  file <- function(...) list(d.csv = c("id,txt,note", ...))
  then <- file("1,n/a,a", "2,b,c")
  # `txt` is made of `note`, which has the word now. Before, `txt` had it, and was put right.
  lines <- c(read, "e <- dplyr::mutate(d, txt = paste0(note, ''))")
  pl_ways("made of another column", lines, lines, then, pl_says(new = c("na_words", "na_words"), gone = 1L),
          lazy = pl_says(new = "na_words"), later = pl_says(not_before = "na_words", open = 1L),
          earlier = pl_says(new = "na_words", not_before = "na_words"), files_after = file("1,a,n/a", "2,b,c"))
  # It was there when the file is the same as it was, whatever is done to it now.
  # And whatever the file, when the step did no more than change the case of it.
  sorted <- c(read, "k <- dplyr::arrange(d, id)")
  unsure <- pl_says(not_before = "na_words")
  for (made in c("paste0(txt, '')", "tolower(txt)")) {
    added <- c(sorted, sprintf("e <- dplyr::mutate(k, txt = %s)", made))
    pl_ways("a new step on the same file", sorted, added, then, lazy = unsure, later = pl_says(open = 1L),
            earlier = unsure)
    pl_ways("a new step on another file", sorted, added, then, lazy = unsure,
            later = pl_says(not_before = if (made == "tolower(txt)") character() else "na_words", open = 1L),
            earlier = unsure, files_after = file("1,b,a", "2,n/a,c"))
  }
  # One that leaves out rows can make what is said of a share of the values: nearly all
  # of the text was numbers before, and now it is so of the rows that are left.
  numbers <- function(...) list(a.csv = pl_rows(c(11:29, ...)))
  lines <- c(pl_reads("a"), "s <- dplyr::filter(a, nchar(txt) < 3) |> dplyr::arrange(txt)")
  new <- pl_says(new = "text_number")
  pl_ways("a share of the values", lines, lines, numbers("xyz"), pl_says(new = "text_number", gone = 1L),
          lazy = new, later = pl_says(not_before = "text_number", open = 1L), earlier = new,
          files_after = numbers("x", "xyz", "xyz2", "xyz3"))
  # By another name it is another finding.
  before <- c(read, "s <- dplyr::arrange(d, txt)")
  after <- c(read, "e <- dplyr::mutate(d, word = txt)", "s <- dplyr::arrange(e, word)")
  pl_ways("by another name", before, after, then, pl_says(new = "na_words"), lazy = unsure, later = unsure)
})

test_that("a join that gives every row of a table once leaves nothing out", {
  skip_if_not_installed("readr")
  read <- c(pl_reads("a"), "k <- data.frame(id = as.numeric(IDS), w = 1)")
  file <- function(...) list(a.csv = pl_rows(c(11:29, ...)))
  # Each finding is about one of the rows, or about a share of all of them.
  says <- function(label, step, ids, words = TRUE, share = words) {
    lines <- c(gsub("IDS", ids, read, fixed = TRUE), step, "s <- dplyr::arrange(j, txt)")
    codes <- c("na_words", "text_number")
    unsure <- pl_says(new = codes[c(words, share)], not_before = codes[!c(words, share)])
    pl_ways(paste0(label, ": ", step), lines, lines, file("30"), pl_says(new = codes), lazy = unsure,
            earlier = unsure, files_after = file("n/a"))
  }
  every <- c("left_join(a, k, by = 'id')", "right_join(k, a, by = 'id')", "full_join(a, k, by = 'id')",
             "inner_join(a, k, by = 'id')", "semi_join(a, k, by = 'id')")
  for (join in every) says("a match for each", paste0("j <- dplyr::", join), "1:20")
  for (join in every[1:3]) says("not a match for each", paste0("j <- dplyr::", join), "1:12")
  says("no match", "j <- dplyr::anti_join(a, k, by = 'id')", "30:32")
  says("a match for each", "j <- merge(a, k, by = 'id')", "1:20")
  says("not a match for each", "j <- merge(a, k, by = 'id', all.x = TRUE)", "1:12")
  # With more rows there is another share of them.
  for (join in every[1:4]) says("some twice", paste0("j <- dplyr::", join), "c(1:20, 1:3)", share = FALSE)
  # It can be the second table as well, when each of its rows has a match.
  says("a match for each", "j <- dplyr::left_join(k, a, by = 'id')", "1:20")
  says("some twice", "j <- dplyr::left_join(k, a, by = 'id')", "c(1:20, 1:3)", share = FALSE)
  # As many rows are not the same ones, when one was left out and another one is there twice.
  for (join in c("inner_join(a, k, by = 'id')", "right_join(a, k, by = 'id')", "left_join(k, a, by = 'id')")) {
    says("one for another", paste0("j <- dplyr::", join), "c(1, 1, 3:20)", words = FALSE)
  }
  # Of two rows that match, the second one was left out, and that is the one with the word.
  lines <- c(gsub("IDS", "1:19", read, fixed = TRUE),
             "j <- dplyr::left_join(k, a, by = 'id', multiple = 'first')", "s <- dplyr::arrange(j, txt)")
  twice <- function(...) list(a.csv = pl_rows(c(11:28, ...), id = c(1:19, 19)))
  pl_ways("the first match", lines, lines, twice("x", "n/a"), lazy = pl_says(not_before = "na_words"),
          later = pl_says(open = 2L), files_after = twice("n/a", "x"),
          earlier = pl_says(not_before = c("na_words", "near_unique", "text_number")))
})

test_that("a step that changes no more than the case of a text and the space around it is known by its call", {
  tidies <- function(call, own = NULL) tidyaudit:::.pl_only_tidies(call, "txt", own)
  yes <- expression(
    mutate(d, txt = tolower(txt)), dplyr::mutate(d, txt = trimws(toupper(txt))), mutate(d, v = 1, txt = trimws(txt)),
    mutate(txt = str_squish(txt), .data = d), transform(d, txt = as.character(txt)), mutate(d, txt = (txt)),
    mutate(d, across(everything(), tolower)), mutate(d, across(c(txt, note), ~ base::trimws(.x))),
    mutate(d, across(where(is.character), function(x) trimws(x))), transmute(d, txt = str_to_lower(txt))
  )
  no <- expression(
    mutate(d, txt = sub("a", "b", txt)), mutate(d, txt = tolower(note)), mutate(d, txt = trimws(txt, whitespace = "a")),
    mutate(d, txt = tolower(txt), txt = paste(txt)), mutate(d, v = 1), mutate(d, txt), mutate(d, trimws(txt)),
    mutate(d, across(everything(), tolower), txt = paste(txt)), mutate(d, across(everything(), f)),
    mutate(d, across(everything(), tolower, .names = "{.col}")), mutate(d, across(everything(), ~ paste(.x))),
    mutate(d, across(everything(), function(x, y) trimws(x))), mutate(d, !!!l), filter(d, tolower(txt) == "a"),
    d[, 1], f(d, txt = tolower(txt))
  )
  for (call in as.list(yes)) expect_true(tidies(call), label = deparse1(call))
  for (call in as.list(no)) expect_false(tidies(call), label = deparse1(call))
  # Unless the script has a function of that name.
  expect_false(tidies(quote(mutate(d, txt = trimws(txt))), own = "trimws"))
})

test_that("a table by another name can be one that is not known to be made of the same", {
  skip_if_not_installed("readr")
  # The audit does not follow a table that is grouped by a date which was not read.
  script <- function(name) {
    c("d <- readr::read_csv('d.csv', col_types = 'dDc', lazy = LAZY)",
      gsub("NAME", name, c("NAME <- dplyr::ungroup(dplyr::group_by(d, id, day))",
                           "NAME <- dplyr::mutate(NAME, word = paste0(txt, ''))")))
  }
  files <- list(d.csv = c("id,day,txt", "1,2026-01-02,n/a", "2,2026-01-01,b"))
  pl_ways("by the same name", script("a"), script("a"), files, later = pl_says(open = 1L),
          earlier = pl_says(not_before = "na_words"))
  pl_ways("by another name", script("a"), script("b"), files, later = pl_says(not_before = "na_words", open = 2L),
          earlier = pl_says(not_before = c("na_words", "na_words"), open = 1L), lazy = pl_says())
  # Nor is it on record which tables were cut in a call.
  script <- function(name) {
    c(pl_reads("a"), pl_reads("z"),
      gsub("NAME", name, c("NAME <- dplyr::arrange(a, id)", "NAME <- dplyr::bind_rows(NAME[1:2, ], z[1:2, ])",
                           "NAME <- dplyr::mutate(NAME, txt = tolower(txt))")))
  }
  files <- list(a.csv = pl_rows(c("n/a", "b")), z.csv = pl_rows(c("c", "d"), id = 8:9))
  pl_ways("cut in a call", script("k"), script("m"), files, pl_says(new = "na_words", gone = 1L),
          lazy = pl_says(not_before = "na_words", open = 1L), later = pl_says(not_before = "na_words", open = 2L),
          earlier = pl_says(not_before = c("na_words", "na_words"), open = 1L))
})

test_that("a column that was packed into another one is the one it is made of again", {
  skip_if_not_installed("readr")
  skip_if_not_installed("tidyr")
  read <- c(pl_reads("a"), "k <- dplyr::count(a, id)")
  files <- list(a.csv = pl_rows(c("n/a", "p", "q")))
  clean <- list(a.csv = pl_rows(c("s", "p", "q")))
  steps <- list(
    "nest() and unnest()" = "u <- tidyr::unnest(tidyr::nest(a, data = -id), data)",
    "unite() and separate()" = c("u <- tidyr::unite(a, both, v, txt)",
                                 "u <- tidyr::separate(u, both, c('v', 'txt'), sep = '_')")
  )
  for (name in names(steps)) {
    lines <- c(read, steps[[name]])
    pl_ways(name, read, lines, files, lazy = pl_says(not_before = "na_words"),
            later = pl_says(open = 1L), earlier = pl_says(not_before = "na_words"))
    pl_ways(paste(name, "(the other way round)"), lines, read, files, lazy = pl_says(open = 1L),
            later = pl_says(open = 1L), earlier = pl_says(not_before = "na_words"))
    # That all of it came back is not on record.
    pl_ways(paste(name, "(the word is new)"), lines, lines, clean, pl_says(new = "na_words"),
            lazy = pl_says(not_before = "na_words"), earlier = pl_says(not_before = "na_words"),
            files_after = files)
  }
})

test_that("a table that was not looked at is clean when all that it was made from is", {
  skip_if_not_installed("readr")
  read <- c(pl_reads("a"), pl_reads("b"), "k <- dplyr::count(a, txt)")
  bad <- pl_rows(c("n/a", "p", "q"))
  good <- pl_rows(c("s", "p", "q"))
  then <- list(a.csv = bad, b.csv = bad)
  now <- list(a.csv = good, b.csv = bad)
  sorted <- c(read, "s <- dplyr::arrange(a, txt)")
  # The table of that name is made of another one, which has the word in both runs.
  other <- c(read, "s <- dplyr::arrange(b, v)")
  pl_ways("made of another table", sorted, other, then, pl_says(gone = 1L), lazy = pl_says(gone = 1L, open = 1L),
          later = pl_says(gone = 1L, open = 1L), earlier = pl_says(not_before = "na_words", gone = 2L),
          files_after = now)
  pl_ways("made of another table (the other way round)", other, sorted, now, pl_says(new = "na_words"),
          lazy = pl_says(new = "na_words", not_before = "na_words"),
          later = pl_says(new = c("na_words", "na_words"), open = 1L),
          earlier = pl_says(new = "na_words", not_before = "na_words"), files_after = then)
  # So it is with a column that is a copy of another one.
  noted <- c("id,v,txt,note", "1,1,n/a,x", "2,2,p,n/a")
  copied <- function(from) {
    c("a <- readr::read_csv('a.csv', col_types = 'ddcc', lazy = LAZY)", "k <- dplyr::count(a, txt)",
      sprintf("r <- dplyr::mutate(a, w = %s)", from))
  }
  pl_ways("a copy of another column", c(copied("txt"), "s <- dplyr::arrange(r, w)"),
          c(copied("note"), "s <- dplyr::arrange(r, v)"), list(a.csv = noted), pl_says(gone = 1L),
          lazy = pl_says(gone = 2L, open = 1L), later = pl_says(gone = 1L, open = 2L),
          earlier = pl_says(not_before = "na_words", gone = 2L),
          files_after = list(a.csv = sub("1,1,n/a", "1,1,q", noted)))
  # A step in between that leaves rows out brings nothing in.
  pl_ways("made of a part of it", sorted, c(read, "s <- dplyr::arrange(dplyr::filter(a, v > 1), v)"), then,
          pl_says(gone = 1L), lazy = pl_says(gone = 2L),
          later = pl_says(gone = 1L, open = 1L), earlier = pl_says(not_before = "na_words", gone = 2L),
          files_after = now)
  # `a` is looked at after `s` was made of it, or a third table says that it is clean.
  marks <- "s <- dplyr::mutate(a, txt = replace(txt, 1, 'n/a'))"
  for (looks in c("k <- dplyr::count(a, txt)", "k <- dplyr::arrange(dplyr::arrange(a, id), txt)")) {
    for (sorts in c("s <- dplyr::arrange(a, v)", "s <- a[order(a$v), ]")) {
      pl_ways(paste("sorted, no longer marked:", sorts, looks), c(pl_reads("a"), marks, looks),
              c(pl_reads("a"), sorts, looks), now["a.csv"], pl_says(gone = 1L))
      pl_ways(paste("marked, no longer sorted:", sorts, looks), c(pl_reads("a"), sorts, looks),
              c(pl_reads("a"), marks, looks), now["a.csv"], pl_says(new = "na_words"))
    }
  }
  # What was put in the place of a column did not come with the table it was in.
  read <- c(pl_reads("a"), "b <- readr::read_csv('b.csv', col_types = 'dc', lazy = LAZY)")
  note <- function(first) c(now["a.csv"], list(b.csv = c("id,note", paste0("1,", first), "2,p", "3,q")))
  put <- "s <- dplyr::mutate(a, txt = b$note)"
  pl_unseen("a column of another table", c(read, put, "k <- dplyr::count(a, txt)"), note("n/a"), n = 2L)
  # The run with the problem sorts `a`, and has it from there, whatever `s` was.
  pl_ways("no longer a column of another table",
          c(read, put, "u <- dplyr::arrange(dplyr::filter(s, v > 1), txt)", "k <- dplyr::count(a, txt)"),
          c(read, "s <- dplyr::arrange(a, v)", "u <- dplyr::arrange(s, txt)"), note("s"),
          pl_says(new = "na_words"), files_after = replace(note("s"), "a.csv", list(bad)))
})

test_that("what is found clean at one step goes for the tables it was made of", {
  skip_if_not_installed("readr")
  read <- c(pl_reads("a"), pl_reads("b"))
  clean <- list(a.csv = pl_rows(c("a", "b", "c")), b.csv = pl_rows(c("d", "e", "f")))
  bad <- replace(clean, "a.csv", list(pl_rows(c("a", "n/a", "c"))))
  # In the first of these `d` was not looked at, and `s` says that it was clean.
  before <- c(read, "d <- dplyr::mutate(a, w = 1)", "s <- dplyr::arrange(d, txt)")
  after <- c(read, "d <- dplyr::mutate(a, w = order(txt))")
  pl_ways("known by another table", before, after, clean, pl_says(new = "na_words"), files_after = bad)
  pl_ways("known by another table, before", after, before, bad, pl_says(gone = 1L), files_after = clean)
  # One that says so is enough.
  three <- c(read, "p <- dplyr::arrange(a, v)", "s <- dplyr::arrange(dplyr::arrange(a, id), txt)",
             "r <- dplyr::arrange(a, id, v)")
  pl_ways("known by one of three", three, three, clean, pl_says(new = "na_words"), files_after = bad)
  pl_ways("known by one of three, before", three, three, bad, pl_says(gone = 1L), files_after = clean)
  # Nothing is said of a table that went nowhere, whatever there is in it.
  pl_unseen("a step that was given up",
            c(read, "r <- tryCatch(dplyr::arrange(a, id) |> dplyr::arrange(txt) |> dplyr::mutate(z = stop('no')),",
              "              error = function(e) NULL)"), bad)
  # `a` came into memory on the way, and is handed on as it is into the join.
  for (join in c("dplyr::left_join(a, b, by = 'id')", "dplyr::left_join(b, a, by = 'id')")) {
    lines <- c(read, "o <- order(a$txt)", "a <- dplyr::ungroup(a)", paste("j <-", join))
    pl_ways(paste("handed on into a join:", join), lines, lines, clean,
            pl_says(new = c("na_words", "na_words")), files_after = bad)
  }
})

test_that("steps without a name are known by the file, and a table without one is no other", {
  skip_if_not_installed("readr")
  read <- c(pl_reads("a"), pl_reads("b"))
  file <- function(a, b) list(a.csv = pl_rows(c("a", a)), b.csv = pl_rows(c("c", b), id = 3:4))
  sorted <- c("dplyr::arrange(a, txt)", "dplyr::arrange(b, txt)")
  for (both in c("l <- list(%s, %s)", "n <- nrow(%s) + nrow(%s)", "s <- dplyr::bind_rows(%s, %s)")) {
    lines <- c(read, sprintf(both, sorted[[1L]], sorted[[2L]]))
    pl_ways(paste("from one to the other:", both), lines, lines, file("n/a", "d"),
            pl_says(new = "na_words", gone = 1L), files_after = file("b", "n/a"))
    pl_ways(paste("turned round:", both), lines, c(read, sprintf(both, sorted[[2L]], sorted[[1L]])),
            file("n/a", "d"))
  }
  # The filters that `x` and `y` were made with have no name of their own.
  read <- "a <- readr::read_csv('a.csv', col_types = 'dc', lazy = LAZY)"
  made <- function(name, group) {
    sprintf("%s <- a |> dplyr::filter(grp == '%s') |> dplyr::arrange(id)", name, group)
  }
  pl_ways("the other one is gone", c(read, made("x", "g"), made("y", "k")), c(read, made("y", "g")),
          list(a.csv = c("id,grp", "1,k", "2,g", "3,NA", "4,k")), pl_says(gone = 1L),
          lazy = pl_says(), later = pl_says(open = 2L),
          earlier = pl_says(not_before = "filter_na"))
})

test_that("a problem that is known to have come with a table further up is the one that was found there", {
  skip_if_not_installed("readr")
  read <- pl_reads("d")
  file <- function(...) list(d.csv = pl_rows(c(...)))
  clean <- file("a", "b", "c", "d")
  words <- file("a", "n/a", "c", "d")
  pair <- file("Rome", "b", "ROME", "d")
  lost <- pl_says(open = 1L)
  unsure <- function(...) pl_says(not_before = c(...))
  # What these make of `d` has nothing that was not in it.
  steps <- c("dplyr::arrange(d, txt)", "d[order(d$txt), ]", "dplyr::group_by(d, txt)",
             "dplyr::distinct(d, txt)", "dplyr::count(d, txt)",
             "dplyr::summarise(d, n = dplyr::n(), .by = txt)")
  for (step in paste("k <-", steps)) {
    pl_ways(step, c(read, step), read, words, lazy = lost, later = lost)
    pl_ways(paste("now", step), read, c(read, step), words, lazy = unsure("na_words"),
            earlier = unsure("na_words"))
  }
  for (step in paste("k <-", steps[1:4])) {
    pl_ways(step, c(read, step), read, pair, lazy = lost, later = lost)
    pl_ways(paste("now", step), read, c(read, step), pair, lazy = unsure("category_variants"),
            earlier = unsure("category_variants"))
  }
  # With these it can have come in at the step. That it was not in `d` then is
  # known only where that was examined.
  read_too <- c(read, "d <- dplyr::rename(d, `my txt` = txt)")
  long <- sprintf("d, id, v = v %s, txt = sub('a', 'n/a', txt)",
                  paste(rep("+ 0", 200), collapse = " "))
  made <- list(
    "a row" = c(read, "k <- dplyr::bind_rows(d, list(id = 9, txt = 'n/a', v = 1))"),
    "an edit" = c(read, "k <- dplyr::mutate(d, txt = sub('a', 'n/a', txt))"),
    "an edit on the way" = c(read, "k <- dplyr::distinct(d, txt = sub('a', 'n/a', txt))"),
    # The call is on record up to the numbers, and not to what comes after them.
    "an edit that is cut off" = c(read, sprintf("k <- dplyr::distinct(%s)", long))
  )
  for (name in names(made)) {
    pl_ways(name, made[[name]], read, clean, pl_says(new = "na_words", gone = 1L), lazy = lost,
            later = pl_says(gone = 1L), earlier = pl_says(not_before = "na_words", open = 1L), files_after = words)
  }
  pl_ways("an edit of a quoted name",
          c(read_too, "k <- dplyr::distinct(d, `my txt` = sub('a', 'n/a', `my txt`))"), read_too,
          clean, pl_says(new = c("na_words", "na_words"), gone = 1L), lazy = lost,
          later = pl_says(gone = 1L), earlier = pl_says(not_before = c("na_words", "na_words"), open = 1L),
          files_after = words)
  step <- c("o <- data.frame(id = 9, txt = 'ROME', v = 1)", "k <- dplyr::bind_rows(d, o)")
  pl_ways("a pair of two tables", c(read, step), read, file("Rome", "b", "c", "d"),
          pl_says(new = "category_variants", gone = 1L), lazy = lost, later = pl_says(gone = 1L),
          earlier = pl_says(not_before = "category_variants", open = 1L), files_after = pair)
})

test_that("a column that got another name, and its own again, has the problem it came with", {
  skip_if_not_installed("readr")
  read <- pl_reads("d")
  clean <- list(d.csv = pl_rows(letters[1:4]))
  words <- list(d.csv = pl_rows(c("a", "n/a", "c", "d")))
  there <- c(read, "s <- dplyr::rename(d, memo = txt) |> dplyr::arrange(memo)")
  back <- c(read, "s <- dplyr::rename(d, memo = txt) |> dplyr::arrange(memo)",
            "s <- dplyr::rename(s, txt = memo)")
  one <- "na_words"
  two <- c(one, one)
  # By its other name the problem is another one for a run that read everything.
  pl_ways("there and back now", read, back, words, pl_says(new = one),
          lazy = pl_says(not_before = two), later = pl_says(not_before = one),
          earlier = pl_says(new = one, not_before = one))
  pl_ways("there and back now, and new", read, back, clean, pl_says(new = two),
          lazy = pl_says(not_before = two), earlier = pl_says(new = one, not_before = one),
          files_after = words)
  pl_ways("there and back before", back, read, words, pl_says(gone = 1L), lazy = pl_says(open = 2L),
          later = pl_says(gone = 1L, open = 1L), earlier = pl_says(open = 1L))
  pl_ways("back again now", there, back, words)
  more <- function(than) {
    c(read, sprintf("s <- dplyr::rename(d, memo = txt) |> dplyr::filter(v > %d) |> dplyr::arrange(memo)", than),
      "s <- dplyr::rename(s, txt = memo)")
  }
  pl_ways("back again, with a row more", more(2), more(1), words, lazy = pl_says(not_before = two),
          earlier = pl_says(not_before = two))
  pl_ways("back again now, and new", there, back, clean, pl_says(new = two), files_after = words)
  # And so it is where the one it had was looked at.
  sorted <- c(read, "s <- dplyr::arrange(d, txt)")
  pl_ways("another name after it", sorted, c(sorted, "k <- dplyr::rename(s, memo = txt)"), words,
          pl_says(new = one))
  # What was read on the way was in memory by then.
  late <- c(read, "z <- order(d$txt)", "k <- dplyr::rename(d, memo = txt)")
  pl_ways("sorted by it, and new", late, late, clean, pl_says(new = two), lazy = pl_says(new = one),
          later = pl_says(new = one), files_after = words)
  # A column of another one under the name it had is not the same.
  sorted <- "d <- dplyr::arrange(d, txt)"
  noted <- list(d.csv = paste0(words$d.csv, c(",note", ",p", ",q", ",r", ",s")))
  read <- "d <- readr::read_csv('d.csv', col_types = 'ddcc', lazy = LAZY)"
  pl_ways("another column by the name", c(read, sorted),
          c(read, "d <- dplyr::select(d, id, txt = note) |> dplyr::arrange(txt)"), noted,
          lazy = pl_says(open = 1L), later = pl_says(open = 1L))
})

test_that("what is known by one way to a table does not go for another", {
  skip_if_not_installed("readr")
  read <- pl_reads("d")
  file <- function(...) list(d.csv = pl_rows(c(...), v = 4:1))
  clean <- file("a", "b", "c", "d")
  low <- file("a", "b", "c", "n/a")
  high <- file("a", "n/a", "c", "d")
  # This leaves the last row out.
  part <- "k <- dplyr::filter(d, v > 1)"
  new <- pl_says(new = "na_words")
  unsure <- pl_says(not_before = "na_words")
  lost <- pl_says(open = 1L)
  sorted <- c(read, part, "x <- dplyr::arrange(k, txt)")
  for (stacked in list(c(read, part, "s <- dplyr::bind_rows(d, k)"),
                       c(read, part, "s <- dplyr::bind_rows(k, d)"))) {
    pl_ways("in a row that one way leaves out", sorted, stacked, low, lazy = unsure, later = lost,
            earlier = unsure)
    pl_ways("new there", sorted, stacked, clean, new, lazy = unsure, earlier = unsure,
            files_after = low)
    pl_ways("new in another row", sorted, stacked, clean, new, lazy = unsure, earlier = unsure,
            files_after = high)
    pl_ways("the other way round", stacked, sorted, low, lazy = lost, later = lost,
            earlier = unsure)
    pl_ways("gone", stacked, sorted, low, pl_says(gone = 1L), lazy = lost, later = lost,
            files_after = clean)
  }
  # Both runs do the same, and one of them something more before it.
  same <- c(part, "k <- dplyr::arrange(k, txt)")
  more <- "d <- dplyr::mutate(d, z = 1)"
  pl_ways("a column more before", c(read, more, same), c(read, same), clean, new, earlier = unsure,
          files_after = high)
  pl_ways("a column more now", c(read, same), c(read, more, same), clean, new, earlier = unsure,
          files_after = high)
  # What only hands on what it was given is not where it came in.
  looked <- c(read, part, "s <- dplyr::arrange(d, txt)")
  pl_ways("found in a part of a clean table", looked, c(read, same), clean, new, files_after = high)
  pl_ways("a pair of values in it", looked, c(read, same), clean,
          pl_says(new = "category_variants"), files_after = file("Rome", "ROME", "c", "d"))
})

test_that("a declared key is followed from version to version of its table", {
  skip_if_not_installed("readr")
  read <- pl_reads("a")
  keys <- list(a = "id")
  file <- function(id, v = 4:1) list(a.csv = pl_rows(letters[seq_along(id)], v, id))
  clean <- file(1:4)
  high <- file(c(1, 1, 3, 4))
  low <- file(c(1, 2, 4, 4), c(4, 3, 1, 1))
  key <- "key_invalid"
  unsure <- pl_says(not_before = key)
  pl_keyed <- function(...) pl_ways(..., keys = keys)
  sorted <- "a <- dplyr::arrange(a, id)"
  part <- "b <- dplyr::filter(a, v > 1)"
  pipe <- c(read, "a <- a |> dplyr::filter(v > 1) |> dplyr::arrange(id)")
  # The second version is made by way of a table that has no declared key, which
  # both runs made in the same way. Of the first one both know by the second.
  pl_keyed("new", pipe, pipe, clean, pl_says(new = c(key, key)), lazy = pl_says(new = key),
           later = pl_says(new = key), earlier = pl_says(new = key, not_before = key),
           files_after = high)
  pl_keyed("gone", pipe, pipe, high, pl_says(gone = 2L), lazy = pl_says(gone = 1L),
           later = pl_says(gone = 1L, open = 1L), earlier = pl_says(gone = 1L), files_after = clean)
  named <- c(read, "b <- dplyr::rename(a, key = id) |> dplyr::filter(v > 1)",
             "a <- dplyr::rename(b, id = key) |> dplyr::arrange(id)")
  pl_keyed("under another name on the way", named, named, clean, pl_says(new = c(key, key)),
           lazy = pl_says(new = key), later = pl_says(new = key),
           earlier = pl_says(new = key, not_before = key), files_after = high)
  # The rows with the key that is there twice were left out in one of the runs.
  at_step <- pl_says(new = key, not_before = key)
  pl_keyed("a filter is left out", pipe, c(read, sorted), low, lazy = unsure, earlier = at_step)
  pl_keyed("a table on the way is not used", c(read, part, "a <- dplyr::arrange(b, id)"),
           c(read, part, sorted), low, lazy = unsure, earlier = at_step)
  pl_keyed("a table on the way says nothing",
           c(read, part, "a <- dplyr::distinct(a, id, .keep_all = TRUE) |> dplyr::arrange(id)"),
           c(read, part, "a <- dplyr::arrange(b, id)"), high, pl_says(gone = 1L),
           lazy = pl_says(not_before = key, gone = 1L),
           earlier = pl_says(new = key, not_before = key, gone = 1L))
  # The version between was looked at, and is not where it came from.
  few <- "b <- dplyr::filter(a, v < 3)"
  stacked <- "a <- dplyr::bind_rows(a, b) |> dplyr::arrange(id)"
  seen <- c(read, "o <- a", few, "a <- dplyr::slice_head(a, n = 3)", "s <- dplyr::arrange(o, id)",
            "a <- dplyr::filter(a, v > 2) |> dplyr::arrange(id)")
  now <- c(read, few, "a <- dplyr::slice_max(a, id, n = 3)", stacked)
  pl_ways("a version that was looked at", seen, now, clean, pl_says(new = key),
          keys = list(a = "id", s = "id"))
  # A table with no declared key does not say that the key holds.
  seen <- c(read, "s <- dplyr::arrange(a, id)", few, "a <- dplyr::filter(a, v > 1)",
            "a <- dplyr::distinct(a, id, .keep_all = TRUE) |> dplyr::arrange(id)")
  pl_keyed("one that has no key was looked at", seen,
           c(read, few, "a <- dplyr::filter(a, v > 1) |> dplyr::arrange(id)", stacked), clean,
           pl_says(new = key), lazy = unsure, earlier = unsure)
  # Two files that are read into one name are versions of one table, and the key
  # did not hold before.
  other <- pl_reads("a", "'b.csv'")
  twice <- c(high, list(b.csv = high$a.csv))
  pl_keyed("a second file, now", c(read, sorted), c(read, sorted, other, sorted), twice)
  pl_keyed("a second file, no longer", c(read, sorted, other, sorted), c(read, sorted), twice)
  # And of two that are read by one function each has a name of its own.
  load <- c("load <- function(p) readr::read_csv(p, col_types = 'ddc', lazy = LAZY)",
            "x <- load('a.csv')", "y <- load('b.csv')")
  pl_ways("two tables that are read by a function", c(load, "x <- dplyr::arrange(x, id)"),
          c(load, "y <- dplyr::arrange(y, id)"), twice, lazy = pl_says(not_before = key, open = 1L),
          later = pl_says(open = 2L), earlier = pl_says(not_before = c(key, key)),
          keys = list(x = "id", y = "id"))
})

test_that("a step of which the verb alone is on record is known by its statement", {
  skip_if_not_installed("readr")
  read <- pl_reads("d")
  keep <- "keep <- function(x, more = NULL) { x$z <- NULL; x[x$v > 1, ] }"
  sorted <- "d <- dplyr::arrange(d, txt)"
  one <- c(read, keep, "d <- keep(d)", sorted)
  clean <- list(d.csv = pl_rows(letters[1:4], v = 4:1))
  words <- list(d.csv = pl_rows(c("a", "n/a", "c", "d"), v = 4:1))
  low <- list(d.csv = pl_rows(c("a", "b", "c", "n/a"), v = 4:1))
  new <- pl_says(new = "na_words")
  unsure <- pl_says(not_before = "na_words")
  # Clean once the function was done with it, which says nothing of what that left out.
  pl_ways("the same", one, one, clean, new, lazy = unsure, earlier = unsure, files_after = words)
  others <- list(
    "called in another way" = c(read, keep, "d <- keep(d, 1)", sorted),
    "given another table" = c(read, keep, "d <- dplyr::mutate(d, w = 1)", "d <- keep(d)", sorted)
  )
  for (name in names(others)) {
    pl_ways(name, one, others[[name]], clean, new, lazy = unsure, earlier = unsure,
            files_after = words)
  }
  pl_ways("another function by the name", one,
          c(read, sub("> 1", "> 0", keep), "d <- keep(d)", sorted), clean, new, lazy = unsure,
          earlier = unsure, files_after = low)
  # So is one whose call is on record in part.
  long <- function(k) {
    c(read, sprintf("d <- d[d$txt %%in%% c(%s) | d$v > %d, ]", toString(sprintf("'none%d'", 1:9)), k), sorted)
  }
  pl_ways("a call that was cut off", long(1), long(1), clean, new, lazy = unsure, earlier = unsure,
          files_after = words)
  pl_ways("another call from where it was cut off", long(1), long(0), clean, new, lazy = unsure,
          earlier = unsure, files_after = low)
  # What is on record of it still says that a table only got another name.
  none <- function(name) c(read, sub("d <- (.*) [|] .*", paste(name, "<- \\1 & d$v > 9, ]"), long(1)[[2L]]))
  pl_ways("a call that was cut off, and another name", none("s"), none("t"), clean)
  pick <- c("pick <- function(x, y) { y$z <- NULL; x[x$v > 1, ] }", "k <- pick(x, y)",
            "k <- dplyr::arrange(k, txt)")
  turned <- list(c(pl_reads("x", "'a.csv'"), pl_reads("y", "'b.csv'"), pick),
                 c(pl_reads("x", "'b.csv'"), pl_reads("y", "'a.csv'"), pick))
  pl_ways("given the same tables the other way round", turned[[1L]], turned[[2L]],
          list(a.csv = clean$d.csv, b.csv = words$d.csv), lazy = unsure, later = pl_says(open = 1L),
          earlier = unsure)
  # A table that it only names is not the same one after a step that was added.
  half <- c(read, "k <- dplyr::filter(d, v > 0)")
  named <- c("k <- try(k[k$id %in% d$id, ])", "k <- dplyr::arrange(k, txt)")
  fewer <- c(half, "d <- dplyr::filter(d, v != 3)", named)
  pl_ways("another table by a name in it", fewer, c(half, named), words, lazy = unsure,
          later = pl_says(open = 1L), earlier = unsure)
  pl_ways("another table by a name in it, before", c(half, named), fewer, words,
          lazy = pl_says(open = 1L), later = pl_says(open = 1L), earlier = unsure)
  pl_ways("the same tables by the names in it", c(half, named), c(half, named), clean, new,
          lazy = unsure, earlier = unsure, files_after = words)
  # Nor is a step without a name a table it names: it only has the same verb.
  piped <- c(read, keep, "k <- keep(dplyr::arrange(d, v))", "k <- dplyr::arrange(k, txt)")
  pl_ways("another step with a verb in it", piped, append(piped, "dplyr::arrange(d, id)", 2L), clean, new,
          lazy = unsure, earlier = unsure, files_after = words)
})

test_that("that two calls are the same does not say that they left out the same rows", {
  skip_if_not_installed("readr")
  # Two runs that read `d.csv` lazily. `%s` in the lines is what they differ in.
  said <- function(lines, was, is, before, after, reads = pl_reads("d", lazy = "TRUE")) {
    of <- function(part, files) {
      lines <- c(reads, lines, "e <- dplyr::arrange(e, txt)")
      pl_audit_of(files, gsub("%s", part, lines, fixed = TRUE))
    }
    pl_next_to(of(is, after), of(was, before), but = c("k", "ids", "m"))
  }
  file <- function(txt, v = c(9, 5, 8, 7, 1), id = 1:5, ...) list(d.csv = pl_rows(txt, v = v, id = id), ...)
  there <- c("a", "n/a", "c", "d", "e")
  # The word was in the file all along, in a row that only the later run kept.
  by_value <- list(
    "a value" = c("k <- %s", "e <- dplyr::filter(d, v > k)"),
    "a value of another one" = c("m <- %s", "k <- m * 1", "e <- d[which(d$v > k), ]"),
    "a part of a list" = c("m <- list(k = %s)", "e <- subset(d, v > m$k)"),
    "a value given twice" = c("k <- 1", "k <- %s", "e <- dplyr::filter(d, v > k)"),
    "a function" = c("keep <- function(v) v > %s", "e <- dplyr::filter(d, keep(v))"),
    "the argument of a function" = c("keep <- function(d, k) dplyr::filter(d, v > k)", "e <- keep(d, %s)"),
    "a column that is made" = c("d <- dplyr::mutate(d, w = v - %s)", "e <- dplyr::filter(d, w > 0)"),
    "a column that is made, and renamed" = c(
      "d <- dplyr::mutate(d, w = v - %s) |> dplyr::rename(u = w)", "e <- tidyr::drop_na(dplyr::filter(d, u > 0), u)"
    ),
    "a column that is made, some rows before" = c(
      "d <- dplyr::mutate(d, w = v - %s)", "e <- d[d$v > 0, ]", "e <- dplyr::filter(e, w > 0)"
    ),
    "a column that is not named" = c("d <- dplyr::mutate(d, w = dplyr::na_if(v, 2 * %s - 7))",
                                     "e <- tidyr::drop_na(d, -v)"),
    "a column of the second table" = c(
      "b <- dplyr::transmute(d, id, v = v - %s)",
      "e <- dplyr::inner_join(d, b, by = 'id', suffix = c('.a', '')) |> dplyr::filter(v > 0)"
    ),
    "a value given by with()" = c("k <- 1", "e <- with(list(k = %s), dplyr::filter(d, v > k))"),
    "a value given by its environment" = c("k <- 1", "e <- environment()", "e$k <- %s",
                                           "e <- dplyr::filter(d, v > k)"),
    "a name that a function has too" = c("names <- %s", "m <- list(1)", "names(m) <- 'a'",
                                         "e <- dplyr::filter(d, v > names)")
  )
  # What else is said, as that a filter has no effect any more, can well be new.
  expect_unsure <- function(got, label = "the word") {
    expect_identical(list(new = intersect(got$new, "na_words"), not_before = got$not_before),
                     list(new = character(), not_before = "na_words"), label = label)
  }
  for (name in names(by_value)) {
    expect_unsure(said(by_value[[name]], "6", "4", file(there), file(there)), name)
  }
  # The same values under each other's names, and the same columns.
  swapped <- list(
    c("%s\ne <- dplyr::filter(d, v > a, id > b)", "a <- 6\nb <- 4", "b <- 6\na <- 4"),
    c("e <- dplyr::filter(dplyr::rename(d, %s), a > 6, b > 2)", "a = v, b = id", "b = v, a = id"),
    c("e <- dplyr::filter(dplyr::rename(d, %s), dplyr::if_all(starts_with('a'), ~ .x > 6))",
      "a1 = v, b2 = id", "b1 = v, a2 = id")
  )
  for (case in swapped) {
    d <- file(there, id = c(9, 7, 10, 11, 12))
    expect_unsure(said(case[[1L]], case[[2L]], case[[3L]], d, d), case[[1L]])
  }
  by_file <- c("k <- read.csv('k.csv')$k", "e <- dplyr::filter(d, v > k)")
  expect_unsure(said(by_file, "", "", file(there, k.csv = c("k", "6")), file(there, k.csv = c("k", "4"))))
  by_with <- c("k <- 1", "m <- as.list(read.csv('k.csv'))", "e <- with(m, dplyr::filter(d, v > k))")
  expect_unsure(said(by_with, "", "", file(there, k.csv = c("k", "6")), file(there, k.csv = c("k", "4"))))
  by_table <- c("ids <- read.csv('ids.csv')", "e <- dplyr::semi_join(d, ids, by = 'id')")
  expect_unsure(said(by_table, "", "", file(there, ids.csv = c("id", 1, 3)), file(there, ids.csv = c("id", 1, 2, 3))))
  # Nothing but the file has changed, and the row was kept for the other ones that are in it.
  others <- c("e <- dplyr::filter(d, v > mean(v))", "e <- d[d$v > sum(d$v) / 5, ]",
              "e <- dplyr::filter(d, v >= dplyr::lag(v, default = 9))",
              "e <- dplyr::filter(dplyr::mutate(d, w = ifelse(TRUE, v, 0)), w < 5)")
  for (line in others) {
    expect_unsure(said(line, "", "", file(there), file(there, v = c(4, 5, 4, 4, 1))), line)
  }
  for (line in c("e <- dplyr::slice_head(d, n = 1)", "e <- d[1, ]", "e <- dplyr::filter(d, id == id[1])",
                 "e <- dplyr::filter(d, v > c(8, 9, 9, 9, 9))", "e <- dplyr::filter(d, grepl(txt, 'n/a-'))")) {
    now <- suppressWarnings(said(line, "", "", file(there[c(3, 2, 1, 4:5)]), file(there[c(2, 1, 3:5)])))
    expect_unsure(now, line)
  }
  # The same column of the file was read in another way.
  reads <- "d <- readr::read_csv('d.csv', col_types = 'ddc', na = c('', '%s'), lazy = TRUE)"
  expect_unsure(said("e <- dplyr::filter(d, !is.na(v))", "5", "", file(there), file(there), reads))
  # It is new in the file, and nothing else has changed.
  same <- c(by_value[c("a value", "a value of another one", "a part of a list", "a column that is made",
                       "a column that is made, and renamed")], list(
    "a function that does no more" = c("keep <- function(d) dplyr::filter(d, .data$v > 6)", "e <- keep(d)"),
    "several conditions" = "e <- d |> dplyr::filter(!is.na(v), id %in% c(1, 3) | v == 7)",
    "what a join leaves as it is" = c("ids <- data.frame(id = 1:5, z = 1)",
                                      "e <- dplyr::left_join(d, ids, by = 'id') |> dplyr::filter(v > 6)"),
    "all columns" = "e <- dplyr::filter(tidyr::drop_na(d, v), dplyr::if_all(c(id, v), ~ .x > 1))",
    "an argument that is left out" = "e <- dplyr::filter(d, v > 6, )"
  ))
  new <- function(lines, reads = pl_reads("d", lazy = "TRUE")) {
    said(lines, "6", "6", file(letters[1:5]), file(c("a", "b", "n/a", "d", "e")), reads)
  }
  for (name in names(same)) expect_identical(new(same[[name]]), pl_says(new = "na_words"), label = name)
  # As it is when all that a long call says is the same.
  types <- paste0("x", 1:30, " = readr::col_double()", collapse = ", ")
  for (reads in c("d <- readr::read_csv('d.csv', col_types = 'ddc', na = c('', '6'), lazy = TRUE)",
                  sprintf("d <- readr::read_csv('d.csv', col_types = readr::cols(%s), lazy = TRUE)", types))) {
    expect_identical(suppressWarnings(new("e <- dplyr::filter(d, v > 6)", reads)), pl_says(new = "na_words"),
                     label = substr(reads, 1L, 80L))
  }
})

test_that("what a piece of code makes of a table is known by what is in it", {
  columns <- c("v", "w", "g")
  makes <- function(code) {
    known <- c(k = "one", ks = "several", cfg = "several", cuts = "nested")
    vapply(code, function(text) {
      tidyaudit:::.pl_makes(str2lang(text), columns, list(x = columns, .data = columns), known, "mine")
    }, character(1L), USE.NAMES = FALSE)
  }
  expect_makes <- function(what, ...) {
    code <- c(...)
    expect_identical(stats::setNames(makes(code), code), stats::setNames(rep(what, length(code)), code))
  }
  expect_makes(
    "row", "v", "x$v", ".data$v", "v > k", "v > cfg$min", "v > !!k", "is.na(v) | !g %in% ks",
    "g %in% c('a', 'b')", "dplyr::between(v, 1, k)", "case_when(v > 1 ~ 'a', TRUE ~ g)", "coalesce(v, 0)",
    "stringr::str_detect(g, '^a')", "across(where(is.character), tolower)", "if_any(everything(), is.na)",
    "across(c(v, w), ~ .x + 1)", "across(-v, function(z) round(z, 1))", "g %in% cuts$words",
    "grepl(paste(ks, collapse = '|'), g)", "sub(x = g, 'a', 'b')", "ifelse(v > 1, w, 0)", "substr(g, v, w)",
    "str_detect(g, regex('a', ignore_case = TRUE))"
  )
  expect_makes("one", "5", "'a'", "k", "-k * 2", "as.Date('2026-01-01')", "cfg$min", "ks[[2]]",
               "paste(ks, collapse = '|')", "readr::col_double()")
  expect_makes("several", "c(1, 2)", "1:3", "ks", "paste0('a', ks)", "list(a = 1)")
  expect_makes("nested", "list(a = c(1, 2))", "cuts$words", "list(a = list(b = ks))$a$b", "c(cuts, 1)")
  # It goes by other rows, or takes several values in turns.
  expect_makes(NA_character_, "v > mean(v)", "v[1]", "v > x$v[1]", "v %in% w", "v > c(1, 2)", "g == ks",
               "row_number()", "paste(g, collapse = '')", "across(v, ~ .x / max(.x))",
               "across(v, function(z, m = max(z)) z / m)", "as.Date(g)", "v > cuts$words",
               # Of these the first value is taken.
               "grepl(g, 'a')", "grepl(g, w)", "sub('a', g, w)", "trimws(g, whitespace = w)",
               "ifelse(k > 1, v, w)", "substr('abc', v, v)")
  # It is not said what it stands for.
  expect_makes(NA_character_, "z", "x$z", "y$v", "f(v)", "mine(v)", "v > Sys.Date()", "!!v", ".data[[k]]",
               "{{ v }}", "across(all_of(ks), tolower)", "across(where(is.mine), tolower)", "across(v, mine)",
               "across(v)", "~ .x", "function(x) x", "get('v')", "x[1, 2]", "if (k > 1) v > 2 else v > 1",
               "grepl(...)", "c()")
})

test_that("a name stands for a value of the script when that is given to it once", {
  values <- function(...) tidyaudit:::.pl_script_values(c(...))
  expect_named(values("k <- 5", "m = k * 2", "6 -> n", "f <- function(x) x + k", "x$a[k] <- 1")$text, c("k", "m", "n"))
  expect_identical(values("f <- 1", "k <- 5")$at, c(f = 1L, k = 2L))
  # What it rests on is part of it.
  m <- function(k) values(paste("k <-", k), "m <- k * 2")$text[["m"]]
  expect_identical(m(5), m(5))
  expect_false(m(5) == m(6))
  for (code in c("k <- 6", "for (k in 1:3) x", "f <- function(k) k", "f <- function() k <<- 1", "names(k) <- 'a'",
                 "if (x) k <- 1", "with(list(k = 1), x)", "with(x, y)", "lapply(x, load)", "assign(x, 1)",
                 "do.call('assign', x)", "e$k <- 1", "e[['k']] <- 1", "e <- environment()", "if (x) { k \u2026",
                 "f <- function(x, k = 1) { x \u2026", "f <- function(x) { k <- x; x \u2026")) {
    expect_false("k" %in% names(values("k <- 5", code)$text), label = code)
  }
  for (code in c("f <- function(x) { x \u2026", "f <- function(x) { x == k \u2026", "x[k] <- 1", "f(x, k)")) {
    expect_named(values("k <- 5", code)$text, "k", label = code)
  }
  expect_named(values("names <- 5", "names(x) <- 'a'")$text, "names")
  expect_length(values()$text, 0L)
  for (code in c("k <- max(x)", "k <- Sys.Date()", "k <- m", "k <- quote(v > 1)", "if (x) k <- 5", "k <- NULL")) {
    expect_length(values(code)$text, 0L)
  }
  # `c` is the one of R as long as the script has no other.
  expect_named(values("c <- 1", "k <- c(1, 2)")$text, c("c", "k"))
  expect_length(values("c <- function(...) 1", "k <- c(1, 2)")$text, 0L)
})

test_that("a statement that only stacks tables has all that was in them", {
  stacks <- function(code, own = NULL, ...) {
    tidyaudit:::.pl_only_stacks(tidyaudit:::.pl_parsed(code), list(given = own, gives = character()), ...)
  }
  for (code in c("s <- rbind(a, b)", "s <- do.call(rbind, list(a, b))", "s <- do.call('rbind', l)",
                 "s <- Reduce(rbind, l)", "s <- as.data.frame(do.call(dplyr::bind_rows, l))",
                 "s <- Reduce(function(x, y) rbind(x, y), l)", "s <- try(rbind(a, b), silent = TRUE)",
                 "bind_rows(list(a, b), .id = 'from')", "dplyr::bind_rows(l)",
                 "s <- do.call(rbind, lapply(f, readr::read_csv, lazy = TRUE))",
                 "s <- do.call(rbind, lapply(f, function(p) read.csv(p)))",
                 "s <- suppressWarnings(rbind(read.csv('a.csv'), b))",
                 "map(f, read_csv) |> list_rbind()", "purrr::map_dfr(f, ~ read_csv(.x, na = 'x'))",
                 "f %>% map(read_csv) %>% bind_rows()", "f %>% lapply(read.csv, header = TRUE) %>% do.call(rbind, .)",
                 "bind_rows(lapply(f, function(p) { suppressWarnings(read_csv(p)) }), .id = 'from')")) {
    expect_true(stacks(code), label = code)
  }
  for (code in c("s <- rbind(a[1, ], b)", "s <- do.call(rbind, lapply(l, head, 2))", "s <- do.call(merge, l)",
                 "s <- do.call(rbind, list(a, b[1, ]))", "s <- rbind(a, f(b))", "s <- cbind(a, b)",
                 "s <- if (x) rbind(a, b)", "s <- keep(a)", "s", "", "try()", "s[1:2, ] <- rbind(a, b)",
                 "s <- do.call(rbind, lapply(f, function(p) head(read.csv(p))))", "s <- rbind(a, b)[1:2, ]",
                 "s <- do.call(function(...) head(rbind(...), 2), l)", "s <- rbind(a, b \u2026",
                 "s <- Reduce(function(x, y) rbind(x, y[1, ]), l)", "s <- Reduce(function(x, y) rbind(x, x), l)",
                 "bind_rows(., b)", "bind_rows(list(a, b[1, ]))", "bind_rows(lapply(l, head, 1))",
                 "map(f, ~ read_csv(.x)[1, ]) |> list_rbind()", "f %>% map(one) %>% bind_rows()",
                 "map_dfr(f, function(p) { d <- read_csv(p); d[1, ] })", "rbind(read_csv(f) %>% (function(d) d[1, ]), b)",
                 "rbind(read_csv(f) %>% { .[1, ] }, b)", "bind_rows(lapply(f, function(p) filter(read_csv(p), v > 1)))",
                 "bind_rows(a, b, .id = id)", "map_dfr(f)", "Reduce(rbind)")) {
    expect_false(stacks(code), label = code)
  }
  # What a verb made is a table too, when it is asked about those.
  filtered <- "bind_rows(lapply(f, function(p) filter(read_csv(p), v > 1)))"
  expect_true(stacks(filtered, verbs = c("filter", "read_csv")))
  # The column that says which table a row is from is none of theirs.
  for (code in c("bind_rows(a, b, .id = 'k')", "map_dfr(f, read_csv, .id = 'k')", "list_rbind(l, names_to = 'k')")) {
    expect_identical(c(stacks(code, cols = "v"), stacks(code, cols = c("v", "k"))), c(TRUE, FALSE), label = code)
  }
  # The script can have functions of these names itself.
  expect_false(stacks("s <- rbind(a, b)", own = "rbind"))
  expect_false(stacks("s <- do.call(rbind, lapply(f, read.csv))", own = "read.csv"))
  # What one of its own gives is known when it is made once and only hands on a table.
  gives <- function(...) tidyaudit:::.pl_script_values(c(...))$gives
  expect_identical(gives("one <- function(f) read_csv(f)", "two = function(p) { suppressWarnings(one(p)) }",
                         "three <- function(d, k) d |> filter(v > k)", "four <- function(d) d %>% filter(v > 1)"),
                   c(one = "read_csv", two = "read_csv", three = "filter", four = "filter"))
  for (body in c("read_csv(f)[1, ]", "{ d <- read_csv(f); d }", "head(read_csv(f))", "f", "function(x) read_csv(x)")) {
    expect_identical(unname(gives(paste("one <- function(f)", body))), NA_character_, label = body)
  }
  expect_length(gives("one <- function(f) read_csv(f)", "one <- function(f) head(f)"), 0L)
  expect_length(gives("one <- function(f) read_csv(f)", "assign(n, head)"), 0L)
  expect_identical(unname(gives("read_csv <- function(f) 1", "one <- function(f) read_csv(f)")), rep(NA_character_, 2L))
  skip_if_not_installed("readr")
  lines <- c(pl_reads("a"), pl_reads("b"), "s <- rbind(a, b)")
  files <- function(txt) list(a.csv = pl_rows(c("x", "y")), b.csv = pl_rows(c("z", txt), id = 3:4))
  pl_ways("rbind()", lines, lines, files("w"), pl_says(new = "na_words"),
          files_after = files("n/a"))
})

test_that("a step whose call has a value in it that was not read is not known to be the same one", {
  skip_if_not_installed("readr")
  # The value was there before the audit began, and nothing else was left unread.
  run <- function(step, name, lazy, baseline = NULL) {
    values <- readr::read_csv(I("word,end\nb,.a\n"), col_types = "cc", lazy = lazy)
    env <- pl_env()
    env$word <- values$word
    env$end <- values$end
    env$x <- data.frame(id = 1:7, g = c("a", "A ", "c", "b", "b", "b", "b"))
    pl_run(sprintf(step, name), env = env, baseline = baseline)
  }
  steps <- list(
    list("%s <- eval(bquote(subset(x, g != .(word))))", pl_says(not_before = "filter_most")),
    list("%s <- rlang::inject(dplyr::mutate(x, w = paste(g, !!end)))",
         pl_says(not_before = "category_variants", open = 1L))
  )
  for (step in steps) {
    for (lazy in list(c(FALSE, TRUE), c(TRUE, FALSE), c(TRUE, TRUE))) {
      one <- run(step[[1L]], "out", lazy[[1L]])
      expect_identical(pl_compared(run(step[[1L]], "out", lazy[[2L]], one)), pl_says(), label = step[[1L]])
      expect_identical(pl_compared(run(step[[1L]], "res", lazy[[2L]], one)), step[[2L]], label = step[[1L]])
    }
    # Two runs that read it know.
    one <- run(step[[1L]], "out", FALSE)
    expect_identical(pl_compared(run(step[[1L]], "res", FALSE, one)), pl_says(), label = step[[1L]])
  }
})

test_that("a statement can be nested as deeply as R itself takes it", {
  # Each term is a call around the one before.
  terms <- function(term, by, n = 700L) paste(rep(term, n), collapse = by)
  lines <- c("d <- data.frame(id = 1:3)", paste("n <-", terms("1", " + ")),
             sprintf("a <- dplyr::filter(d, %s)", terms("id == 2", " | ")),
             "f <- function(x) {", paste("if (x == 0) 0 else", terms("if (x == 1) 1 else", " "), "2"), "}",
             "b <- dplyr::mutate(d, v = f(5))")
  env <- pl_env()
  audit <- pl_in_dir(pl_dir(), pl_run(lines, env = env))
  expect_identical(list(env$n, nrow(env$a), env$b$v), list(700, 1L, c(2, 2, 2)))
  expect_length(audit$notes, 0L)
})

test_that("what a step did is said of a step that does the same kind of thing", {
  skip_if_not_installed("readr")
  skip_if_not_installed("tidyr")
  read <- c(pl_reads("a"), pl_reads("b"))
  gaps <- list(a.csv = pl_rows(c("x", "y", "z"), v = c(5, "", 7)),
               b.csv = pl_rows(c("x", "y", "z"), v = 5:7))
  unsure <- pl_says(not_before = "na_filled")
  edits <- c("a <- dplyr::mutate(a, v = b$v)", "a <- tidyr::replace_na(a, list(v = 0))")
  pl_ways("filled in two ways", c(read, edits[[1L]]), c(read, edits[[2L]]), gaps, lazy = unsure,
          earlier = unsure)
  pl_ways("filled in two ways, the other way round", c(read, edits[[2L]]), c(read, edits[[1L]]),
          gaps)
  # The audit does not know what was done to `d`, which cannot be followed.
  top <- c("note <- readr::read_csv('n.csv', col_types = 'c', lazy = LAZY)$name",
           "u <- data.frame(v = c(1, 1, 2), w = 1:3)", "k <- data.frame(id = 1:3, v = c(1, 2, 2))",
           "d <- structure(k, note = note)")
  pl_ways("a join where groups were counted",
          c(top, "e <- dplyr::summarise(d, n = dplyr::n(), .by = v)"),
          c(top, "e <- dplyr::left_join(k, u, by = 'v', relationship = 'many-to-many')"),
          list(n.csv = c("name", "abc")), pl_says(new = "join_many_to_many"))
})

test_that("a problem that shows in part of the rows is asked about in the rows they were taken from", {
  skip_if_not_installed("readr")
  read <- pl_reads("a")
  code <- "text_number"
  new <- pl_says(new = code)
  unsure <- pl_says(not_before = code)
  # Nearly all of the text is numbers once the long words are left out.
  text <- function(...) list(a.csv = pl_rows(c(1:19, "x", ...)))
  mixed <- text("xyz", "xyz2", "xyz3")
  short <- "a <- dplyr::filter(a, nchar(txt) < 3) |> dplyr::arrange(txt)"
  pl_ways("rows left out now", read, c(read, short), mixed, new, lazy = unsure)
  pl_ways("rows left out before", c(read, short), read, mixed, pl_says(gone = 1L),
          lazy = pl_says(open = 1L))
  made <- "a <- dplyr::mutate(a, txt = ifelse(v == 1, 'x', v))"
  pl_ways("made by the step", read, c(read, made), list(a.csv = pl_rows(rep(c("q", "r"), 10))), new,
          lazy = unsure)
  codes <- list(a.csv = pl_rows(rep(c("q", "r"), 11), v = c(9999, rep(12:15, 5), 9999),
                                id = c(1:21, 1)))
  one <- pl_says(new = "distinct_arbitrary")
  pl_ways("a row that was there twice", read,
          c(read, "a <- dplyr::distinct(a, id, .keep_all = TRUE)"), codes, one,
          later = pl_says(new = one$new, open = 2L),
          earlier = pl_says(new = one$new, not_before = c("near_unique", "sentinel")))
  # In a loop over files it is asked about in the rows of the same file.
  loop <- function(...) {
    c("for (g in c('a', 'b')) {",
      "  p <- readr::read_csv(paste0(g, '.csv'), col_types = 'ddc', lazy = LAZY)", ..., "}")
  }
  others <- list(b.csv = pl_rows(c(letters[1:9], "xyz")))
  pl_ways("in a loop", loop("  p <- dplyr::arrange(p, txt)"),
          loop("  p <- dplyr::filter(p, nchar(txt) < 3) |> dplyr::arrange(txt)"), c(text(), others),
          pl_says(new = code, gone = 1L), lazy = pl_says(not_before = code, open = 1L),
          later = pl_says(not_before = code, open = 1L), files_after = c(mixed, others))
  short <- "p <- dplyr::filter(p, nchar(txt) < 3) |> dplyr::arrange(txt)"
  all <- sub("'b'", "'b', 'c'", loop(paste(" ", short)))
  one <- sub("  p <- dplyr", "  if (g == 'a') p <- dplyr", all)
  files <- stats::setNames(rep(mixed, 3L), c("a.csv", "b.csv", "c.csv"))
  pl_ways("in one turn of a loop, and now in all", one, all, files, pl_says(new = c(code, code)),
          lazy = pl_says(not_before = c(code, code)))
  pl_ways("in all, and now in one turn of a loop", all, one, files, pl_says(gone = 2L),
          lazy = pl_says(open = 2L))
  # Stacked on others it does not show, and is not known to be gone.
  both <- c(read, pl_reads("b"))
  stacked <- "s <- dplyr::bind_rows(a, b)"
  files <- c(text(), list(b.csv = pl_rows(letters[1:9])))
  pl_ways("stacked before", c(both, stacked), both, files, later = pl_says(open = 1L),
          earlier = unsure)
  pl_ways("stacked now", both, c(both, stacked), files, later = pl_says(open = 1L),
          earlier = unsure)
})

test_that("a table is asked about at the steps that may stand for the one that made it", {
  skip_if_not_installed("readr")
  bad <- pl_rows(c("a", "n/a", "b"))
  clean <- pl_rows(c("a", "c", "b"))
  files <- list(a.csv = clean, b.csv = bad, c.csv = clean, d.csv = bad)
  sorted <- "d <- dplyr::arrange(d, txt)"
  words <- "na_words"
  new <- pl_says(new = words)
  unsure <- pl_says(not_before = words)
  lost <- pl_says(open = 1L)
  # `d` is another file now, and what it was goes by another name.
  pl_ways("a name for another file", pl_reads("d"),
          c(pl_reads("d", "'b.csv'"), sorted, pl_reads("e", "'d.csv'")), files, new, lazy = unsure,
          later = pl_says(), earlier = pl_says(not_before = c(words, words)))
  read <- c(pl_reads("d", "'a.csv'"), pl_reads("b"))
  move <- "dplyr::mutate(d, txt = b$txt)"
  pl_ways("a name for another step", c(read, paste("k <-", move)),
          c(read, paste("m <-", move), "k <- dplyr::mutate(d, txt = sub('a', 'n/a', txt))"), files,
          new, lazy = unsure, later = pl_says(open = 2L),
          earlier = pl_says(not_before = c(words, words, words)))
  # The name says that it is one table of the other run, and the file that it is another one. It
  # is the one of that file, and nothing is known of it when the reader keeps nothing of the path.
  top <- "cfg <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)"
  two <- c(list(cfg.csv = c("path", "a.csv", "c.csv")), files)
  none <- function(name) sprintf("%1$s <- dplyr::filter(%1$s, v > 9)", name)
  all <- function(name) sprintf("%1$s <- dplyr::filter(%1$s, v > 0)", name)
  both <- function(first) {
    c(top, pl_reads("x", "cfg$path[1]"), first("x"), pl_reads("y", "cfg$path[2]"), all("y"))
  }
  now <- c(top, pl_reads("y", "cfg$path[1]"), none("y"))
  either <- pl_says(not_before = "empty_result", open = 1L)
  pl_by_path("the name of a table that was dropped", both(none), now, two, unsure = either)
  empty <- pl_says(new = "empty_result")
  pl_by_path("and nothing in either", both(all), now, two, empty, empty)
  # Of two reads of one file it is the one with the same call.
  twice <- function(name) {
    c(top, pl_reads(name, "cfg$path[1]"), pl_reads(name, "'./a.csv'"),
      sprintf("%1$s <- dplyr::arrange(%1$s, txt)", name))
  }
  pl_ways("a new name for a table that is read twice", twice("x"), twice("y"),
          replace(two, "a.csv", list(bad)), later = lost, earlier = unsure)
  # Of tables without a name another file is another one.
  of <- function(path, more = "") {
    sprintf("readr::read_csv(%s, col_types = 'ddc', lazy = LAZY%s)", path, more)
  }
  seen <- sprintf("print(dplyr::count(%s))", of(c("'a.csv'", "'c.csv'")))
  now <- c(seen, sprintf("print(dplyr::count(%s, txt))", of("'b.csv'")))
  utils::capture.output(pl_ways("one more table without a name", seen, now, files, new))
  # A part of a file is not all of it.
  whole <- "d <- readr::read_csv('b.csv', col_types = 'cdc', lazy = LAZY)"
  parts <- c("d <- readr::read_csv('b.csv', n_max = 1, col_types = 'ddc', lazy = FALSE)",
             pl_reads("d", "'b.csv'"))
  pl_ways("a part of the file before it now", whole, parts, files, later = lost, earlier = unsure)
  pl_ways("a part of the file before it, before", parts, whole, files, later = lost,
          earlier = unsure)
  # Of which part it is a variable does not say.
  top <- c("n <- 9", "u <- data.frame(txt = c('a', 'a', 'b'), w = 1:3)")
  part <- of("'p.csv'", ", n_max = n")
  some <- c(top, sprintf("print(dplyr::left_join(%s, u, by = 'txt'))", part))
  towns <- list(p.csv = pl_rows(c("a", "b", "Rome", "ROME")))
  utils::capture.output(pl_ways("a part that a variable gives", some, some, towns, later = lost,
                                earlier = pl_says(not_before = "category_variants")))
  # A step that was not there before, of a column that nothing had read.
  made <- "d <- dplyr::mutate(d, txt = ifelse(v == 1, 'n/a', txt))"
  pl_ways("a new step", pl_reads("d", "'a.csv'"), c(pl_reads("d", "'a.csv'"), made), files, new,
          lazy = unsure)
  # What is looked for in tables that enter the pipeline is not looked for in
  # one that is made of them.
  read <- pl_reads("d")
  one <- list(d.csv = pl_rows(rep("a", 4)))
  constant <- pl_says(not_before = "constant")
  pl_ways("one value", c(read, "k <- dplyr::arrange(d, v)"), c(read, "k <- dplyr::arrange(d, txt)"),
          one, earlier = constant)
  pl_ways("one value, sorted by it", c(read, "k <- dplyr::arrange(d, txt)"), read, one,
          earlier = constant)
})

test_that("in a loop over files each file has findings of its own", {
  skip_if_not_installed("readr")
  file <- function(from, txt = "c") pl_rows(c("a", txt, "b"), v = 3:1, id = from + 1:3)
  loop <- function(files, ...) {
    c(sprintf("for (f in c(%s)) {", paste0("'", files, ".csv'", collapse = ", ")),
      pl_reads("  d", "f"), ..., "}")
  }
  by_v <- "  d <- dplyr::arrange(d, v)"
  by_txt <- "  d <- dplyr::arrange(d, txt)"
  # The words of `n` were bad, and those of `m` are now.
  before <- list(a.csv = file(0), m.csv = file(3), n.csv = file(6, "n/a"))
  after <- list(a.csv = file(0), m.csv = file(3, "n/a"), n.csv = file(6))
  moved <- pl_says(new = "na_words", gone = 1L)
  gone <- pl_says(gone = 1L)
  unsure <- pl_says(not_before = "na_words")
  all <- c("a", "m", "n")
  pl_ways("the same files", loop(all, by_txt), loop(all, by_txt), before, moved,
          files_after = after)
  pl_ways("the last one left out", loop(all, by_txt), loop(c("a", "m"), by_txt), before, moved,
          files_after = after)
  pl_ways("and sorted in another way", loop(all, by_v), loop(c("a", "m"), by_txt, by_v), before,
          moved, lazy = unsure, earlier = unsure, files_after = after)
  # What base R did in a loop is one step, given the tables of all the turns. With
  # these in another order it is not the same step.
  by_base <- function(files) {
    c(sprintf("files <- c(%s)", toString(sprintf("'%s.csv'", files))), "for (f in files) {",
      pl_reads("  d", "f"), "  d <- d[order(d$txt), ]", "}")
  }
  pl_ways("in another order", by_base(all), by_base(rev(all)),
          list(a.csv = file(0, "n/a"), m.csv = file(3), n.csv = file(6)), lazy = unsure,
          later = pl_says(open = 1L), earlier = unsure)
  # `d` is the last file in both, and any other one has no name.
  pl_ways("another file in the last place", loop(c("a", "n"), by_txt), loop(c("a", "m"), by_txt),
          before, files_after = after)
  pl_ways("another file in the first place", loop(c("n", "a"), by_txt), loop(c("m", "a"), by_txt),
          before, moved, files_after = after)
  # What is done once more after the loop is done to the last file.
  once <- "d <- dplyr::arrange(d, txt)"
  pl_ways("once more after it", loop(all, by_txt), c(loop(all, by_txt), once), before, moved,
          files_after = after)
  pl_ways("after it", loop(all, by_v), c(loop(all, by_v), once), before, moved, lazy = pl_says(),
          later = gone, earlier = unsure, files_after = after)
  pl_ways("another last one", c(loop(c("a", "m"), by_txt), once),
          c(loop(c("a", "n"), by_txt), once), before, pl_says(new = "na_words"))
  # Once more after the loop there is nothing left to leave out, in both runs.
  part <- "  d <- dplyr::filter(d, !is.na(txt))"
  gaps <- list(a.csv = pl_rows(c("a", "b", "")), m.csv = pl_rows(c("c", "d", "")))
  pl_ways("another last one, and nothing left out", c(loop(c("a", "m"), part), part),
          c(loop(c("m", "a"), part), part), gaps)
  # And a declared key that does not hold in one of them is not that of another.
  key <- "  d <- dplyr::arrange(d, id)"
  twice <- pl_rows(letters[1:3], id = c(1, 1, 3))
  pl_ways("a key", loop(all, key), loop(c("a", "m"), key),
          list(a.csv = twice, m.csv = file(3), n.csv = twice), gone, keys = list(d = "id"))
})

test_that("a declared key is looked for in the last turn of a loop, and is not gone from another one", {
  skip_if_not_installed("readr")
  loop <- function(files, line) {
    files <- toString(sprintf("'%s.csv'", files))
    c(sprintf("for (f in c(%s)) {", files), "  d <- readr::read_csv(f, col_types = 'ddc', lazy = LAZY)",
      line, "}")
  }
  sorts <- "  d <- dplyr::arrange(d, id)"
  once <- pl_rows(c("a", "b", "c"))
  twice <- pl_rows(c("a", "b", "c"), id = c(1, 1, 3))
  files <- list(a.csv = once, b.csv = twice, c.csv = twice)
  key <- "key_invalid"
  # The table of `b` has a name when it is the last one: nobody looked at it next to
  # that of `c`, which is new, or gone.
  pl_ways("a file more", loop(c("a", "b"), sorts), loop(c("a", "b", "c"), sorts), files,
          pl_says(new = key), keys = list(d = "id"))
  pl_ways("a file less", loop(c("a", "b", "c"), sorts), loop(c("a", "b"), sorts), files,
          pl_says(gone = 1L), keys = list(d = "id"))
  pl_ways("another order", loop(c("b", "c"), sorts), loop(c("c", "b"), sorts), files,
          keys = list(d = "id"))
  stacks <- "  all <- dplyr::bind_rows(d, if (f != start) all)"
  stacked <- function(files) c(sprintf("start <- '%s.csv'", files[[1L]]), loop(files, stacks))
  pl_ways("all of them, in another order", stacked(c("a", "b", "c")), stacked(c("c", "b", "a")), files,
          keys = list(all = "id"))
})

test_that("in a loop over groups a turn is not known to be that of another run", {
  skip_if_not_installed("readr")
  read <- "d <- readr::read_csv('d.csv', col_types = 'dcdc', lazy = LAZY)"
  file <- function(...) {
    list(d.csv = c("id,txt,v,grp", paste(1:4, c(...), 4:1, c("x", "y", "z", "w"), sep = ",")))
  }
  clean <- file("a", "b", "c", "d")
  first <- file("n/a", "b", "c", "d")
  third <- file("a", "b", "n/a", "d")
  new <- pl_says(new = "na_words")
  unsure <- pl_says(not_before = "na_words")
  loop <- function(...) {
    c(read, sprintf("for (g in c(%s)) {", paste0("'", c(...), "'", collapse = ", ")),
      "  p <- dplyr::arrange(dplyr::filter(d, grp == g), txt)", "}")
  }
  pl_ways("another group", loop("x", "y"), loop("x", "z"), third, lazy = unsure, earlier = unsure)
  # By a function every group is made into the table by a statement of its own.
  calls <- function(...) {
    c(read, "one <- function(g) dplyr::arrange(dplyr::filter(d, grp == g), txt)",
      sprintf("p <- one('%s')", c(...)))
  }
  pl_ways("a call less", calls("x", "y", "z"), calls("x", "y"), clean, new, lazy = unsure,
          earlier = unsure, files_after = first)
  pl_ways("another call", calls("x", "y"), calls("z", "y"), third, lazy = unsure, earlier = unsure)
  # The parts have names, which say which is which.
  named <- c(read, "for (g in c('x', 'y')) assign(g, dplyr::filter(d, grp == g))",
             "x <- dplyr::arrange(x, txt)")
  pl_ways("a loop that gives each of them a name", named, named, clean, new, lazy = unsure,
          earlier = unsure, files_after = first)
})

test_that("the files of a loop are told apart as far as their paths are known", {
  skip_if_not_installed("readr")
  bad <- function(from) pl_rows(c("a", "n/a"), id = from + 0:1)
  clean <- function(from) pl_rows(c("a", "c"), id = from + 0:1)
  files <- list(a.csv = clean(1), b.csv = bad(3), c.csv = clean(5), d.csv = bad(7),
                e.csv = pl_rows(c("d", "e"), id = 9:10))
  with <- function(...) c(list(cfg.csv = c("path", paste0(c(...), ".csv"))), files)
  top <- "cfg <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)"
  new <- pl_says(new = "na_words")
  either <- pl_says(not_before = "na_words", open = 1L)
  moved <- pl_says(new = "na_words", gone = 1L)
  # The paths are from `cfg`, and a reader that keeps nothing of them leaves it open which turn is
  # which.
  one <- c(top, "for (i in seq_len(nrow(cfg))) {", pl_reads("  d", "cfg$path[i]"),
           "  d <- dplyr::arrange(d, txt)", "}")
  pl_by_path("the same files", one, one, with("a", "b"), unsure = either)
  pl_by_path("a bad file for a good one", one, one, with("a", "c"), new, new, files_after = with("a", "b"))
  pl_by_path("one more at the end", one, one, with("a", "b"), unsure = either,
             files_after = with("a", "b", "c"))
  pl_by_path("one more in front", one, one, with("a", "b"), unsure = either,
             files_after = with("c", "a", "b"))
  named <- c("for (p in c('b.csv', 'a.csv')) {", pl_reads("  d", "p"),
             "  d <- dplyr::arrange(d, txt)", "}")
  pl_ways("named in the script", one, named, with("b", "a"))
  pl_ways("named in a list", named, one, with("b", "a"))
  # In memory, and the word comes in at the step.
  made <- function(name, how) {
    c(top, "for (i in seq_len(nrow(cfg))) {", pl_reads(name, "cfg$path[i]", "FALSE"),
      sprintf("%1$s <- dplyr::mutate(%1$s, txt = %2$s('c', 'n/a', txt))", name, how), "}")
  }
  good <- list(before = with("a", "e"), more = with("e", "e", "a"), turned = with("e", "a"))
  pl_by_path("told in other words, a file more", made("d", "sub"), made("d", "gsub"), good$before,
             moved, either, files_after = good$more)
  pl_by_path("told in other words, a file more in front", made("d", "sub"), made("d", "gsub"),
             good$before, unsure = either, files_after = with("e", "a", "e"))
  pl_by_path("under another name, a file more", made("d", "sub"), made("k", "sub"), good$before,
             unsure = either, files_after = good$more)
  pl_ways("under another name in other words, turned round", made("d", "sub"), made("k", "gsub"),
          good$before, moved, files_after = good$turned)
})

test_that("the turns of a loop are told apart by the table that is not the same in each of them", {
  skip_if_not_installed("readr")
  bad <- function(from) pl_rows(c("a", "n/a"), id = from + 0:1)
  clean <- function(from) pl_rows(c("a", "c"), id = from + 0:1)
  with <- function(paths, ...) {
    c(list(cfg.csv = c("path", paste0(paths, ".csv")), l.csv = c("id", 1:9)), list(...))
  }
  top <- c("l <- readr::read_csv('l.csv', col_types = 'd', lazy = LAZY)",
           "u <- data.frame(id = as.numeric(1:9))",
           "cfg <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)")
  loop <- function(over, path, step) {
    c(top, paste0("for (", over, ") {"), pl_reads("  d", path), paste("  x <-", step), "}")
  }
  # The word was in the first file, which is gone, and is in the one that is the first now. What
  # was said of the join of that file is gone with it, and what is said of the last one's is new.
  moved <- pl_says(new = c("join_unmatched", "na_words"), gone = 2L)
  first <- with(c("a", "b"), a.csv = bad(1), b.csv = clean(3), c.csv = clean(5))
  then <- with(c("b", "c"), a.csv = bad(1), b.csv = bad(3), c.csv = clean(5))
  # Every file is put next to one table, which is given first and made here or read from a file.
  steps <- c("dplyr::left_join(u, d, by = 'id') |> dplyr::arrange(txt)",
             "dplyr::left_join(l, d, by = 'id') |> dplyr::arrange(txt)",
             "dplyr::bind_rows(u, d) |> dplyr::arrange(txt)")
  for (step in steps) {
    lines <- loop("p in cfg$path", "p", step)
    says <- if (grepl("bind", step)) pl_says(new = c("bind_partial", "na_words"), gone = 1L) else moved
    pl_ways(step, lines, lines, first, says, files_after = then)
  }
  called <- c(top, "xs <- lapply(cfg$path, function(p) {",
              "  dplyr::left_join(u, readr::read_csv(p, col_types = 'ddc', lazy = LAZY), by = 'id') |>",
              "    dplyr::arrange(txt)", "})")
  pl_ways("read in the call", called, called, first, moved, files_after = then)
  # That table can be made, or read, anew in every turn.
  for (other in c("  l <- data.frame(id = as.numeric(1:9))", paste0("  ", top[[1L]]))) {
    turn <- function(to) {
      c(other, pl_reads("  d", "p"), paste0("  ", to, "dplyr::left_join(l, d, by = 'id') |> dplyr::arrange(txt)"), "}")
    }
    lines <- c(top, "for (p in cfg$path) {", turn("x <- "))
    pl_ways(paste("in a loop", other), lines, lines, first, moved, files_after = then)
    lines <- c(top, "one <- function(p) {", turn(""), "xs <- lapply(cfg$path, one)")
    pl_ways(paste("in a function", other), lines, lines, first, moved, files_after = then)
  }
  # A list of one file has got another one, in front of it.
  pl_ways("one more in front", called, called, with("a", a.csv = bad(1), b.csv = bad(3)),
          pl_says(new = c("join_unmatched", "na_words")),
          files_after = with(c("b", "a"), a.csv = bad(1), b.csv = bad(3)))
  # Of files that are not known it is left open.
  lines <- loop("i in seq_len(nrow(cfg))", "cfg$path[i]", steps[[1L]])
  unsure <- pl_says(not_before = c("join_unmatched", "join_unmatched", "na_words"), open = 3L)
  pl_by_path("by the number of the turn", lines, lines, first, moved, unsure, files_after = then)
  # What a function does on the side has no name to go by.
  file <- function(...) pl_rows(c("a", "c", "d"), id = c(...))
  side <- c(top, "one <- function(p) {", pl_reads("  d", "p"),
            "  s <- dplyr::distinct(d, id, .keep_all = TRUE)", "  d", "}",
            "x1 <- one(cfg$path[1])", "x2 <- one(cfg$path[2])")
  either <- pl_says(not_before = "distinct_arbitrary", open = 1L)
  pl_by_path("a step without a name", side, side,
             with(c("a", "b"), a.csv = file(1, 1, 2), b.csv = file(3:5), c.csv = file(6:8)),
             pl_says(new = "distinct_arbitrary", gone = 1L), either,
             files_after = with(c("b", "c"), a.csv = file(1, 1, 2), b.csv = file(3, 3, 4), c.csv = file(6:8)))
})

# The files of the tables that a script reads next to a list of files `cfg`: what each of them is
# called, or "?" where the path was not read.
pl_opened <- function(lines, lazy = TRUE, env = pl_env(), audit = FALSE) {
  csv <- c("path,other,what", "a.csv,b.csv,k1", "b.csv,c.csv,k2", "c.csv,a.csv,k3")
  files <- c(list(cfg.csv = csv), stats::setNames(rep(list(c("v", "1")), 3L), c("a.csv", "b.csv", "c.csv")))
  top <- sprintf("cfg <- readr::read_csv('cfg.csv', col_types = 'ccc', lazy = %s)", lazy)
  run <- pl_run_on(files, c(top, lines), env = env)
  expect_length(run$notes, 0L)
  if (audit) return(run)
  reads <- Filter(function(n) n$class == "read", unname(run$nodes))[-1L]
  vapply(run$files[vapply(reads, `[[`, character(1L), "file")], function(f) {
    if (f$kind == "unread") "?" else f$display
  }, character(1L), USE.NAMES = FALSE)
}

test_that("the file of a table is on record when its reader has the path in memory", {
  skip_if_not_installed("readr")
  skip_if_not_installed("vroom")
  # readr hands the path on to vroom, which makes text of it that is in memory.
  readers <- c("readr::read_csv(%s, col_types = 'd', lazy = TRUE)", "readr::read_csv2(%s, col_types = 'd')",
               "readr::read_tsv(%s, col_types = 'd', lazy = TRUE)", "readr::read_delim(%s, ',', col_types = 'd')",
               "vroom::vroom(%s, ',', col_types = 'd')")
  given <- c(
    "cfg$path[2]" = "b.csv", "cfg[[k]][3]" = "a.csv", "cfg[3, ]$path" = "c.csv", "p" = "b.csv",
    "rev(cfg$path)[1]" = "c.csv", "cfg$path[cfg$what == 'k2']" = "b.csv", "own(cfg$path)" = "c.csv",
    "dplyr::pull(cfg, other)[2]" = "c.csv", "file.path('.', cfg$path[1])" = "a.csv", "'b.csv'" = "b.csv"
  )
  top <- c("k <- 'other'", "p <- cfg$path[2]", "own <- function(x) x[[3]]")
  for (lazy in c(TRUE, FALSE)) {
    env <- pl_env()
    lines <- unlist(lapply(readers, function(read) paste0("d <- ", sprintf(read, names(given)))))
    expect_identical(pl_opened(c(top, lines), lazy, env), rep(unname(given), length(readers)),
                     label = paste("lazily:", lazy))
    # The list has not been read for it.
    expect_identical(tidyaudit:::.pl_in_memory(env$cfg$path), !lazy)
  }
  read <- function(path) sprintf(readers[[1L]], path)
  ways <- list(
    c("for (i in c(3, 1)) {", "p <- cfg$path[i]", "message(i)", paste("d <-", read("p")), "}"),
    c("one <- function(...) readr::read_csv(...)", "two <- function(q) one(q, col_types = 'd', lazy = TRUE)",
      "l <- lapply(cfg$path[c(3, 1)], two)"),
    "l <- lapply(c(3, 1), function(i) do.call(readr::read_csv, list(cfg$path[i], col_types = 'd')))",
    c("one <- function(i) function() readr::read_csv(cfg$path[i], col_types = 'd')", "a <- one(3)()", "b <- one(1)()")
  )
  for (lines in ways) {
    expect_identical(pl_opened(lines), c("c.csv", "a.csv"), label = paste(lines, collapse = "; "))
  }
  # These keep nothing of it.
  none <- c("utils::read.csv(%s)", "readr::read_fwf(%s, readr::fwf_widths(1, 'v'), col_types = 'c')",
            "readr::with_edition(1, readr::read_csv(%s, col_types = 'd'))")
  lines <- paste0("d <- ", sprintf(none, "cfg$path[2]"))
  expect_identical(pl_opened(lines), rep("?", 3L))
  expect_identical(pl_opened(lines, lazy = FALSE), rep("b.csv", 3L))
  # A name that runs a function is asked as often as the script asks.
  env <- pl_env()
  lines <- c("n <- 0", "one <- function() {", "asked <- function() { n <<- n + 1; cfg$path[1] }",
             "makeActiveBinding('p', asked, environment())", read("p"), "}", "d <- one()")
  expect_identical(pl_opened(lines, env = env), "a.csv")
  expect_identical(env$n, 1)
})

test_that("what a reader has in memory need not be a file of the script's", {
  skip_if_not_installed("readr")
  read <- function(path, more = "") sprintf("d <- readr::read_csv(%s, col_types = 'd'%s)", path, more)
  listed <- "l <- readr::read_csv('l.csv', col_types = 'c', lazy = TRUE)"
  text <- c("writeLines(c('lit', '\"v\n1\"'), 'l.csv')", listed)
  in_utf16 <- "writeBin(unlist(iconv('v\n1\n', 'UTF-8', 'UTF-16LE', toRaw = TRUE)), 'a.csv')"
  temporary <- c("t <- tempfile(fileext = '.csv')", "writeLines(c('v', '1'), t)", "writeLines(c('path', t), 'l.csv')",
                 listed)
  cases <- list(
    # vroom writes these to a file of its own, in the folder for temporary ones.
    "data in the text" = c(text, read("l$lit[1]"), "<inline data>"),
    "data in the text, given as such" = c(text, read("I(l$lit[1])"), "<inline data>"),
    "another encoding" = c(in_utf16, read("cfg$path[1]", ", locale = readr::locale(encoding = 'UTF-16LE')"), "?"),
    # Where a script can have one too, which is known when its path was read.
    "a temporary file" = c(temporary, read("l$path[1]"), "?"),
    "several files" = c(read("cfg$path[1:2]"), "?")
  )
  for (name in names(cases)) {
    lines <- cases[[name]]
    said <- pl_opened(lines[-length(lines)])
    expect_identical(said[[length(said)]], lines[[length(lines)]], label = name)
  }
  said <- pl_opened(c(temporary, read("t")))
  expect_match(said[[length(said)]], "[.]csv$")
})

test_that("readr is not changed by a look at the call that it makes", {
  skip_if_not_installed("readr")
  read <- "readr::read_csv(cfg$path[1], col_types = 'd', lazy = TRUE)"
  # What is said, by whom and how far down, and what comes of it.
  lines <- c(
    "said <- list()", "note <- function(cnd) {", "calls <- as.character(lapply(sys.calls(), function(x) x[[1]]))",
    "at <- max(which(calls == 'readr::read_csv'))",
    "text <- sub(basename(getwd()), '', conditionMessage(cnd), fixed = TRUE)",
    "said[[length(said) + 1]] <<- list(class(cnd), text, calls[at:(at + 2)])", "}",
    "writeLines(c('v', '1', 'oops'), 'a.csv')", "for (path in list(cfg$path[1], 'none.csv', 'b.csv')) {",
    "try(withCallingHandlers(print(readr::read_csv(path, col_types = 'd', lazy = FALSE)), condition = note), silent = TRUE)", "}"
  )
  run <- function(audited) {
    env <- pl_env()
    if (audited) {
      audit <- pl_opened(lines, env = env, audit = TRUE)
      expect_identical(vapply(audit$stopped, `[[`, character(1L), "display"), "none.csv")
    } else {
      dir <- pl_dir()
      on.exit(unlink(dir, recursive = TRUE), add = TRUE)
      writeLines(c("path", "a.csv"), file.path(dir, "cfg.csv"))
      writeLines(c("v", "1"), file.path(dir, "b.csv"))
      env$cfg <- readr::read_csv(file.path(dir, "cfg.csv"), col_types = "c", lazy = TRUE)
      suppressWarnings(pl_in_dir(dir, eval(parse(text = lines), env)))
    }
    env$said
  }
  utils::capture.output(plain <- run(FALSE), audited <- run(TRUE))
  expect_gt(length(plain), 1L)
  expect_identical(audited, plain)
  expect_false(exists("::", envir = asNamespace("readr"), inherits = FALSE))
})

test_that("two runs have read one file whatever the script takes its path from", {
  skip_if_not_installed("readr")
  bad <- function(from) pl_rows(c("a", "n/a"), id = from + 0:1)
  clean <- function(from) pl_rows(c("a", "c"), id = from + 0:1)
  # The files, of which those given have a missing value spelled out, and a list of them.
  files <- function(..., list = c("a.csv,c.csv,3", "b.csv,b.csv,1", "c.csv,a.csv,2")) {
    all <- list(a.csv = clean(1), b.csv = clean(3), c.csv = clean(5))
    for (name in c(...)) all[[name]] <- bad(2 * match(name, names(all)) - 1)
    c(list(cfg.csv = c("path,other,ord", list)), all)
  }
  top <- c("cfg <- readr::read_csv('cfg.csv', col_types = 'ccd', lazy = LAZY)",
           "one <- function(p) dplyr::arrange(readr::read_csv(p, col_types = 'ddc', lazy = LAZY), txt)",
           "nth <- function(i) one(cfg$path[i])")
  loop <- function(over, path = "cfg$path[i]", more = NULL) {
    c(sprintf("for (%s) {", over), more, sprintf("d <- one(%s)", path), "}")
  }
  all <- loop("i in 1:3")
  word <- pl_says(new = "na_words")
  either <- pl_says(not_before = "na_words", open = 1L)
  # The same script, and another list or other files.
  same <- function(label, lines, before, after = before, ...) {
    pl_ways(label, c(top, lines), c(top, lines), before, files_after = after, ...)
  }
  moved <- c("b.csv,b.csv,1", "c.csv,a.csv,2", "a.csv,c.csv,3")
  same("one more has the problem", all, files("b.csv"), files("a.csv", "b.csv"), full = word)
  same("another order", all, files("b.csv"), files("b.csv", list = moved))
  same("another order, and one more has it", all, files("b.csv"), files("b.csv", "c.csv", list = moved),
       full = word)
  same("one by itself, and all in a loop", c("ref <- one('b.csv')", all), files("b.csv"))
  same("two reads in one turn", c("for (i in 1:2) {", "x <- one(cfg$path[i])", "y <- one(cfg$other[i])", "}"),
       files("a.csv", list = c("a.csv,b.csv,1", "c.csv,c.csv,2")),
       files("a.csv", "b.csv", list = c("a.csv,b.csv,1", "c.csv,c.csv,2")), full = word)
  same("the rows are in a file", c("rows <- as.integer(readLines('rows.txt'))", "l <- lapply(rows, nth)"),
       c(files("a.csv", "c.csv"), list(rows.txt = c("1", "2"))),
       c(files("a.csv", "c.csv"), list(rows.txt = c("3", "2"))), full = pl_says(new = "na_words", gone = 1L))
  # Another script, and the same files.
  other <- function(label, before, after, says = pl_says()) {
    pl_ways(label, c(top, before), c(top, after), files("b.csv"), says)
  }
  by <- list(
    "by a name" = loop("p in cfg$path", "p"), "in a list" = "l <- lapply(1:3, nth)",
    "handed on" = "l <- Reduce(function(l, i) c(l, list(nth(i))), 2:3, list(nth(1)))",
    "the other way round" = loop("i in 3:1"), "another column" = loop("i in 1:3", "cfg$other[i]"),
    "sorted" = c("cfg <- dplyr::arrange(cfg, ord)", all),
    "by a condition" = loop("i in 1:3", "p", c("p <- cfg$path[i]", "if (i != 2) p <- cfg$path[4 - i]")),
    "a value in the call" = loop("i in 1:3", "p", c(
      "p <- cfg$path[i]", "d <- rlang::inject(readr::read_csv(!!p, col_types = 'ddc', lazy = LAZY)) |> dplyr::arrange(txt)"
    )),
    "turn by turn" = c("d <- one(cfg$path[1])", "d <- one(cfg[['path']][2])", "d <- nth(3)"),
    "written out" = loop("p in c('c.csv', 'a.csv', 'b.csv')", "p")
  )
  for (way in names(by)) {
    other(way, all, by[[way]])
    other(paste(way, "before"), by[[way]], all)
  }
  other("one of them, and now all", "l <- list(nth(2))", c("l <- list(nth(2))", all))
  # A list is known by its file too, and not by its name.
  lists <- function(prev, cur) {
    c(sprintf("%s <- readr::read_csv('%s.csv', col_types = 'c', lazy = LAZY)", c("prev", "cur"), c(prev, cur)),
      top[[2L]], "x <- one(prev$path[1])", "y <- one(cur$path[1])")
  }
  pl_ways("two lists that were mixed up", lists("jan", "feb"), lists("feb", "jan"),
          c(files("b.csv"), list(jan.csv = c("path", "a.csv"), feb.csv = c("path", "b.csv"))))
  # The same path is another file in another folder.
  folder <- function(first, then) {
    c(top, sprintf("for (k in c('a', 'b')) { dir.create(k, showWarnings = FALSE); %s }",
                   "file.copy(paste0(k, '.csv'), file.path(k, 'x.csv'), copy.date = TRUE, overwrite = TRUE)"),
      sprintf("setwd('%s')", first), "x <- one(cfg$path[1])", sprintf("setwd('../%s')", then),
      "y <- one(cfg$path[1])", "setwd('..')")
  }
  pl_ways("in another folder", folder("a", "b"), folder("b", "a"), files("b.csv", list = "x.csv,x.csv,1"))
  # When a reader keeps nothing of the path, a loop over the files leaves it open.
  loads <- function(...) {
    c(top[[1L]], "for (i in 1:3) {", pl_reads("d", "cfg$path[i]", "FALSE"), "d <- dplyr::arrange(d, txt)", ..., "}")
  }
  pl_by_path("in a loop", loads(), loads(), files("b.csv"), unsure = either)
  pl_by_path("in a loop, one more has it", loads(), loads("d <- dplyr::mutate(d, w = 1)"), files("b.csv"), word,
             pl_says(not_before = c("na_words", "na_words"), open = 1L), files_after = files("a.csv", "b.csv"))
  # A problem that no file had is new, and one that none has now is gone.
  pl_by_path("in a loop, none had it", loads(), loads(), files(), word, word, files_after = files("b.csv"))
  gone <- pl_says(gone = 1L)
  pl_by_path("in a loop, none has it", loads(), loads(), files("b.csv"), gone, gone, files_after = files())
})

test_that("a file is what it was when it was read, whatever is put in its place later on", {
  skip_if_not_installed("readr")
  # Windows does not let go of a file that is read lazily.
  skip_on_os("windows")
  put <- function(file) sprintf("file.copy(%s, 'now.csv', overwrite = TRUE, copy.date = TRUE)", file)
  bad <- function(from) pl_rows(c("a", "n/a"), id = from + 0:1)
  # A list of files for each month.
  lists <- function(jan) {
    list(jan.csv = c("path", jan), feb.csv = c("path", "c.csv"),
         a.csv = bad(1), b.csv = bad(3), c.csv = pl_rows(c("a", "c"), id = 5:6))
  }
  lines <- c(
    "for (m in c('jan', 'feb')) {", put("paste0(m, '.csv')"),
    "cfg <- readr::read_csv('now.csv', col_types = 'c', lazy = LAZY)", "p <- cfg$path[1]",
    "d <- readr::read_csv(p, col_types = 'ddc', lazy = LAZY) |> dplyr::arrange(txt)", "}"
  )
  pl_ways("a list of files", lines, lines, lists("a.csv"), pl_says(new = "na_words", gone = 1L),
          files_after = lists("b.csv"))
  pl_ways("the same list of files", lines, lines, lists("a.csv"))
  # Nearly all values are numbers: in the whole table, and in the other January in the rows alone
  # that a step lets through.
  table <- function(words, n = 20L) {
    pl_rows(c(rep("x", words), seq(words + 1L, n) + 0.5), id = seq_len(n))
  }
  files <- function(words) list(jan.csv = table(words), feb.csv = table(0L))
  lines <- c(put("'jan.csv'"), pl_reads("a", "'now.csv'"), "z <- dplyr::arrange(a, txt)",
             "b <- dplyr::filter(a, id > 5)", put("'feb.csv'"), pl_reads("e", "'now.csv'"))
  first <- pl_audit_of(files(1L), gsub("LAZY", "TRUE", lines))
  then <- pl_audit_of(files(6L), gsub("LAZY", "TRUE", lines))
  expect_identical(pl_next_to(then, first), pl_says(not_before = "text_number", gone = 1L))
  # Earlier versions have the size and the time of a file on record as they were in the end.
  for (audit in list(first, then)) expect_length(unique(lapply(audit$nodes, `[[`, "file_state")), 3L)
  first$nodes <- lapply(first$nodes, function(n) n[names(n) != "file_state"])
  expect_identical(pl_next_to(then, first), pl_says(not_before = "text_number", gone = 1L))
})

test_that("tables of one name are told apart by two files that are known, and by no less", {
  skip_if_not_installed("readr")
  skip_if_not_installed("vroom")
  good <- function(from) pl_rows(c("a", "b"), id = from + 0:1)
  bad <- function(from) pl_rows(c("a", "n/a"), id = from + 0:1)
  files <- list(a.csv = good(1), b.csv = bad(3))
  # vroom() is given a list, and of an element of a vector it is not on record
  # which file it was, also in a run that read everything.
  read <- function(name, path) {
    sprintf("%s <- vroom::vroom(%s, altrep = LAZY, col_types = 'ddc', show_col_types = FALSE)", name, path)
  }
  fs <- "fs <- c('a.csv', 'b.csv')"
  ways <- list(
    "written out" = c(read("x", "'a.csv'"), read("y", "'b.csv'")),
    "elements" = c(fs, read("x", "fs[1]"), read("y", "fs[2]")),
    "a loop" = c(fs, "for (f in fs) {", read("  d", "f"), "}"),
    "a loop over numbers" = c(fs, "for (i in 1:2) {", read("  d", "fs[i]"), "}")
  )
  for (pair in list(1:2, 2:1, 3:4, 4:3)) {
    expect_identical(pl_in_full(ways[[pair[[1L]]]], ways[[pair[[2L]]]], files), pl_says(),
                     label = paste(names(ways)[pair], collapse = ", then "))
  }
  # What a step of base R made in a loop goes back to no file.
  loop <- function(...) {
    c("for (f in c('a.csv', 'b.csv', 'a.csv')) {", pl_reads("  d", "f"), ...,
      "  d <- dplyr::filter(d, v > 0)", "}")
  }
  sorted <- loop("  d <- d[order(d$v), ]")
  expect_identical(pl_in_full(loop(), sorted, files)$new, "na_words")
  expect_identical(pl_in_full(sorted, loop(), files), pl_says(gone = 1L))
  # A function reads two files into tables that have a name, or does one step more.
  load <- function(...) {
    c("load <- function(p) {", pl_reads("  d", "p"), ..., "  d", "}", "x <- load('a.csv')",
      "y <- load('b.csv')")
  }
  more <- load("  d <- dplyr::mutate(d, w = 1)")
  twice <- list(a.csv = good(1), b.csv = pl_rows(c("a", "b"), id = c(3, 3)))
  expect_identical(pl_in_full(load(), more, twice, keys = list(y = "id")), pl_says())
  expect_identical(pl_in_full(more, load(), twice, keys = list(y = "id")), pl_says())
  # `d` was sorted when it was the second file, and is bad in the first one now.
  lines <- c("load <- function(p) readr::read_csv(p, col_types = 'ddc', lazy = LAZY)",
             "d <- load('a.csv')", "d <- load('b.csv')", "d <- dplyr::arrange(d, txt)")
  pl_ways("another file of the name", lines, lines, files, pl_says(new = "na_words"), lazy = pl_says(),
          later = pl_says(), earlier = pl_says(not_before = "na_words"),
          files_after = list(a.csv = bad(1), b.csv = bad(3)))
})

test_that("a file is known by its path where that was read, or is written out", {
  skip_if_not_installed("readr")
  files <- list(cfg.csv = c("path", "a.csv"), a.csv = pl_rows(c("a", "c")),
                b.csv = pl_rows(c("b", "n/a")), c.csv = pl_rows(c("g", "h")),
                d.csv = pl_rows(c("d", "n/a")), e.csv = pl_rows(c("e", "f")))
  top <- "cfg <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)"
  # Of these the first path is written out, and the second is not.
  among <- function(...) {
    c(top, sprintf("for (p in list(%s)) {", paste(c(...), collapse = ", ")), pl_reads("d", "p"),
      "d <- dplyr::arrange(d, txt)", "}")
  }
  before <- among("'b.csv'", "cfg$path[1]")
  after <- replace(files, "cfg.csv", list(c("path", "d.csv")))
  new <- pl_says(new = "na_words")
  pl_ways("one of two is written out", before, before, files, new, files_after = after)
  pl_ways("and comes after it now", before, among("cfg$path[1]", "'b.csv'"), files, new,
          files_after = after)
  # A path that nobody has read can be that one too, as far as is known.
  again <- pl_says(not_before = "na_words")
  pl_ways("one of two is written out, by base R", pl_by_base(before), pl_by_base(before), files, new,
          lazy = again, later = again, files_after = after)
  # Two that are both known are not one, whichever the other file is.
  pl_ways("another one is written out", before, among("'d.csv'", "cfg$path[1]"), files,
          pl_says(new = "na_words", gone = 1L))
  # Nor are they when one call has read them.
  edit <- "d <- dplyr::mutate(d, txt = sub('c', 'n/a', txt))"
  two <- c(top, "p <- 'c.csv'", pl_reads("e", "p"), pl_reads("d", "cfg$path[1]"), edit)
  one <- c(top, "p <- 'e.csv'", pl_reads("d", "p"), edit)
  pl_ways("another call reads the table now", two, one, files, pl_says(gone = 1L))
  pl_ways("another call read the table before", one, two, files, new)
  # Read by its path in one run, and by a variable in the other.
  both <- function(...) {
    read <- "vroom::vroom(%s, altrep = LAZY, col_types = 'ddc', show_col_types = FALSE)"
    sprintf("t <- list(%s)", paste(sprintf(read, c(...)), collapse = ", "))
  }
  pl_ways("in a list", both("'a.csv'", "'b.csv'"),
          c("fs <- c('a.csv', 'b.csv')", both("fs[1]", "fs[2]")), files,
          later = pl_says(open = 1L), earlier = pl_says(not_before = "na_words"))
})

test_that("a problem found below a table that was not looked at is that table's too", {
  skip_if_not_installed("readr")
  # This reader is lazy, and keeps nothing of the path that it was given.
  read <- function(path) {
    sprintf("r <- readr::read_fwf(%s, readr::fwf_widths(c(1, 3), c('id', 'txt')), col_types = 'dc', lazy = LAZY)", path)
  }
  top <- "cfg <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)"
  lines <- c(top, unlist(lapply(c("'b.txt'", "cfg$path[1]", "cfg$path[2]"), function(path) {
    c(read(path), "d <- dplyr::arrange(r, txt)")
  })))
  files <- function(...) {
    list(cfg.csv = c("path", ...), a.txt = c("1a  ", "2c  "), b.txt = c("3a  ", "4n/a"), c.txt = c("5a  ", "6c  "))
  }
  # Both runs read `b.txt` by its name, one of them read it from the list as well, and the other
  # one another file.
  pl_ways("it was in the list", lines, lines, files("b.txt", "c.txt"), files_after = files("a.txt", "c.txt"))
  pl_ways("it is in the list", lines, lines, files("a.txt", "c.txt"), files_after = files("b.txt", "c.txt"))
})

test_that("what is made of the files of a loop after it is not one of its turns", {
  skip_if_not_installed("readr")
  files <- list(a.csv = pl_rows(letters[1:3]), b.csv = pl_rows(c("a", "n/a", "c")),
                c.csv = pl_rows(letters[4:6]))
  with <- function(...) c(list(cfg.csv = c("path", paste0(c(...), ".csv"))), files)
  top <- "cfg <- readr::read_csv('cfg.csv', col_types = 'c', lazy = LAZY)"
  stacked <- c(top, "all <- list()", "for (i in seq_len(nrow(cfg))) {",
               pl_reads("  d", "cfg$path[i]"), "  all[[i]] <- d", "}",
               "all <- dplyr::bind_rows(all)")
  lost <- pl_says(open = 1L)
  unsure <- pl_says(not_before = "na_words")
  pl_ways("the last file leaves", stacked, stacked, with("a", "b", "c"), later = lost,
          earlier = unsure, files_after = with("a", "b"))
  pl_ways("the first file leaves", stacked, stacked, with("a", "b", "c"), later = lost,
          earlier = unsure, files_after = with("b", "c"))
  # What is saved and read back goes by a file that is known.
  saved <- function(x, y) {
    c(top, pl_reads(x, "cfg$path[1]"), sprintf("saveRDS(%s, 't.rds')", x),
      sprintf("%s <- readRDS('t.rds')", y))
  }
  rows <- "duplicate_rows"
  twice <- list(cfg.csv = c("path", "a.csv"),
                a.csv = pl_rows(c("a", "a", "b"), c(5, 5, 6), c(1, 1, 2)))
  pl_ways("saved and read back, and renamed", saved("x", "y"), saved("k", "m"), twice, later = lost,
          earlier = pl_says(not_before = rows))
})

test_that("a check that needed a value that was not in memory was not made, and no other", {
  skip_if_not_installed("readr")
  # What a run says that could read the value, and what is said of it next to a
  # run that could not. A column that lost its zeros is not among the ones that
  # are listed as guessed, so that `list` is not known to be the same either.
  values <- c(input = "in.csv", none = "zz", class = "NA", key = "id", word = "z", never = "never",
              group = "g")
  files <- list(
    in.csv = c("id,code", "1,007", "2,012"), l.csv = c("id,g,v", "1,a,10", "1,NA,NA", "2,b,30"),
    r.csv = c("id,w", "1,1", "1,2", "3,3"), m.csv = c("id,w", "NA,1", "1,2"),
    big.csv = c("id,long", "1,12345678901234567", "2,5"), text.csv = c("a,b", "x,y", "z,w"),
    ways.csv = c("g,v", "north,1", "North,2", "south,3")
  )
  l <- "l <- utils::read.csv('l.csv')"
  r <- "r <- utils::read.csv('r.csv')"
  many <- c("join_many_to_many", "join_unmatched")
  cases <- list(
    "the file it is read from" = list("d <- utils::read.csv(input)", "leading_zeros", list = "types_guessed",
                                      file = TRUE),
    "the file it is read from, without a name" = list(
      "invisible(utils::read.csv(input))", "leading_zeros", list = "types_guessed", file = TRUE
    ),
    "the words for a missing value" = list(
      "d <- utils::read.csv('in.csv', na.strings = none)", "leading_zeros", list = "types_guessed"
    ),
    "the words for a missing value, to read.table()" = list(
      "d <- utils::read.table('in.csv', header = TRUE, sep = ',', na.strings = none)", "leading_zeros",
      list = "types_guessed"
    ),
    "the words for a missing value, to readr" = list(
      "d <- readr::read_csv('big.csv', na = none, show_col_types = FALSE)", "big_int"
    ),
    "the types" = list("d <- utils::read.csv('in.csv', colClasses = class)", c("leading_zeros", "types_guessed")),
    "the types, where no column is a number" = list(
      "d <- utils::read.csv('text.csv', colClasses = class)", "types_guessed"
    ),
    "the keys" = list(c(l, r, "j <- suppressWarnings(dplyr::left_join(l, r, by = key))"), many),
    "the keys, without a name" = list(
      c(l, r, "readr::write_csv(suppressWarnings(rlang::inject(dplyr::left_join(l, r, by = !!key))), 'out.csv')"), many
    ),
    "the keys of merge()" = list(c(l, r, "j <- merge(l, r, by = key)"), c("join_many_to_many", "join_rows_lost")),
    "how missing keys match, and some are missing" = list(
      c("m <- utils::read.csv('m.csv')", "n <- m[2:1, ]", "j <- dplyr::left_join(m, n, by = 'id', na_matches = never)"),
      "join_unmatched"
    ),
    "a condition" = list(c(l, "k <- dplyr::filter(l, g != word)"), "filter_na"),
    "a condition, without a name" = list(
      c(l, "readr::write_csv(rlang::inject(dplyr::filter(l, g != !!word)), 'out.csv')"), "filter_na"
    ),
    "the groups" = list(
      c(l, "s <- rlang::inject(dplyr::summarise(l, t = sum(v), .by = !!key))"), "summary_na"
    ),
    "the groups, one of them written in two ways" = list(
      c("w <- utils::read.csv('ways.csv')", "s <- rlang::inject(dplyr::summarise(w, t = sum(v), .by = !!group))"),
      "split_groups"
    )
  )
  areas <- pl_rule_areas(".pl_rules_join", ".pl_rules_filter", ".pl_rules_summarise", ".pl_rules_read",
                         ".pl_rules_files", ".pl_rule_write")
  for (name in names(cases)) {
    lines <- cases[[name]][[1L]]
    codes <- cases[[name]][[2L]]
    run <- function(lazy, baseline = NULL) pl_run_cfg(values, lines, files, lazy, baseline)
    says <- function(audit) pl_compared(audit, but = "cfg")
    eager <- run(FALSE)
    expect_true(all(codes %in% pl_codes(eager)), label = name)
    lazy <- run(TRUE, eager)
    expect_length(lazy$notes, 0L)
    expect_false(any(codes %in% pl_codes(lazy)), label = name)
    # Of what is only worth knowing it is not said that it is gone. Where it is not known which file it
    # is, a list that is not the same may be of another one.
    listed <- vapply(eager$flags, function(f) f$code %in% codes && f$severity != "info", logical(1L))
    again <- if (isTRUE(cases[[name]]$file)) cases[[name]]$list else character()
    expect_identical(says(lazy), pl_says(not_before = again, open = sum(listed)), label = name)
    expect_identical(says(run(FALSE, run(TRUE))), pl_says(not_before = sort(c(codes, cases[[name]]$list))),
                     label = name)
    # On record at the step, in the area of the report the finding belongs to.
    given <- Filter(function(u) identical(u$kind, "given"), lazy$unchecked)
    expect_length(given, 1L)
    wanted <- unique(unlist(lapply(given[[1L]]$unsaid, `[[`, "codes")))
    expect_true(all(codes %in% wanted), label = name)
    expect_setequal(given[[1L]]$areas, unique(unname(areas[wanted])))
    # The value was not a table: the run followed all of those.
    expect_false(tidyaudit:::.pl_adrift(lazy), label = name)
  }
})

test_that("what a value that was not in memory has no part in is new, or gone, whatever it was wanted for", {
  skip_if_not_installed("readr")
  values <- c(never = "never", key = "id")
  m <- c("id,w", "NA,1", "1,2")
  cases <- list(
    # A name that both tables have, next to how missing keys match.
    list(c("m <- utils::read.csv('m.csv')", "n <- utils::read.csv('n.csv')",
           "j <- dplyr::left_join(m, n, by = 'id', na_matches = never)"),
         list(m.csv = m, n.csv = sub("w", "z", m)), list(m.csv = m, n.csv = m), "join_suffix", "join_unmatched"),
    # A result that is missing now and was not, next to which columns are groups.
    list(c("l <- utils::read.csv('l.csv')", "s <- rlang::inject(dplyr::summarise(l, t = sum(v), .by = !!key))"),
         list(l.csv = c("id,v", "1,10", "2,20")), list(l.csv = c("id,v", "1,10", "2,NA")), "summary_na", NULL)
  )
  for (case in cases) {
    first <- pl_run_cfg(values, case[[1L]], case[[2L]], TRUE)
    then <- pl_run_cfg(values, case[[1L]], case[[3L]], FALSE, first)
    expect_true(pl_flag(then, case[[4L]])$new)
    expect_identical(pl_compared(then), pl_says(new = case[[4L]], not_before = as.character(case[[5L]])))
  }
})

test_that("the report says of a value that was not in memory what it was wanted for, and no more", {
  skip_if_not_installed("readr")
  skip_if_no_page()
  # The reviewer's case, as it is read: the join is new, then it is gone, and
  # what is said of the write is said of the files.
  lines <- c("l <- utils::read.csv('l.csv')", "r <- utils::read.csv('r.csv')",
             "j <- suppressWarnings(dplyr::left_join(l, r, by = 'id'))", "readr::write_csv(j, out)")
  run <- function(right, baseline = NULL) {
    files <- list(l.csv = c("id,v", "1,10", "1,20", "2,30"), r.csv = right)
    pl_run_cfg(c(out = "out.csv"), lines, files, TRUE, baseline)
  }
  first <- run(c("id,w", "1,a", "2,b"))
  worse <- run(c("id,w", "1,a", "1,b", "2,c"), first)
  mended <- run(c("id,w", "1,a", "2,b"), worse)
  overview <- pl_text(pl_pages(worse)$overview)
  expect_match(overview, "left_join added 2 rows through repeated matches on id (3 in, 5 out) Joins new",
               fixed = TRUE)
  expect_match(overview, "Joins 1 join \u2715 1 high Keys", fixed = TRUE)
  expect_match(overview, "Files and outputs 3 read, 1 written nothing flagged in what was examined 1 step not checked in full",
               fixed = TRUE)
  expect_match(overview, "`j`: where write_csv() wrote the table", fixed = TRUE)
  expect_false(grepl("not checked before", overview, fixed = TRUE))
  overview <- pl_text(pl_pages(mended)$overview)
  expect_match(overview, "1 finding from the earlier run no longer appears \u2715 left_join added 2 rows", fixed = TRUE)
  expect_match(overview, "Joins 1 join \u2713 nothing flagged", fixed = TRUE)
  expect_false(grepl("could not be looked for", overview, fixed = TRUE))

  # A step given a value that was not read is not a table that was not followed:
  # another table that is there no more is gone, and one that was not is new.
  status <- function(audit, name) {
    Filter(function(t) identical(t$name, name), audit$drift$tables)[[1L]]$status
  }
  one <- c("l <- utils::read.csv('l.csv')", "k <- dplyr::filter(l, g != word)")
  two <- c(one, "z <- utils::read.csv('l.csv')")
  run <- function(lines, lazy, baseline = NULL) {
    pl_run_cfg(c(word = "q"), lines, list(l.csv = c("id,g", "1,a", "2,NA")), lazy, baseline)
  }
  expect_true(any(vapply(run(one, TRUE)$unchecked, function(u) identical(u$kind, "given"), logical(1L))))
  for (lazy in list(c(TRUE, TRUE), c(TRUE, FALSE), c(FALSE, TRUE))) {
    gone <- run(one, lazy[[2L]], run(two, lazy[[1L]]))
    expect_identical(status(gone, "z"), "gone")
    expect_identical(status(run(two, lazy[[2L]], run(one, lazy[[1L]])), "z"), "new")
    expect_length(gone$drift$unconfirmed, if (lazy[[2L]] && !lazy[[1L]]) 1L else 0L)
  }
})

test_that("a repair of names that was not read matters to the columns it may have renamed", {
  skip_if_not_installed("readr")
  run <- function(name, lazy, baseline = NULL) {
    files <- list(in.csv = c(paste0("id,", name), "1,12345678901234567", "2,5"))
    pl_run_cfg(c(fix = "universal"), "d <- readr::read_csv('in.csv', name_repair = fix, show_col_types = FALSE)",
               files, lazy, baseline)
  }
  given <- function(audit) Filter(function(u) identical(u$kind, "given"), audit$unchecked)
  # The file is read a second time without it, and the columns found by name.
  eager <- run("long", FALSE)
  lazy <- run("long", TRUE, eager)
  expect_true(all(vapply(list(eager, lazy), function(x) "big_int" %in% pl_codes(x), logical(1L))))
  expect_identical(pl_compared(lazy, but = "cfg"), pl_says())
  expect_length(given(lazy), 0L)
  # One that is not found there is on record, and is the only one.
  eager <- run("my long", FALSE)
  expect_identical(pl_flag(eager, "big_int")$columns, "my.long")
  lazy <- run("my long", TRUE, eager)
  expect_identical(pl_compared(lazy, but = "cfg"), pl_says(open = 1L))
  expect_identical(pl_compared(run("my long", FALSE, run("my long", TRUE)), but = "cfg"),
                   pl_says(not_before = "big_int"))
  expect_length(given(lazy), 1L)
  expect_identical(given(lazy)[[1L]]$unsaid[[1L]],
                   list(what = "name_repair", codes = c("leading_zeros", "big_int"), columns = "my.long"))
  # What was found in one column is no answer for the other.
  both <- list(in.csv = c("long,my long", "12345678901234567,12345678901234567", "5,5"))
  run <- function(lazy, baseline = NULL) {
    pl_run_cfg(c(fix = "universal"), "d <- readr::read_csv('in.csv', name_repair = fix, show_col_types = FALSE)",
               both, lazy, baseline)
  }
  back <- run(FALSE, run(TRUE))
  marked <- Filter(function(f) isTRUE(f$not_checked_before), back$flags)
  expect_identical(lapply(marked, function(f) unlist(f$columns)), list("my.long"))
  expect_identical(pl_compared(run(TRUE, run(FALSE)), but = "cfg"), pl_says(open = 1L))
})

test_that("what a step did with a table that could not be followed is left unsaid, all of it", {
  skip_if_not_installed("readr")
  run <- function(id, lazy, baseline = NULL) {
    pl_run(c(
      sprintf("note <- readr::read_csv(I('name\\nabc\\n'), col_types = 'c', lazy = %s)$name", lazy),
      "k <- data.frame(id = c(1, 2), w = 3:4)",
      sprintf("d <- structure(data.frame(id = c(%s)), note = note)", id),
      "j <- dplyr::inner_join(k, d, by = 'id')", "s <- dplyr::semi_join(k, d, by = 'id')",
      "n <- dplyr::bind_rows(k, d)"
    ), baseline = baseline)
  }
  says <- function(audit) pl_compared(audit, but = "d")
  # Repeated matches in the one join, and a row without one in each of them.
  expect_identical(says(run("1, 1", TRUE, run("1, 1", FALSE)))[c("gone", "open")], pl_says(open = 3L)[c("gone", "open")])
  back <- says(run("1, 1", FALSE, run("1, 1", TRUE)))
  expect_identical(back$new, character())
  expect_identical(back$not_before, c("bind_partial", "join_row_growth", "join_rows_lost", "join_rows_lost"))
  # That nothing was left of a table is read off the step and the first table it
  # was given, and is known.
  eager <- run("8, 9", FALSE)
  lazy <- run("8, 9", TRUE, eager)
  expect_identical(sum(pl_codes(lazy) == "empty_result"), 2L)
  expect_identical(says(lazy)[c("new", "gone", "open")], pl_says(open = 2L)[c("new", "gone", "open")])
  for (lazy in list(c(TRUE, TRUE), c(TRUE, FALSE), c(FALSE, TRUE))) {
    some <- run("1, 2", lazy[[1L]])
    none <- run("8, 9", lazy[[2L]], some)
    expect_identical(sum(says(none)$new == "empty_result"), 2L)
    expect_identical(says(run("1, 2", lazy[[2L]], run("8, 9", lazy[[1L]])))$gone, 2L)
  }
})

# Runs `made` after a table `d` that has an attribute read lazily, or not, and
# that cannot be followed when it was: `cols` gives its columns.
pl_run_beside <- function(cols, made, lazy, baseline = NULL) {
  pl_run(c(
    sprintf("note <- readr::read_csv(I('name\\nabc\\n'), col_types = 'c', lazy = %s)$name", lazy),
    "k <- data.frame(id = c(1, 2, 5), v = c(5, 6, 7))",
    sprintf("d <- structure(data.frame(%s), note = note)", cols), made
  ), baseline = baseline)
}

test_that("what was made of a table that could not be followed is not new, or gone, for that", {
  skip_if_not_installed("readr")
  cols <- "id = c(1, 2), v = c(3, NA)"
  # In a run that followed `d`, each of these is set against it. In one that did
  # not, it is set against another table, or enters the pipeline.
  cases <- list(
    base = list("e <- data.frame(id = d$id, v = ifelse(d$v > 1, NA, d$v))", "missing_rose", "all_missing"),
    empty = list("e <- data.frame(id = d$id, v = d$v)[0, ]", "empty_result", character()),
    first = list("e <- rbind(d[, c('id', 'v')], k[1, ])", character(), character()),
    loop = list("for (i in 1:2) e <- data.frame(id = d$id, v = d$v, one = 1)", character(), "constant"),
    # The table is made by a function the statement does not say more of.
    aside = list(c("e <- NULL", "make <- function() e <<- data.frame(id = d$id, v = d$v, one = 1)", "make()"),
                 character(), "constant"),
    verb = list("e <- dplyr::summarise(d, v = v[2], .by = id)", character(), character())
  )
  for (name in names(cases)) {
    made <- cases[[name]][[1L]]
    says <- function(audit) pl_compared(audit, but = "d")
    run <- function(lazy, baseline = NULL) pl_run_beside(cols, made, lazy, baseline)
    full <- run(FALSE)
    lazy <- run(TRUE)
    expect_length(c(full$notes, lazy$notes), 0L)
    only <- function(a, b) setdiff(pl_codes(a), pl_codes(b))
    expect_true(all(cases[[name]][[2L]] %in% only(full, lazy)), label = name)
    expect_true(all(cases[[name]][[3L]] %in% only(lazy, full)), label = name)
    for (audit in list(run(FALSE, lazy), run(TRUE, full))) {
      expect_identical(says(audit)[c("new", "gone")], pl_says()[c("new", "gone")], label = name)
    }
    # A run is the same as itself.
    expect_identical(says(run(TRUE, lazy)), pl_says(), label = name)
  }
  # What is set against a table that both runs followed is known.
  beside <- function(v, lazy, baseline = NULL) {
    pl_run_beside(sprintf("id = c(1, 2), v = c(3, %s)", v), "e <- dplyr::bind_rows(k, d)", lazy, baseline)
  }
  for (lazy in list(c(TRUE, TRUE), c(TRUE, FALSE), c(FALSE, TRUE))) {
    rose <- beside("NA", lazy[[2L]], beside("4", lazy[[1L]]))
    expect_true(isTRUE(pl_flag(rose, "missing_rose")$new))
  }
  # What a table that is there in both holds can have come with `d`, which none of the
  # two says anything of, and have been left out before.
  words <- function(word, lazy, baseline = NULL) {
    pl_run_beside("id = c(1, 2)", sprintf("e <- data.frame(id = d$id, txt = c('a', '%s'))", word), lazy, baseline)
  }
  for (lazy in list(c(TRUE, TRUE), c(TRUE, FALSE), c(FALSE, TRUE))) {
    first <- words("b", lazy[[1L]])
    then <- words("n/a", lazy[[2L]], first)
    expect_identical(pl_compared(then, but = "d"),
                     if (all(lazy)) pl_says(not_before = "na_words") else pl_says(new = "na_words"))
    back <- pl_compared(words("b", lazy[[2L]], then), but = "d")
    expect_identical(back, if (lazy[[2L]]) pl_says(open = 1L) else pl_says(gone = 1L))
    # A table that both have by its name is none of those that were not followed,
    # and what a step that was added does to it is new.
    steps <- c("n <- data.frame(id = 1:2, txt = c('a', 'b'))", "n <- dplyr::mutate(n, txt = replace(txt, id == 2, 'n/a'))")
    first <- pl_run_beside("id = c(1, 2)", steps[1L], lazy[[1L]])
    then <- pl_run_beside("id = c(1, 2)", steps, lazy[[2L]], first)
    expect_identical(pl_compared(then, but = "d")$new, "na_words")
  }
  # And of two runs that followed every table all of it is known, when one of
  # them has a table that the other has not.
  first <- pl_run("e <- data.frame(id = 1:3, v = c(1, 2, 3))")
  then <- pl_run(c("a <- data.frame(id = 1:2, v = c(1, 2))", "e <- dplyr::bind_rows(a, data.frame(id = 3L))"), baseline = first)
  expect_true(isTRUE(pl_flag(then, "missing_rose")$new))
})

test_that("what a statement may have made of a table that could not be followed is set against no other", {
  skip_if_not_installed("readr")
  # `d`, the one that could not be followed, or `k` has the missing value.
  run <- function(made, d, k, lazy, baseline = NULL) {
    pl_run_beside(sprintf("id = c(1, 2), v = c(3, %s)", d), c(sprintf("k$v[1] <- %s", k), made), lazy, baseline)
  }
  rose <- function(audit) {
    Filter(function(f) f$code == "missing_rose" && !startsWith(f$table, "k"), audit$flags)
  }
  for (made in c("e <- rbind(d[, c('id', 'v')], k)", "e <- rbind(d[, c('id', 'v')], k) |> dplyr::mutate(z = 1)",
                 "d <- rbind(d[, c('id', 'v')], k)")) {
    # The value was there before, in `d`.
    full <- run(made, "NA", "1", FALSE)
    lazy <- run(made, "NA", "1", TRUE)
    expect_length(c(rose(full), rose(lazy)), 0L)
    left <- lapply(Filter(function(u) identical(u$area, "missing") && identical(u$kind, "changes"), lazy$unchecked), `[[`, "columns")
    expect_identical(left, list("v"), label = made)
    given <- Filter(function(u) identical(u$kind, "given"), lazy$unchecked)
    expect_match(given[[1L]]$what, "as far as that depends on one of the tables it was given", fixed = TRUE, label = made)
    # Then it was not, and the earlier run is no reason to say nothing of it.
    then <- run(made, "4", "NA", FALSE, full)
    expect_true(isTRUE(rose(then)[[1L]]$new), label = made)
    then <- run(made, "4", "NA", FALSE, lazy)
    expect_true(isTRUE(rose(then)[[1L]]$not_checked_before), label = made)
  }
  # A table that is changed where it is is known, and so is what it is set
  # against. So is one whose name held a table that could not be followed.
  for (lazy in c(TRUE, FALSE)) {
    expect_true("missing_rose" %in% pl_codes(run("k$v[2:3] <- d$v", "NA", "1", lazy)))
    again <- run(c("d <- data.frame(id = 1:2, v = c(1, 2))", "e <- rbind(d, data.frame(id = 3, v = NA))"), "4", "1", lazy)
    expect_identical(vapply(rose(again), `[[`, "", "table"), "e")
  }
})

test_that("a table without a name that was followed is not known to be the one that was not", {
  skip_if_not_installed("readr")
  # Base R writes a copy of what it is given.
  path <- pl_script(c("utils::write.csv(x, file.path(to, 'x.csv'))", "utils::write.csv(y, file.path(to, 'y.csv'))"))
  to <- pl_dir()
  on.exit(unlink(c(path, to), recursive = TRUE), add = TRUE)
  run <- function(lazy, baseline = NULL) {
    e <- pl_env()
    e$to <- to
    note <- readr::read_csv(I("name\nabc\n"), col_types = "c", lazy = lazy)$name
    e$x <- structure(data.frame(id = 1:2, g = c("e", "E")), note = note)
    e$y <- data.frame(id = 1:2, g = c("p", "q"))
    suppressMessages(audit_pipeline(path, env = e, open = FALSE, quiet = TRUE, baseline = baseline))
  }
  full <- run(FALSE)
  expect_true("category_variants" %in% pl_codes(full))
  lazy <- run(TRUE, full)
  expect_length(lazy$notes, 0L)
  expect_identical(pl_compared(lazy), pl_says(open = 1L))
  expect_identical(pl_compared(run(FALSE, lazy)), pl_says(not_before = "category_variants"))
})

test_that("tables in a list of which nothing was taken may be any of those a run has", {
  # No list of R's own is in such a form, so every list is taken for one.
  run <- function(untold, baseline = NULL) {
    real <- tidyaudit:::.pl_plain_list
    testthat::with_mocked_bindings(
      pl_run(c("a <- data.frame(id = 1:2, v = c(1, 2))", "b <- data.frame(id = 3:4)", "l <- list(a, b)",
               "all <- dplyr::bind_rows(l)"), baseline = baseline),
      .pl_plain_list = function(x) !untold && real(x), .package = "tidyaudit"
    )
  }
  told <- run(FALSE)
  untold <- run(TRUE)
  expect_true(all(c("missing_rose", "bind_partial") %in% pl_codes(told)))
  expect_length(untold$unreadable, 0L)
  expect_true(tidyaudit:::.pl_adrift(untold))
  expect_false(tidyaudit:::.pl_adrift(told))
  given <- Filter(function(u) identical(u$kind, "given"), untold$unchecked)
  expect_match(given[[1L]]$what, "what bind_rows() did, as far as that depends on a list among its arguments", fixed = TRUE)
  for (audit in list(run(FALSE, untold), run(TRUE, told))) {
    expect_identical(pl_compared(audit)[c("new", "gone")], pl_says()[c("new", "gone")])
  }
})

# Runs `expr` with every table that has an attribute `held` taken for one that
# cannot be followed: an attribute of it is not in memory, or its class is not.
# What readr leaves unread of a class is in memory once a verb has asked for it.
# That need not be so of every package.
pl_held <- function(expr, class) {
  of_class <- tidyaudit:::.pl_class_in_memory
  of_table <- tidyaudit:::.pl_attributes_in_memory
  free <- function(x) is.null(attr(x, "held", exact = TRUE))
  testthat::with_mocked_bindings(
    expr,
    .pl_class_in_memory = function(x) (!class || free(x)) && of_class(x),
    .pl_attributes_in_memory = function(x) free(x) && of_table(x), .package = "tidyaudit"
  )
}

test_that("a table that could not be followed is one of those a bind was given", {
  run <- function(held, class, cols, made, baseline = NULL) {
    pl_held(pl_run(c(
      "x <- data.frame(id = 1:2, v = c(1, 2))", "k <- data.frame(id = 5:6, v = c(8, 9))",
      sprintf("y <- structure(data.frame(id = 3:4, %s), held = %s)", cols, if (held) "TRUE" else "NULL"), made
    ), baseline = baseline), class)
  }
  cases <- list("out <- dplyr::bind_rows(x, y)", c("l <- list(x, y)", "out <- dplyr::bind_rows(l)"),
                "out <- dplyr::bind_rows(dplyr::filter(k, v > 8), y)")
  for (made in cases) for (class in c(TRUE, FALSE)) {
    label <- paste(made[[length(made)]], if (class) "class" else "attribute")
    lazy <- run(TRUE, class, "v = 3:4", made)
    expect_length(lazy$notes, 0L)
    step <- pl_named(lazy, "out")
    expect_identical(step$diag[c("n_inputs", "unread")], list(n_inputs = 2L, unread = 1L), label = label)
    # The other one is known, and is what the graph draws.
    expect_length(step$parents, 1L)
    expect_identical(step$diag$rows, if (grepl("filter", label)) 1L else 2L, label = label)
    given <- Filter(function(u) identical(u$kind, "given"), lazy$unchecked)
    expect_match(given[[1L]]$what, "what bind_rows() did, as far as that depends on one of the tables it was given",
                 fixed = TRUE)
    # Its columns were not known, so that a column was not in every table is not new.
    full <- run(FALSE, class, "w = 3:4", made, lazy)
    expect_true("bind_partial" %in% pl_codes(full), label = label)
    expect_true(isTRUE(pl_flag(full, "bind_partial")$not_checked_before), label = label)
    expect_false(isTRUE(pl_flag(full, "bind_partial")$new), label = label)
  }
})

test_that("a table that was there before the audit is on record once a step was given it", {
  run <- function(lines, held, class, baseline = NULL) {
    e <- pl_env()
    e$k <- data.frame(id = 3:5)
    e$y <- structure(data.frame(id = 3:5, g = c("e", "E", "e")), held = if (held) TRUE)
    pl_held(pl_run(lines, env = e, baseline = baseline), class)
  }
  for (class in c(TRUE, FALSE)) {
    aside <- run(c("a <- dplyr::filter(k, id > 4)", "b <- dplyr::mutate(a, z = 1)"), TRUE, class)
    expect_length(aside$unreadable, 0L)
    expect_false(tidyaudit:::.pl_adrift(aside))
    given <- run(c("a <- dplyr::semi_join(k, y, by = 'id')", "b <- dplyr::mutate(a, z = 1)"), TRUE, class)
    expect_true(tidyaudit:::.pl_adrift(given))
    expect_true("y" %in% unlist(lapply(given$unreadable, `[[`, "name")))
    # And so is what a verb made of it, when that goes by no name.
    made <- "n <- nrow(dplyr::mutate(dplyr::filter(y, id > 3), z = 1))"
    lazy <- run(made, TRUE, class)
    expect_true(tidyaudit:::.pl_adrift(lazy))
    expect_identical(vapply(lazy$unreadable, `[[`, 1L, "ncol"), c(2L, 3L))
    full <- run(made, FALSE, class, lazy)
    expect_identical(pl_compared(full), pl_says(not_before = "category_variants"))
    expect_identical(pl_compared(run(made, TRUE, class, full)), pl_says(open = 1L))
  }
  # One that no step was given is none that a run knows of, whether or not it
  # could be followed.
  beside <- c("a <- dplyr::mutate(k, g = 'z')", "b <- rbind(replace(y[, c('id', 'g')], 'g', NA), a) |> dplyr::mutate(z = 1)")
  for (held in c(TRUE, FALSE)) {
    expect_true("missing_rose" %in% pl_codes(run(beside, held, class = FALSE)))
  }
})

test_that("what is not known of a step in one of two runs is not a difference between them", {
  skip_if_not_installed("readr")
  values <- c(p = "a.csv", q = "b.csv", key = "id", word = "zz")
  clean <- c("id,txt", "1,a", "2,b")
  words <- c("id,txt", "1,a", "2,n/a")
  files <- function(a = clean, b = clean) list(a.csv = a, b.csv = b, k.csv = c("id,w", "1,x", "1,y"))
  run <- function(lines, files, lazy, baseline = NULL) pl_run_cfg(values, lines, files, lazy, baseline)
  says <- function(lines, before, after, lazy) {
    # Read lazily in both runs, or in one of them.
    pl_compared(run(lines, after, lazy[[2L]], run(lines, before, lazy[[1L]])), but = "cfg")
  }
  either <- list(c(TRUE, TRUE), c(TRUE, FALSE), c(FALSE, TRUE))

  # Files read in a loop are told apart when their reader keeps the paths. Else a problem
  # that one turn had before and another has now is not known to be gone, or new.
  loop <- c("for (at in list(p, q)) {", "  d <- readr::read_csv(at, col_types = 'dc', lazy = FALSE)",
            "  d <- dplyr::filter(d, id > 0)", "}")
  by_base <- sub("readr::read_csv(at, col_types = 'dc', lazy = FALSE)", "utils::read.csv(at)", loop, fixed = TRUE)
  turned <- replace(values, c("p", "q"), c("b.csv", "a.csv"))
  for (lazy in either) {
    label <- paste(lazy, collapse = " then ")
    expect_identical(says(loop, files(b = words), files(b = words), lazy), pl_says(), label = label)
    expect_identical(says(loop, files(), files(b = words), lazy), pl_says(new = "na_words"), label = label)
    expect_identical(says(loop, files(a = words), files(), lazy), pl_says(gone = 1L), label = label)
    expect_identical(says(loop, files(a = words), files(b = words), lazy),
                     pl_says(new = "na_words", gone = 1L), label = label)
    all <- c("filter_none", "filter_none", "na_words", "types_guessed", "types_guessed")
    for (lines in list(loop, by_base)) {
      first <- run(lines, files(a = words), lazy[[1L]])
      now <- pl_run_cfg(turned, lines, files(a = words), lazy[[2L]], first)
      open <- if (identical(lines, loop)) pl_says() else pl_says(not_before = all, open = 1L)
      expect_identical(pl_compared(now, but = "cfg"), open, label = label)
    }
    # A table that has no name either is the same one in the same turn.
    more <- sub("q)", "q, 'k.csv')", loop, fixed = TRUE)
    expect_identical(says(more, files(a = words), files(a = words), lazy), pl_says(), label = label)
    expect_identical(says(more, files(a = words), files(b = words), lazy),
                     pl_says(new = "na_words", gone = 1L), label = label)
  }

  # One whose read stopped may have been any file.
  stops <- c("d <- tryCatch(readr::read_csv(p, col_types = 'dc', n_max = if (lazy) stop('no') else Inf),",
             "              error = function(e) NULL)")
  read <- run(c("lazy <- FALSE", stops), files(words), FALSE)
  expect_true("na_words" %in% pl_codes(read))
  stopped <- run(c("lazy <- TRUE", stops), files(words), TRUE, read)
  expect_identical(pl_compared(stopped, but = "cfg"), pl_says(open = 1L))
  expect_identical(pl_compared(run(c("lazy <- FALSE", stops), files(words), FALSE, stopped), but = "cfg"),
                   pl_says(not_before = "na_words"))

  # A step that was put before another one like it, of which one run shows a
  # value that the other does not.
  joined <- "invisible(suppressWarnings(rlang::inject(dplyr::left_join(%s, k, by = !!key))))"
  top <- c("k <- utils::read.csv('k.csv')", "a <- utils::read.csv('a.csv')", "b <- utils::read.csv('b.csv')[1, ]")
  one <- c(top, sprintf(joined, "a"))
  two <- c(top, sprintf(joined, "b"), sprintf(joined, "a"))
  before <- run(one, files(), FALSE)
  expect_true(all(c("join_row_growth", "join_unmatched") %in% pl_codes(before)))
  expect_identical(pl_compared(run(two, files(), TRUE, before), but = "cfg"), pl_says(open = 2L))
  # A table by another name is not known to be the same one.
  named <- "%s <- rlang::inject(dplyr::filter(a, txt != !!word))"
  other <- run(c(top[[2L]], sprintf(named, "east")), files(words), TRUE,
               run(c(top[[2L]], sprintf(named, "west")), files(words), FALSE))
  expect_identical(pl_compared(other, but = "cfg"), pl_says())
  # Neither is one in which the step itself makes the problem.
  values[["word"]] <- "n/a"
  named <- "%s <- rlang::inject(dplyr::mutate(a, txt = replace(txt, id == 2, !!word)))"
  other <- run(c(top[[2L]], sprintf(named, "east")), files(), TRUE,
               run(c(top[[2L]], sprintf(named, "west")), files(), FALSE))
  expect_identical(pl_compared(other, but = "cfg"), pl_says(not_before = "na_words", open = 1L))
})

test_that("a table that has another name may be the same one when a path was not read", {
  skip_if_not_installed("readr")
  values <- c(p = "a.csv", q = "b.csv")
  clean <- c("id,txt", "1,a", "2,b")
  words <- c("id,txt", "1,a", "2,n/a")
  files <- function(a = clean, b = clean) list(a.csv = a, b.csv = b)
  read <- function(...) sprintf("%s <- utils::read.csv(%s)", names(c(...)), c(...))
  says <- function(one, two, before, after, lazy) {
    first <- pl_run_cfg(values, one, before, lazy[[1L]])
    pl_compared(pl_run_cfg(values, two, after, lazy[[2L]], first), but = "cfg")
  }
  guessed <- function(n) rep("types_guessed", n)
  for (lazy in list(c(TRUE, TRUE), c(TRUE, FALSE), c(FALSE, TRUE), c(FALSE, FALSE))) {
    label <- paste(lazy, collapse = " then ")
    known <- !any(lazy)
    # The same file, with the same problem. It is only known to be when the path was read.
    same <- if (known) pl_says() else pl_says(not_before = c("na_words", guessed(1L)), open = 1L)
    expect_identical(says(read(old = "p"), read(now = "p"), files(words), files(words), lazy), same, label = label)
    # So it is of what is made of the table.
    more <- function(name) c(read(c(p = "p")), sprintf("%s <- dplyr::mutate(p, txt = paste0(txt, ''))", name))
    expect_identical(says(more("old"), more("now"), files(words), files(words), lazy)[c("new", "gone")],
                     pl_says()[c("new", "gone")], label = label)
    # Two that were given other names and another order.
    same <- if (known) pl_says() else pl_says(not_before = c("na_words", guessed(2L)), open = 1L)
    expect_identical(says(read(one = "p", two = "q"), read(three = "q", four = "p"), files(words), files(words), lazy),
                     same, label = label)
    # A problem that no table had is new, whichever of them this one was, and one that no table has is gone.
    fresh <- says(read(old = "p"), read(now = "p"), files(), files(words), lazy)
    expect_identical(fresh$new, "na_words", label = label)
    expect_identical(says(read(old = "p"), read(now = "p"), files(words), files(), lazy)$gone, 1L, label = label)
    # A table that kept its name is known by it. One that is read from the same file since may be of
    # one that had it before, as far as is known.
    kept <- says(read(a = "p", b = "q"), read(a = "p", b = "q", more = "'a.csv'"), files(words), files(words), lazy)
    expect_identical(kept$new, c(if (known) "na_words", guessed(1L)), label = label)
    expect_identical("na_words" %in% kept$not_before, !known, label = label)
    expect_identical(kept[c("gone", "open")], pl_says()[c("gone", "open")], label = label)
    # And one that both runs have is not the one that one of them has alone.
    some <- function(name, from) sprintf("%s <- dplyr::filter(p, id > %d)", name, from)
    fewer <- says(c(read(p = "p"), some("one", 5L), some("both", 1L)), c(read(p = "p"), some("both", 6L)),
                  files(), files(), lazy)
    expect_identical(fewer[c("new", "gone")], list(new = "empty_result", gone = 1L), label = label)
    # Nor is a table the one that another verb made: each of them brought in what it has.
    made <- says(c(read(one = "p"), "two <- dplyr::bind_rows(one, data.frame(id = 9L, txt = 'n/a'))"),
                 c(read(three = "p"), "four <- dplyr::mutate(three, txt = replace(txt, id == 2, 'n/a'))"),
                 files(), files(), lazy)
    expect_identical(made[c("new", "gone")], list(new = "na_words", gone = 1L), label = label)
  }
})

test_that("missing values that appeared are told of the columns that both runs looked at", {
  skip_if_not_installed("readr")
  # What the second table lacks, or has missing, appears as missing below. The
  # column `txt` is never read when it was read lazily: that some are missing
  # below is then known, and not whether they were missing before. Where none
  # are, none have appeared.
  added <- c(v = "id = 4, txt = 'd'", "id,v" = "id = NA_real_, txt = 'd'",
             "txt,v" = "id = 4", "id,txt,v" = "id = NA_real_")
  run <- function(which, lazy, baseline = NULL) {
    pl_run(c(
      "d <- data.frame(id = c(1, 2, 3), v = c(5, 6, 7))",
      sprintf("d$txt <- readr::read_csv(I('t\\na\\nb\\nc\\n'), col_types = 'c', lazy = %s)$t", lazy),
      sprintf("out <- dplyr::bind_rows(d, data.frame(%s))", added[[which]])
    ), baseline = baseline)
  }
  said <- function(audit) {
    f <- pl_flag(audit, "missing_rose")
    paste(paste(sort(unlist(f$columns)), collapse = ","),
          if (isTRUE(f$new)) "new" else if (isTRUE(f$not_checked_before)) "not before" else "same")
  }
  cases <- list(
    # The first run read `txt` lazily, or the second, or both did.
    list(c("v", "v"), "v same", "v same", "v same"),
    list(c("v", "id,v"), "id,v new", "id,v new", "id,v new"),
    list(c("v", "txt,v"), "txt,v new", "v same", "v same"),
    list(c("v", "id,txt,v"), "id,txt,v new", "id,v new", "id,v new"),
    list(c("txt,v", "v"), "v same", "v new", "v same"),
    list(c("txt,v", "id,txt,v"), "id,txt,v new", "id,v new", "id,v new"),
    list(c("id,v", "v"), "v new", "v new", "v new"),
    list(c("id,txt,v", "id,v"), "id,v same", "id,v new", "id,v same"),
    list(c("txt,v", "txt,v"), "txt,v not before", "v same", "v same")
  )
  for (case in cases) {
    label <- paste(case[[1L]], collapse = " then ")
    from <- case[[1L]][[1L]]
    to <- case[[1L]][[2L]]
    expect_identical(said(run(to, FALSE, run(from, TRUE))), case[[2L]], label = label)
    expect_identical(said(run(to, TRUE, run(from, FALSE))), case[[3L]], label = label)
    expect_identical(said(run(to, TRUE, run(from, TRUE))), case[[4L]], label = label)
  }
  # The record of what was not looked at says the same.
  left <- function(which) {
    unlist(lapply(run(which, TRUE)$unchecked, function(u) if (identical(u$kind, "changes")) u$columns))
  }
  expect_null(left("v"))
  expect_identical(left("txt,v"), "txt")
})

test_that("a flag that was not in memory is wanted for what it decides, and for no more", {
  files <- function(same = FALSE) {
    list(l.csv = c("id,g,v,w", "1,a,10,NA", "1,b,NA,3", "2,b,30,4"),
         r.csv = if (same) c("id,z", "1,1", "2,2") else c("id,z", "1,1", "1,2", "3,3"))
  }
  top <- c("keep <- structure(TRUE, held = 'x')", "l <- utils::read.csv('l.csv')", "r <- utils::read.csv('r.csv')")
  run <- function(step, held, baseline = NULL, files) {
    pl_holding(pl_run_on(files, c(top, step), baseline = baseline), held)
  }
  # What a run says that could read the flag, and what one that could not leaves
  # unsaid.
  merged <- "j <- merge(l, r, by = 'id', all.x = keep)"
  sums <- "s <- rlang::inject(dplyr::summarise(l, t = sum(v, na.rm = !!keep), m = max(w, na.rm = TRUE), .by = id))"
  cases <- list(
    list(merged, files(), c("join_many_to_many", "join_unmatched"), open = 2L, records = 1L),
    list(merged, files(same = TRUE), character(), open = 0L, records = 0L),
    list("u <- dplyr::distinct(l, id, .keep_all = keep)", files(), "distinct_arbitrary", open = 1L, records = 1L),
    # Of rows that were sorted first it decides nothing.
    list("u <- dplyr::distinct(dplyr::arrange(l, id), id, .keep_all = keep)", files(), "distinct",
         open = 0L, records = 0L),
    list(sums, files(), "na_rm", open = 0L, records = 1L)
  )
  for (case in cases) {
    told <- run(case[[1L]], FALSE, files = case[[2L]])
    untold <- run(case[[1L]], TRUE, told, files = case[[2L]])
    expect_length(untold$notes, 0L)
    codes <- setdiff(pl_codes(told), "types_guessed")
    expect_setequal(codes, case[[3L]])
    expect_identical(pl_compared(untold), pl_says(open = case$open), label = case[[1L]])
    given <- Filter(function(u) identical(u$kind, "given"), untold$unchecked)
    expect_length(given, case$records)
    back <- pl_compared(run(case[[1L]], FALSE, run(case[[1L]], TRUE, files = case[[2L]]), files = case[[2L]]))
    expect_identical(back$new, character(), label = case[[1L]])
    expect_identical(back$gone, 0L)
  }
  # A sum over a column that has no missing values skipped none, and is known to.
  whole <- list(l.csv = c("id,g,v,w", "1,a,10,1", "2,b,30,4"), r.csv = files()$r.csv)
  now <- run(sums, FALSE, run(sums, TRUE, files = whole), files = files())
  expect_identical(pl_compared(now), pl_says(new = c("na_rm", "na_rm")))

  # And next to one that did, what was skipped in the other column is new.
  half <- list(l.csv = c("id,g,v,w", "1,a,10,1", "1,b,NA,3", "2,b,30,4"), r.csv = files()$r.csv)
  now <- run(sums, FALSE, run(sums, TRUE, files = half), files = files())
  expect_identical(pl_compared(now), pl_says(new = "na_rm", not_before = "na_rm"))
  expect_identical(unlist(Filter(function(f) isTRUE(f$new), now$flags)[[1L]]$columns), "w")

  # Of a summary it is the column it was told of, and not the other one.
  na_rm <- function(held) Filter(function(f) f$code == "na_rm", run(sums, held, files = files())$flags)
  expect_setequal(unlist(lapply(na_rm(FALSE), `[[`, "columns")), c("v", "w"))
  expect_setequal(unlist(lapply(na_rm(TRUE), `[[`, "columns")), "w")
  given <- Filter(function(u) identical(u$kind, "given"), run(sums, TRUE, files = files())$unchecked)
  expect_identical(given[[1L]]$unsaid, list(list(what = "a value placed in the call", codes = "na_rm", columns = "v")))
})

test_that("a record says of all the values that were not in memory that they were not", {
  skip_if_not_installed("readr")
  audit <- pl_run_cfg(c(a = "x", b = "y"), c("l <- utils::read.csv('l.csv')", "k <- dplyr::filter(l, g != a, h != b)"),
                      list(l.csv = c("g,h", "x,NA", "NA,y", "z,z")), TRUE)
  given <- Filter(function(u) identical(u$kind, "given"), audit$unchecked)
  expect_length(given, 1L)
  expect_identical(given[[1L]]$what, "what filter() did, as far as that depends on `a`, `b`")
  expect_identical(given[[1L]]$why, "`a`, `b` were not in memory when the audit looked")
})

test_that("which rows merge() keeps, when that was not read, leaves unsaid what it could have come to", {
  # For each way the keys can match, what is left unsaid is all that a run says
  # under one or the other of the values that were not read.
  left <- list(once = c("id,v", "1,1", "2,2", "5,5"), twice = c("id,v", "1,1", "1,2", "2,3", "5,5"))
  right <- list(once = c("id,w", "1,1", "2,2"), twice = c("id,w", "1,1", "1,2", "2,3"),
                never = c("id,w", "7,1", "8,2"))
  rests <- c("join_many_to_many", "join_row_growth", "join_unmatched", "join_rows_lost")
  run <- function(l, r, x, y, held) {
    keep <- function(value) if (is.na(value)) "structure(TRUE, held = 'x')" else value
    lines <- c(sprintf("keep_x <- %s", keep(x)), sprintf("keep_y <- %s", keep(y)),
               "l <- utils::read.csv('l.csv')", "r <- utils::read.csv('r.csv')",
               "j <- merge(l, r, by = 'id', all.x = keep_x, all.y = keep_y)")
    pl_holding(pl_run_on(list(l.csv = left[[l]], r.csv = right[[r]]), lines), held)
  }
  told <- list()
  flags <- c(TRUE, FALSE)
  for (l in names(left)) for (r in names(right)) {
    for (x in flags) for (y in flags) {
      told[[paste(l, r, x, y)]] <- intersect(rests, pl_codes(run(l, r, x, y, FALSE)))
    }
    for (x in c(flags, NA)) for (y in c(flags, NA)) {
      if (!anyNA(c(x, y))) next
      untold <- run(l, r, x, y, TRUE)
      label <- paste(l, r, x, y)
      either <- function(flag) if (is.na(flag)) flags else flag
      ways <- outer(either(x), either(y), function(a, b) paste(l, r, a, b))
      given <- Filter(function(u) identical(u$kind, "given"), untold$unchecked)
      unsaid <- unlist(lapply(given, function(u) lapply(u$unsaid, `[[`, "codes")))
      expect_setequal(as.character(unsaid), as.character(unique(unlist(told[ways]))))
      expect_false(any(rests %in% pl_codes(untold)), label = label)
    }
  }
  # Each of them was found somewhere, or there is nothing to compare.
  expect_setequal(unique(unlist(told)), rests)
})

test_that("a join that was declared by a value that was not in memory is one that was declared", {
  skip_if_not_installed("readr")
  files <- list(l.csv = c("id,v", "1,10", "1,20", "2,30"), r.csv = c("id,w", "1,1", "1,2", "2,3"))
  lines <- c("l <- utils::read.csv('l.csv')", "r <- utils::read.csv('r.csv')",
             "j <- dplyr::left_join(l, r, by = 'id', relationship = kind)")
  run <- function(lazy, baseline = NULL) pl_run_cfg(c(kind = "many-to-many"), lines, files, lazy, baseline)
  eager <- run(FALSE)
  lazy <- run(TRUE, eager)
  for (audit in list(eager, lazy, run(FALSE, lazy))) {
    expect_identical(pl_flag(audit, "join_many_to_many")$severity, "info")
    expect_identical(pl_compared(audit), pl_says())
    expect_length(Filter(function(u) identical(u$kind, "given"), audit$unchecked), 0L)
  }
})

test_that("whether a write added to its file is not guessed", {
  skip_if_not_installed("readr")
  skip_if_no_page()
  run <- function(lines, unread, baseline = NULL) {
    lines <- c("x <- data.frame(id = 1:3)", "more <- structure(TRUE, held = 'x')", lines)
    pl_holding(pl_run_on(list(in.csv = c("id", "1")), lines, baseline = baseline), unread)
  }
  twice <- c("readr::write_csv(x, 'out.csv')", "readr::write_csv(x, 'out.csv', append = more)",
             "back <- utils::read.csv('out.csv')")
  told <- run(twice, FALSE)
  expect_false("written_twice" %in% pl_codes(told))
  untold <- run(twice, TRUE)
  expect_length(untold$notes, 0L)
  expect_false("written_twice" %in% pl_codes(untold))
  on_record <- Filter(function(u) identical(u$kind, "given"), untold$unchecked)
  expect_length(on_record, 1L)
  expect_match(on_record[[1L]]$what, "whether write_csv() replaced what its file held", fixed = TRUE)
  # Set against a run that replaced the file, the second write is not cleared.
  replaced <- run(sub(", append = more", "", twice, fixed = TRUE), FALSE)
  expect_true("written_twice" %in% pl_codes(replaced))
  after <- run(twice, TRUE, replaced)
  expect_length(after$drift$resolved, 0L)
  expect_length(after$drift$unconfirmed, 1L)
  # Which file it was is known: one that is an input no more is written over no more.
  first <- run(c("d <- utils::read.csv('in.csv')", "readr::write_csv(x, 'in.csv')"), FALSE)
  expect_true("raw_overwritten" %in% pl_codes(first))
  after <- run(c("d <- utils::read.csv('in.csv')", twice[1:2]), TRUE, first)
  expect_length(Filter(function(u) identical(u$kind, "given"), after$unchecked), 1L)
  expect_identical(pl_compared(after), pl_says(gone = 1L))

  # Over an input it is said that it was written to, and not what became of it.
  over <- c("d <- utils::read.csv('in.csv')", "readr::write_csv(x, 'in.csv', append = more)")
  expect_match(pl_flag(run(over, FALSE), "raw_overwritten")$title, "added rows to", fixed = TRUE)
  flag <- pl_flag(run(over, TRUE), "raw_overwritten")
  expect_match(flag$title, "write_csv() wrote to `in.csv`", fixed = TRUE)
  expect_match(flag$detail, "no longer holds what was read from it", fixed = TRUE)
  expect_length(Filter(function(u) identical(u$kind, "given"), run(over, TRUE)$unchecked), 0L)
})

test_that("a finding about hundreds of columns is compared like any other", {
  skip_if_not_installed("tidyr")
  # Their names together are longer than any name R can give a variable.
  lines <- function(ids) c(
    "d <- as.data.frame(matrix(1, 3, 600))", "names(d) <- paste0(strrep('m', 30), seq_along(d))",
    "d$id <- 1:3", sprintf("e <- tidyr::complete(d, id = 1:%d)", ids)
  )
  before <- pl_run(lines(3L))
  after <- pl_run(lines(5L), baseline = before)
  expect_length(after$notes, 0L)
  expect_length(pl_flag(after, "missing_rose")$columns, 600L)
  expect_true(isTRUE(pl_flag(after, "missing_rose")$new))
  same <- pl_run(lines(5L), baseline = after)
  expect_length(same$notes, 0L)
  expect_false(isTRUE(pl_flag(same, "missing_rose")$new))
  key <- tidyaudit:::.pl_env_key
  expect_identical(key(c("n1", "n2"), "code"), c("n1\rcode", "n2\rcode"))
  long <- key(c("n1", "n2"), strrep("x", 20000L))
  expect_true(all(nchar(long) < 100L))
  expect_false(identical(long[[1L]], long[[2L]]))
})

test_that("the steps of two runs are paired by what they make and do, then by file and order", {
  # A step: the table it makes, or in brackets the one it leads to, its verb,
  # its call, and the file the data comes from.
  steps <- function(...) {
    x <- do.call(rbind, list(...))
    named <- !startsWith(x[, 1L], "(")
    table <- gsub("[()]", "", x[, 1L])
    # What the verb is told, but for the table it is given: in a pipe the one
    # the step before it made, which it does not name.
    does <- sub("^[a-z_]+[(][a-z]?(, )?", "(", x[, 3L])
    given <- sub("^[a-z_]+[(]([a-z]?).*", "\\1", x[, 3L])
    up <- vapply(seq_along(given), function(i) {
      made <- if (nzchar(given[[i]])) which(named & table == given[[i]]) else i - 1L
      made <- made[made < i]
      if (length(made)) max(made) else NA_integer_
    }, integer(1L))
    list(steps = list(
      id = paste0("n", seq_len(nrow(x))), op = x[, 2L], call = x[, 3L], named = named,
      title = ifelse(named, table, paste0(x[, 2L], ifelse(nzchar(table), paste(" \u2192", table), ""))),
      file = x[, 4L], does = ifelse(does == "()", "", does), table = table,
      reads = x[, 2L] %in% c("read_csv", "vroom"), up = up,
      open = rep("<unread>" %in% x[, 4L], nrow(x))
    ))
  }
  pairs <- function(now, then) unname(tidyaudit:::.pl_line_up(now, then))
  read <- c("d", "read_csv", "read_csv(p)", "p.csv")
  sort_it <- c("d", "arrange", "arrange(d, g)", "p.csv")
  keep <- c("k", "filter", "filter(d, v > 1)", "p.csv")
  # A step added in the middle leaves the others where they were.
  expect_identical(pairs(steps(read, sort_it, keep), steps(read, keep)), c("n1", NA, "n2"))
  expect_identical(pairs(steps(read, keep), steps(read, sort_it, keep)), c("n1", "n3"))
  # An edited call, a table that took another name, or is made from one that
  # did, and another verb.
  for (edit in list(list(3L, "filter(d, v > 2)"), list(1L, "kept"), list(3L, "filter(a, v > 1)"),
                    list(2:3, c("subset", "subset(d, v > 1)")))) {
    edited <- replace(keep, edit[[1L]], edit[[2L]])
    expect_identical(pairs(steps(read, sort_it, edited), steps(read, sort_it, keep)), c("n1", "n2", "n3"))
  }
  # A table by another name, from another file, is another table.
  expect_identical(pairs(steps(read, c("o", "read_csv", "read_csv(q)", "q.csv"), c("kept", "filter", "filter(o, v > 1)", "q.csv")),
                         steps(read, keep)), c("n1", NA, NA))
  # One that made no table of its own in one of the runs, or was made in a pipe.
  expect_identical(pairs(steps(read, replace(keep, 1L, "()")), steps(read, keep)), c("n1", "n2"))
  expect_identical(pairs(steps(replace(read, 1L, "(k)"), keep), steps(read, keep)), c("n1", "n2"))
  # The same instruction to another verb, in a pipe.
  expect_identical(pairs(steps(read, c("(e)", "subset", "subset(d, v > 1)", "p.csv"), c("e", "count", "count(d, g)", "p.csv")),
                         steps(read, keep, c("e", "tally", "tally(k)", "p.csv"))), c("n1", "n2", "n3"))
  # Another function for the same file, whatever else reads one.
  vroom <- c("d", "vroom", "vroom(p)", "p.csv")
  other <- c("d", "read_csv", "read_csv(q)", "q.csv")
  expect_identical(pairs(steps(other, vroom, keep), steps(read, other, keep)), c("n2", "n1", "n3"))
  # A file that is read into two tables, and one whose path one of the runs did not read.
  into <- function(name, op, file) c(name, op, paste0(op, "(x)"), file)
  expect_identical(pairs(steps(into("e", "vroom", "p.csv"), into("d", "vroom", "p.csv")),
                         steps(into("d", "read_csv", "p.csv"), into("e", "read_csv", "p.csv"))), c("n2", "n1"))
  unread <- "<unread>"
  expect_identical(pairs(steps(into("d", "vroom", unread)),
                         steps(into("d", "read_csv", "p.csv"), into("e", "read_csv", unread))), "n1")
  expect_identical(pairs(steps(into("d", "vroom", "p.csv"), into("e", "vroom", unread)),
                         steps(into("d", "read_csv", unread))), c("n1", NA))
  # The turns of a loop: by their files, and by their order where the files
  # are others altogether.
  turn <- function(file, last = FALSE, op = "read_csv") {
    c(if (last) "d" else "()", op, paste0(op, "(f)"), file)
  }
  expect_identical(pairs(steps(turn("b"), turn("c"), turn("d", TRUE)), steps(turn("a"), turn("b"), turn("c", TRUE))),
                   c("n2", "n3", "n1"))
  expect_identical(pairs(steps(turn("x"), turn("y", TRUE)), steps(turn("a"), turn("b", TRUE))), c("n1", "n2"))
  expect_identical(pairs(steps(turn("b", op = "vroom"), turn("a", TRUE, "vroom")), steps(turn("a"), turn("b", TRUE))),
                   c("n2", "n1"))
  # Tables made of one file by steps of which only the first differs, in a
  # pipe or not: a step goes with the table it is given.
  group <- function(name, piped = FALSE) {
    list(c(if (piped) paste0("(", name, ")") else name, "filter", sprintf("filter(d, r == '%s')", name), "p.csv"),
         c(name, "arrange", if (piped) "arrange(, g)" else sprintf("arrange(%s, g)", name), "p.csv"))
  }
  groups <- function(...) do.call(steps, c(list(read), ...))
  expect_identical(pairs(groups(group("n", TRUE), group("e", TRUE), group("s", TRUE)), groups(group("n"), group("s"))),
                   c("n1", "n2", "n3", NA, NA, "n4", "n5"))
  expect_identical(pairs(groups(group("s"), group("n", TRUE)), groups(group("n"), group("s"))),
                   c("n1", "n4", "n5", "n2", "n3"))
  # What it is told says which of two steps it is when the one before it is new.
  expect_identical(pairs(steps(read, c("()", "mutate", "mutate(d, y = 2)", "p.csv"), c("d", "filter", "filter(, w > 1)", "p.csv")),
                         steps(read, c("d", "filter", "filter(d, v > 1)", "p.csv"), c("d", "filter", "filter(d, w > 1)", "p.csv"))),
                   c("n1", NA, "n3"))
  # An edited call, or verb, in a loop to which a file was added.
  loop <- function(files, op, call) {
    do.call(steps, unlist(lapply(files, function(f) {
      list(c("d", "read_csv", "read_csv(f)", f), c("d", op, call, f))
    }), recursive = FALSE))
  }
  earlier <- loop(c("a", "b"), "filter", "filter(d, v > 1)")
  expect_identical(pairs(loop(c("x", "a", "b"), "filter", "filter(d, v > 2)"), earlier),
                   c(NA, NA, "n1", "n2", "n3", "n4"))
  expect_identical(pairs(loop(c("x", "a", "b"), "slice", "slice(d, 1)"), earlier),
                   c(NA, NA, "n1", "n2", "n3", "n4"))
  # Another file, a step added, and another call; and data of no file, given to
  # another verb.
  expect_identical(pairs(steps(c("d", "read_csv", "read_csv(q)", "q.csv"), c("d", "mutate", "mutate(d, y = 2)", "q.csv"),
                               c("d", "filter", "filter(d, v > 2)", "q.csv")),
                         steps(read, c("d", "filter", "filter(d, v > 1)", "p.csv"))), c("n1", NA, "n2"))
  made <- c("d", "tibble", "tibble(v)", "")
  expect_identical(pairs(steps(made, c("k", "anti_join", "anti_join(d, a)", "")),
                         steps(made, c("k", "semi_join", "semi_join(d, b)", ""))), c("n1", "n2"))
  # A table stands for itself when it took another number of steps to make it.
  for (file in c("p.csv", "")) {
    of <- list(replace(read, 4L, file), c("(k)", "mutate", "mutate(d, y = 2)", file),
               c("(k)", "distinct", "distinct()", file), c("k", "arrange", "arrange(, g)", file),
               c("(k)", "slice", "slice(d, 1)", file), c("k", "bind_rows", "bind_rows(, d)", file))
    expect_identical(pairs(do.call(steps, of[c(1L, 5:6)]), do.call(steps, of[1:4])), c("n1", "n2", "n4"))
    expect_identical(pairs(do.call(steps, of[1:4]), do.call(steps, of[c(1L, 5:6)])), c("n1", "n2", NA, "n3"))
  }
  # A value that is not shown is any value, and first of all the one that is
  # not shown in the other run either.
  joined <- function(table, by) c("()", "left_join", sprintf("left_join(%s, k, by = %s)", table, by), "p.csv")
  hidden <- "`<value>`"
  expect_identical(pairs(steps(read, joined("a", hidden), joined("b", hidden)), steps(read, joined("b", "'id'"))),
                   c("n1", NA, "n2"))
  expect_identical(pairs(steps(read, joined("b", "c('id', 'g')")), steps(read, joined("a", hidden), joined("b", hidden))),
                   c("n1", "n3"))
  expect_identical(pairs(steps(read, joined("a", hidden)), steps(read, joined("a", "'id'"), joined("a", hidden))),
                   c("n1", "n3"))
  # Such a step goes with the table it is given too, when all the names are new.
  ends <- function(one, two, by) {
    steps(read, c(one[[1L]], "filter", "filter(d, r == 'n')", "p.csv"), c(one[[2L]], "left_join", sprintf("left_join(%s, z, by = %s)", one[[1L]], by), "p.csv"),
          c(two[[1L]], "filter", "filter(d, r == 's')", "p.csv"), c(two[[2L]], "left_join", sprintf("left_join(%s, z, by = %s)", two[[1L]], by), "p.csv"))
  }
  earlier <- steps(read, c("e", "filter", "filter(d, r == 's')", "p.csv"), c("f", "left_join", "left_join(e, z, by = 'id')", "p.csv"),
                   c("g", "filter", "filter(d, r == 'n')", "p.csv"), c("h", "left_join", "left_join(g, z, by = 'id')", "p.csv"))
  expect_identical(pairs(ends(c("k", "l"), c("m", "o"), hidden), earlier), c("n1", "n4", "n5", "n2", "n3"))
  # What is told of the others stands: two values that are shown, and differ, are
  # an edit, and the table comes first.
  now <- steps(read, joined("a", hidden), c("(p)", "filter", "filter(d, v > 5)", "p.csv"), c("q", "filter", "filter(d, v > 3, w > 1)", "p.csv"))
  then <- steps(read, joined("a", hidden), c("q", "filter", "filter(d, v > 3)", "p.csv"), c("p", "filter", "filter(d, v > 6)", "p.csv"))
  expect_identical(pairs(now, then), c("n1", "n2", "n4", "n3"))
  # By its verb and the file when nothing else is what it was.
  expect_identical(pairs(steps(read, c("kept", "filter", "filter(d, v > 2)", "p.csv")), steps(read, keep)),
                   c("n1", "n2"))
  # Nothing to pair.
  none <- list(steps = lapply(steps(read)$steps, `[`, 0L))
  expect_identical(pairs(steps(read), none), NA_character_)
  expect_length(pairs(none, steps(read)), 0L)
})

test_that("a step is known by what it does, whatever its verb and its tables are called", {
  known_by <- function(..., table = "d") {
    made <- sprintf("%s <- data.frame(id = 1:4, v = c(2, 1, 4, 3))", table)
    steps <- tidyaudit:::.pl_steps(pl_run(c(made, ...)), character(), integer())
    lapply(steps[c("op", "does")], `[`, -1L)
  }
  expect_identical(known_by("e <- transform(d, w = v + 1)"), known_by("x <- dplyr::mutate(d, w = v + 1)"))
  expect_identical(known_by("e <- subset(d, v > 1)"), known_by("x <- dplyr::filter(d, v > 1)"))
  # Base R names the table it works on.
  expect_identical(known_by("e <- d[order(d$v), ]"), known_by("x <- tab[order(tab$v), ]", table = "tab"))
  expect_false(identical(known_by("e <- d[order(d$v), ]"), known_by("e <- d[order(d$id), ]")))
})
