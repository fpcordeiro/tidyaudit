# -- Tables that are changed where they are -----------------------------------
#
# data.table changes a table in place, the vector of its names included, so
# whatever holds that vector has the new names from then on. A table that
# filter() made from a data.table holds it as well: in plain R it is renamed
# along, or left with more or fewer names than it has columns.

test_that("a column added to a data.table in place is a step, and changes none before it", {
  skip_if_not_installed("data.table")
  audit <- pl_run(c(
    "d <- data.table::data.table(id = 1:6, v = c(1, NA, 3, 4, 5, 6))",
    "e <- dplyr::filter(d, id > 1)",
    "d[, w := v * 2]",
    "k <- dplyr::filter(d, w > 4)"
  ))
  expect_length(audit$notes, 0L)
  before <- pl_named(audit, "d", 1L)
  expect_identical(before$col_names, c("id", "v"))
  # `e` has the columns it had, whatever else its names now say.
  expect_identical(pl_named(audit, "e")$version, 1L)
  expect_identical(pl_named(audit, "e")$col_names, c("id", "v"))
  after <- pl_named(audit, "d", 2L)
  expect_identical(after$class, "modify")
  expect_identical(after$parents, before$id)
  expect_identical(after$changes$added, "w")
  k <- pl_named(audit, "k")
  expect_identical(k$op, "filter")
  expect_identical(k$parents, after$id)
  expect_identical(k$diag$na_dropped, 1L)
})

test_that("a column renamed in a data.table in place had its old name in the steps before", {
  skip_if_not_installed("data.table")
  audit <- pl_run(c(
    "d <- data.table::data.table(id = 1:6, v = c(1, NA, 3, 4, 5, 6))",
    "e <- dplyr::filter(d, id > 1)",
    "data.table::setnames(d, 'v', 'amount')",
    "k <- dplyr::filter(d, amount > 4)"
  ))
  expect_length(audit$notes, 0L)
  for (name in c("d", "e")) {
    before <- pl_named(audit, name, 1L)
    after <- pl_named(audit, name, 2L)
    expect_identical(before$col_names, c("id", "v"))
    expect_identical(after$col_names, c("id", "amount"))
    expect_identical(after$parents, before$id)
    expect_identical(after$changes$renamed, list(list(from = "v", to = "amount")))
  }
  expect_identical(pl_named(audit, "k")$parents, pl_named(audit, "d", 2L)$id)
})

test_that("a column removed from a data.table in place costs the audit no finding", {
  skip_if_not_installed("data.table")
  lines <- c(
    "d <- data.table::data.table(id = 1:6, v = c(1, NA, 3, 4, 5, 6), z = 1)",
    "e <- dplyr::filter(d, v > 1)",
    "d[, z := NULL]",
    "k <- dplyr::filter(d, v > 4)"
  )
  audit <- pl_run(lines)
  expect_length(audit$notes, 0L)
  expect_true("filter_na" %in% pl_codes(audit))
  expect_identical(pl_named(audit, "d", 1L)$col_names, c("id", "v", "z"))
  expect_identical(pl_named(audit, "d", 2L)$changes$removed, "z")
  expect_identical(pl_named(audit, "k")$parents, pl_named(audit, "d", 2L)$id)
  # `e` still has its three columns, and no name for the last.
  expect_identical(pl_named(audit, "e", 1L)$col_names, c("id", "v", "z"))
  expect_identical(pl_named(audit, "e", 2L)$col_names, c("id", "v", NA))
  # Nothing changed in a run that did the same.
  again <- pl_run(lines, baseline = audit)
  expect_length(again$notes, 0L)
  expect_identical(pl_compared(again), pl_says())
})

test_that("columns moved in a data.table in place keep the profiles that are theirs", {
  skip_if_not_installed("data.table")
  audit <- pl_run(c(
    "d <- data.table::data.table(id = 1:3, name = c('a', 'b', 'c'))",
    "data.table::setcolorder(d, c('name', 'id'))"
  ))
  types <- function(node) {
    stats::setNames(vapply(node$cols, function(id) audit$columns[[id]]$type, character(1L)),
                    node$col_names)
  }
  expect_identical(types(pl_named(audit, "d", 1L)), c(id = "integer", name = "character"))
  expect_identical(types(pl_named(audit, "d", 2L)), c(name = "character", id = "integer"))
})

test_that("the keys of a join and a declared key stay those that were given", {
  skip_if_not_installed("data.table")
  # key() hands out the very vector that setnames() changes.
  path <- pl_script(c(
    "d <- data.table::data.table(id = c(1L, 2L, 2L), v = 1:3, key = 'id')",
    "tidyaudit::audit_on(keys = list(d = data.table::key(d)), open = FALSE, quiet = TRUE)",
    "j <- dplyr::left_join(d, data.frame(id = 1:2, w = 3:4), by = data.table::key(d))",
    "data.table::setnames(d, 'id', 'order')",
    "tidyaudit::audit_off()"
  ))
  on.exit({
    unlink(path)
    pl_end()
  }, add = TRUE)
  source(path, local = pl_env())
  audit <- audit_last()
  expect_length(audit$notes, 0L)
  expect_identical(audit$keys, list(d = "id"))
  expect_identical(pl_named(audit, "d", 1L)$key$columns, "id")
  expect_identical(pl_named(audit, "d", 2L)$key$absent, "id")
  expect_identical(pl_named(audit, "j")$diag$by_x, "id")
  expect_identical(pl_named(audit, "j")$diag$by_y, "id")
})

test_that("a table with fewer names than columns is examined like any other", {
  skip_if_not_installed("data.table")
  audit <- pl_run(c(
    "x <- data.frame(id = c(2L, 9L))",
    "d <- data.table::data.table(id = 1:4, v = c(1, NA, 3, 4), z = 5:8)",
    "e <- dplyr::rowwise(d)",
    "d[, z := NULL]",
    "j <- dplyr::semi_join(e, x, by = 'id')",
    "f <- dplyr::filter(e, v > 1)",
    "b <- e |> dplyr::filter(id > 1) |> dplyr::bind_rows(x)",
    "g <- transform(e, id = id * 2L)"
  ))
  expect_length(audit$notes, 0L)
  # The third column of `e` came through the join as it was, and was renamed
  # by nobody.
  joined <- pl_named(audit, "j")$diag
  expect_identical(joined$suffixed, character())
  expect_identical(joined$n_only_x, 3L)
  expect_identical(pl_named(audit, "f")$diag$na_dropped, 1L)
  partial <- pl_named(audit, "b")$diag$partial
  expect_identical(vapply(partial, `[[`, character(1L), "column"), c("v", NA))
  expect_identical(pl_named(audit, "g")$changes$modified, "id")
})

test_that("a table read lazily that shares its names with a data.table is left unread", {
  skip_if_not_installed("data.table")
  skip_if_not_installed("readr")
  env <- pl_env()
  audit <- pl_run(c(
    "raw <- readr::read_csv(I('a,b,c\\n1,x,k\\n,y,l\\n3,z,m\\n'), col_types = 'dcc', lazy = TRUE)",
    "d <- data.table::data.table(id = 1, v = 2, z = 3)",
    "names(raw) <- names(d)",
    "d[, z := NULL]",
    "k <- dplyr::filter(raw, id > 1)"
  ), env = env)
  expect_length(audit$notes, 0L)
  expect_identical(pl_named(audit, "raw")$col_names, c("id", "v", NA))
  expect_identical(pl_named(audit, "k")$diag$na_dropped, 1L)
  # The filter read the first column, and nothing read the others.
  in_memory <- vapply(1:3, function(j) tidyaudit:::.pl_in_memory(.subset2(env$raw, j)), logical(1L))
  expect_identical(in_memory, c(TRUE, FALSE, FALSE))
})

test_that("a column without a name costs a step no diagnostics", {
  audit <- pl_run(c(
    "x <- dplyr::tibble(id = 1:3, v = c(1, NA, 3), z = 4:6)",
    "attr(x, 'names')[3] <- NA",
    "y <- data.frame(id = 4L)",
    "m <- transform(x, id = id * 2L)",
    "b <- dplyr::bind_rows(x, y)"
  ))
  expect_length(audit$notes, 0L)
  changed <- pl_named(audit, "m")$diag$modified
  expect_identical(vapply(changed, `[[`, character(1L), "column"), "id")
  expect_identical(pl_named(audit, "b")$diag$partial,
                   list(list(column = "v", missing_from = 1L),
                        list(column = NA_character_, missing_from = 1L)))
})

test_that("the audit keeps copies of the names, paths and messages that a script gives it", {
  # The rule behind the tests above, checked without a package that would
  # change such a vector where it is.
  dir <- tempfile("pl-copies-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  env <- pl_env()
  env$by <- c("id", "part")
  env$data <- file.path(dir, "data.csv")
  env$code <- file.path(dir, "code.R")
  env$stops <- file.path(dir, "stops.R")
  env$broken <- file.path(dir, "broken.R")
  env$why <- "nothing to do"
  utils::write.csv(data.frame(id = 1:3), env$data, row.names = FALSE)
  writeLines("made <- data.frame(id = 1:3)", env$code)
  writeLines("stop(simpleError(why))", env$stops)
  writeLines("a b", env$broken)
  key <- c("id", "part")
  tables <- c("a", "b")
  name <- "a name"
  audit <- pl_run(c(
    "a <- data.frame(id = 1:3, part = 1L, v = 4:6)",
    "j <- dplyr::left_join(a, data.frame(id = 1:2, part = 1L, w = 7:8), by = by)",
    "s <- do.call(dplyr::summarise, list(a, v = quote(sum(v)), .by = by))",
    "r <- utils::read.csv(data)",
    "source(code)",
    "try(source(stops), silent = TRUE)",
    "said <- tryCatch(source(broken), error = conditionMessage)"
  ), env = env, keys = stats::setNames(list(key, "id"), tables), name = name)
  expect_copy <- function(kept, given) {
    expect_identical(kept, given)
    expect_false(identical(rlang::obj_address(kept), rlang::obj_address(given)))
  }
  a <- pl_named(audit, "a")
  expect_copy(a$col_names, names(env$a))
  expect_copy(a$key$columns, key)
  expect_copy(names(audit$keys), tables)
  joined <- pl_named(audit, "j")$diag
  expect_copy(joined$by_x, env$by)
  expect_copy(joined$by_y, env$by)
  expect_copy(pl_named(audit, "s")$diag$keys, env$by)
  expect_copy(audit$files[[1L]]$display, env$data)
  expect_copy(audit$scripts[[2L]]$path, env$code)
  failed <- Filter(function(st) !is.null(st$error), audit$statements)
  expect_length(failed, 1L)
  expect_copy(failed[[1L]]$error, env$why)
  expect_copy(audit$scripts[[4L]]$error, env$said)
  expect_copy(audit$name, name)
})

test_that("a table with more names than columns is examined by those of its columns", {
  skip_on_cran()
  skip_if_not_installed("data.table")
  if (!is.null(asNamespace("tidyaudit")$.__DEVTOOLS__)) skip_if_not_installed("pkgload")
  # `w` is a name of `e` and of `g`, and a column of neither. Looking up such a
  # name can crash R, so this runs in a session of its own.
  run <- pl_rscript(c(
    "library(tidyaudit)",
    "audit_on(open = FALSE, quiet = TRUE, keys = list(k = 'w', same = 'id'))",
    "d <- data.table::data.table(id = c(1L, 1L, 2L, 3L), v = c(5, 5, 6, 7))",
    "e <- dplyr::filter(d, id > 0L)",
    "g <- dplyr::group_by(d, id)",
    "d[, w := 1]",
    "k <- e",
    "same <- g",
    "u <- dplyr::distinct(g, id, .keep_all = TRUE)",
    "audit <- audit_off()",
    "for (n in audit$nodes) {",
    "  if (length(n$key)) cat(n$key$name, 'lacks:', n$key$absent, 'repeats:', n$key$dup_rows, '\\n')",
    "  if (identical(n$name, 'u')) cat('conflicting:', n$diag$conflicting, '\\n')",
    "}",
    "cat('notes:', length(audit$notes), '\\n')"
  ))
  expect_equal(run$status, 0L)
  said <- trimws(run$output)
  expect_true("k lacks: w repeats:" %in% said)
  expect_true("same lacks: repeats: 1" %in% said)
  # The row that was dropped is a copy of the one that was kept.
  expect_true("conflicting: 0" %in% said)
  expect_true("notes: 0" %in% said)
})

test_that("merge() of data.tables goes by the keys that are set on them", {
  skip_if_not_installed("data.table")
  audit <- pl_run(c(
    "x <- data.table::data.table(id = 1:3, v = c(1, 2, 4))",
    "z <- data.table::data.table(id = 1:3, v = c(1, 2, 5))",
    "k <- data.table::data.table(id = 1:3, v = c(1, 2, 4), key = 'id')",
    "none <- merge(x, z)",
    # NULL is what data.table has when nothing is given. An empty vector comes to
    # the same, but for the keys that both have.
    "null <- merge(x, z, by = NULL)",
    "no_keys <- character()",
    "empty <- merge(x, z, by = no_keys)",
    "left <- merge(k, z)",
    "both <- merge(k, data.table::copy(k))",
    "two <- data.table::data.table(id = 1:3, v = c(1, 2, 4), key = c('id', 'v'))",
    "shared <- merge(two, k)",
    "all_of_x <- merge(two, k, by = no_keys)",
    "given <- merge(k, z, by = c('id', 'v'))"
  ))
  expect_length(audit$notes, 0L)
  by <- function(name) pl_named(audit, name)$diag$by_x
  expect_identical(by("none"), c("id", "v"))
  expect_identical(by("null"), c("id", "v"))
  expect_identical(by("empty"), c("id", "v"))
  expect_identical(by("left"), "id")
  expect_identical(by("both"), "id")
  expect_identical(by("shared"), "id")
  expect_identical(by("all_of_x"), c("id", "v"))
  expect_identical(by("given"), c("id", "v"))
  # Only where nothing says what the keys are is that something to look at.
  guessed <- Filter(function(f) identical(f$code, "join_implicit_by"), audit$flags)
  expect_setequal(vapply(guessed, `[[`, "", "node"),
                  vapply(c("none", "null", "empty"), function(name) pl_named(audit, name)$id, ""))
  expect_false("join_row_growth" %in% pl_codes(audit))
})

test_that("a file is linked to the table that fwrite() got, whatever its variable holds by then", {
  skip_if_not_installed("data.table")
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  audit <- pl_in_dir(dir, pl_run(c(
    "d <- data.frame(id = 1:3, v = 1:3)",
    "data.table::fwrite(d, { d <- dplyr::mutate(d, v = v * 2); 'd.csv' })",
    "k <- utils::read.csv('d.csv')"
  )))
  expect_length(audit$notes, 0L)
  expect_identical(audit$nodes[[audit$io[[1L]]$node]]$op, "data.frame")
})
