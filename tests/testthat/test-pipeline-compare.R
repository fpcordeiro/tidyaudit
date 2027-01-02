# -- When two checks are the same check ---------------------------------------
#
# A finding that one run has and the other lacks is new, or gone, only if the
# other run made the same check at the same step.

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

# The rest takes long, and is not run on CRAN.
skip_on_cran()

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
