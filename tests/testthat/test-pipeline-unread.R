# -- Data the audit has not been given to read --------------------------------
#
# A reader that parses lazily (readr with `lazy = TRUE`, vroom) hands back
# columns whose values do not exist until something asks for one, and gives
# its warning about what it cannot parse then, once. arrow puts off converting
# its columns in the same way. Reading is the script's business. The audit
# reads a value only when it is in memory, and says of everything else that
# it was not examined.

# The profile the audit holds of one column of the table that goes by `table`.
pl_column <- function(audit, table, column, version = NULL) {
  node <- pl_named(audit, table, version)
  audit$columns[[node$cols[[match(column, node$col_names)]]]]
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

  # A run without findings is given no tick for it when checks were left
  # unmade, and is given one when none were.
  quiet <- function(lazy) {
    audit <- pl_run(sprintf("d <- readr::read_csv(I('v\\n1\\n2\\n'), col_types = 'd', lazy = %s)", lazy))
    expect_length(audit$flags, 0L)
    capture.output(print(audit), type = "message")
  }
  tick <- "^(v|\u2714) "
  expect_true(any(grepl("No findings in what was examined", quiet(TRUE), fixed = TRUE)))
  expect_false(any(grepl(tick, quiet(TRUE))))
  expect_true(any(grepl(paste0(tick, "No findings\\."), quiet(FALSE))))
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
  same <- "other table state compared: no change found."
  expect_false(grepl(same, overview, fixed = TRUE))
  # An earlier finding that could not be looked for is not one that went away.
  eager <- run("balance,kind\\n12,n/a\\n23,b\\n", lazy = FALSE)
  later <- run("balance,kind\\n12,n/a\\n23,b\\n", eager)
  overview <- pl_text(pl_pages(later)$overview)
  expect_match(overview, "could not be looked for", fixed = TRUE)
  expect_false(grepl("no longer appear", overview, fixed = TRUE))
  # A table that was compared in full is among the ones that are the same.
  again <- run("balance,kind\\n12,n/a\\n23,b\\n", eager, lazy = FALSE)
  expect_match(pl_text(pl_pages(again)$overview), paste("1", same), fixed = TRUE)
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

test_that("a number that was not read is not read to see what a line takes out of a list", {
  skip_if_not_installed("readr")
  skip_if_not_installed("vroom")
  take <- "total <- tryCatch(parts[[bad]], warning = function(w) 'rejected')"
  cases <- list(line = c("parts <- list(1, 2)", take),
                block = c("parts <- list(1, 2)", "if (TRUE) {", take, "}"))
  expect_as_plain(cases, before = pl_bad)
  expect_identical(pl_strict_run(cases$line, "plain", before = pl_bad)$total, "rejected")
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
  expect_match(overview, "Joins 1 join no findings in what was examined", fixed = TRUE)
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
  expect_false(any(grepl("^(v|\u2714) No findings", printed)))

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
  # The categories and the missing values, of which nothing else is said.
  expect_match(overview, "balance integer \u2192 numeric( not compared: balance [(][^)]+[)]){2}")
  expect_false(grepl("none compared|no change found", overview))
})

test_that("the page does not say of categories that were not compared that they are the same", {
  skip_if_no_page()
  # What the line of the table says. It has one because it has a row more.
  says <- function(column, ..., rows = 8L, then = TRUE) {
    run <- function(n, ...) {
      pl_run(sprintf("d <- data.frame(v = %s, w = seq_len(%d) / 7)", gsub("N", n, column), n), ...)
    }
    after <- run(rows + 1L, ..., baseline = run(rows, values = then))
    drift <- strsplit(pl_text(pl_pages(after)$overview), "Since the earlier run", fixed = TRUE)[[1L]][[2L]]
    sub(" What the audit .*", "", sub(".* Missing d [0-9]+ [0-9]+ [(][^)]+[)] ", "", drift))
  }
  text <- "rep_len(c('a', 'b'), N)"
  none <- "same none compared no change found"
  expect_identical(says(text), "same no change found no change found")
  # One of the runs kept no values, the columns are no text, or there are
  # more than 30 values in one of the runs.
  expect_identical(says(text, values = FALSE), none)
  expect_identical(says(text, then = FALSE), none)
  expect_identical(says("rep_len(1:2, N)"), none)
  expect_identical(says("rep_len(c(TRUE, FALSE), N)"), none)
  expect_identical(says("sprintf('shop %d', seq_len(N))", rows = 30L), none)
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
