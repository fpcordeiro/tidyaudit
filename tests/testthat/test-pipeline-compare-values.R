# When two runs are compared: what a value or a table that was not in memory leaves
# unsaid, and what it does not.

# These take long, and are not run on CRAN.
skip_on_cran()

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
  if (pl_match_loads()) cases <- cases[!grepl("^the (keys|groups)", names(cases))]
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
  expect_match(overview, "Files and outputs 3 read, 1 written no findings in what was examined 1 step not checked in full",
               fixed = TRUE)
  expect_match(overview, "`j`: where write_csv() wrote the table", fixed = TRUE)
  expect_false(grepl("not checked before", overview, fixed = TRUE))
  overview <- pl_text(pl_pages(mended)$overview)
  expect_match(overview, "1 finding from the earlier run no longer appears \u2715 left_join added 2 rows", fixed = TRUE)
  expect_match(overview, "Joins 1 join \u2713 no findings", fixed = TRUE)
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
  # Repeated matches in the one join, and a row without one in each of them. That
  # semi_join() left out a row is for information, and not listed once it is gone.
  expect_identical(says(run("1, 1", TRUE, run("1, 1", FALSE)))[c("gone", "open")], pl_says(open = 2L)[c("gone", "open")])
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
  added <- pl_says(new = "join_row_growth")
  expect_identical(pl_compared(run(two, files(), FALSE, before), but = "cfg"), added)
  expect_identical(pl_compared(run(two, files(), TRUE, before), but = "cfg"),
                   if (pl_match_loads()) added else pl_says(open = 2L))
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
