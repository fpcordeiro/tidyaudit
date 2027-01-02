# When two runs are compared: what a run that stopped halfway says of the steps that it
# never got to.

# A run whose script may stop with an error: the audit of what it did is kept.
# With `halt` it stops at the line `pl_halt`.
pl_halted <- function(files, lines, ..., halt = FALSE) {
  if (halt) files$halt <- ""
  tryCatch(pl_run_on(files, lines, ...), error = function(e) audit_last())
}
pl_halt <- "if (file.exists('halt')) stop('the disk is full')"

# The lines of small scripts: a table, and one made from it by a step that brings
# in a problem, which is a finding of its own.
pl_made <- "d <- data.frame(id = 1:4, v = 1:4)"
pl_note <- function(name, from = "d") {
  sprintf("%s <- dplyr::mutate(%s, n_%s = ifelse(v > 2, 'n/a', 'z'))", name, from, name)
}

# What became of each table that was compared: its name, the state of it, and
# what is said of that.
pl_tables <- function(audit) {
  vapply(audit$drift$tables, function(t) paste(c(t$name, t$point, t$status), collapse = " "), character(1L))
}

test_that("a step that a stopped run never got to was not checked", {
  skip_if_not_installed("readr")
  # The script is the same in both runs. One of them finds a file that stops
  # it, and in one the text of the data has a placeholder in it.
  run <- function(halt, txt, lazy, baseline = NULL) {
    pl_halted(list(a.csv = c("id,txt,v", "1,a,1", paste0("2,", txt, ",2"), "3,b,3")), c(
      sprintf("d <- readr::read_csv('a.csv', col_types = 'dcd', lazy = %s)", lazy),
      "d <- dplyr::arrange(d, txt)",
      pl_halt,
      "e <- dplyr::mutate(d, note = ifelse(v == 2, 'n/a', 'fine'))",
      "g <- dplyr::filter(e, v > 2)"
    ), baseline, halt = halt)
  }
  for (lazy in c(FALSE, TRUE)) {
    label <- if (lazy) "lazy" else "eager"
    # What a complete run finds after the stop could not be looked for, and was
    # not checked before when the stopped run is the earlier one.
    after <- run(TRUE, "c", lazy, run(FALSE, "c", lazy))
    expect_true(after$failed, label = label)
    expect_identical(pl_compared(after), pl_says(new = "error", open = 1L), label = label)
    expect_identical(pl_tables(after), c("d first compared", "d last compared", "e unexamined", "g unexamined"),
                     label = label)
    before <- run(FALSE, "c", lazy, run(TRUE, "c", lazy))
    expect_identical(pl_compared(before), pl_says(not_before = c("filter_most", "na_words"), gone = 1L), label = label)
    expect_identical(before$drift$resolved[[1L]]$title, "Error: the disk is full", label = label)
    expect_identical(pl_tables(before), pl_tables(after), label = label)
    # What was found before the stop is new, or gone, as ever.
    expect_identical(pl_compared(run(TRUE, "n/a", lazy, run(FALSE, "c", lazy))),
                     pl_says(new = c("error", "na_words"), open = 1L), label = label)
    expect_identical(pl_compared(run(TRUE, "c", lazy, run(FALSE, "n/a", lazy))),
                     pl_says(new = "error", gone = 1L, open = 1L), label = label)
    expect_identical(pl_compared(run(FALSE, "n/a", lazy, run(TRUE, "c", lazy))),
                     pl_says(new = "na_words", not_before = c("filter_most", "na_words"), gone = 1L), label = label)
    expect_identical(pl_compared(run(FALSE, "c", lazy, run(TRUE, "n/a", lazy))),
                     pl_says(not_before = c("filter_most", "na_words"), gone = 2L), label = label)
    expect_length(c(after$notes, before$notes), 0L)
  }
})

# The rest takes long, and is not run on CRAN.
skip_on_cran()

test_that("the report says when one of the two runs did not get through all of its code", {
  expect_says <- function(run) {
    whole <- run(FALSE)
    part <- run(TRUE)
    says <- function(audit) audit$drift$remarks[[1L]]
    all <- " through all of its code, .* something"
    expect_match(says(run(TRUE, whole)), paste0("^This run did not get", all, " it did not get to[.]$"))
    expect_match(says(run(FALSE, part)), paste0("^The earlier run did not get", all, " it did not get to[.]$"))
    expect_match(says(run(TRUE, part)), paste0("^Neither run got", all, " one of them did not get to[.]$"))
    expect_false(any(grepl("all of its code", run(FALSE, whole)$drift$remarks, fixed = TRUE)))
  }
  expect_says(function(halt, ...) pl_halted(list(), c(pl_made, pl_halt, pl_note("e")), ..., halt = halt))
  # A run that carried on without the rest of a script got to its end.
  sourced <- function(halt, ...) {
    pl_halted(list(part.R = c(pl_halt, pl_note("e"))), c(pl_made, "try(source('part.R', local = TRUE), silent = TRUE)"),
              ..., halt = halt)
  }
  expect_false(sourced(TRUE)$failed)
  expect_says(sourced)
  skip_if_no_page()
  after <- sourced(FALSE, sourced(TRUE))
  expect_match(pl_text(pl_pages(after)$overview), after$drift$remarks[[1L]], fixed = TRUE)
})

test_that("a table is compared as far as both runs got", {
  read <- "d <- data.frame(id = 1:8, g = rep(c('a', 'b'), 4), v = 1:8)"
  more <- "d <- dplyr::mutate(d, w = v * 10)"
  less <- "d <- dplyr::filter(d, g == 'a', v > 6)"
  run <- function(lines, halt, ...) pl_halted(list(), lines, ..., halt = halt)
  both <- function(lines) {
    list(run(lines, TRUE, run(lines, FALSE)), run(lines, FALSE, run(lines, TRUE)))
  }
  drift <- function(audit) {
    Filter(function(f) identical(f$area, "drift"), audit$flags)
  }
  # The table halfway is not the one at the end of the complete run.
  for (audit in both(c(read, pl_halt, more, less))) {
    expect_length(drift(audit), 0L)
    expect_identical(pl_tables(audit), c("d reached compared", "d last unexamined"))
  }
  for (audit in both(c(read, more, pl_halt, less))) {
    expect_length(drift(audit), 0L)
    expect_identical(pl_tables(audit), c("d first compared", "d reached compared", "d last unexamined"))
  }
  # So is one that was taken out of a list, though its name is given again.
  parts <- c("parts <- list(data.frame(id = 1:3))", "a <- parts[[1]]")
  for (audit in both(c(parts, pl_halt, "a <- dplyr::mutate(a, w = id)"))) {
    expect_identical(pl_tables(audit), c("a reached compared", "a last unexamined"))
  }
  # One that is made again where the script goes on is not known to be gone.
  expect_length(both(c(read, pl_halt, "e <- d"))[[1L]]$drift$gone, 0L)
  # What did change on the way there is said, and so is a table that is gone.
  half <- "d <- data.frame(id = 1:4, g = rep(c('a', 'b'), 2), v = 1:4)"
  audit <- run(c(read, pl_halt, less), TRUE,
               run(c(half, "k <- dplyr::filter(d, v > 1)", pl_halt, less), FALSE))
  expect_identical(vapply(drift(audit), `[[`, character(1L), "code"), "row_count_changed")
  expect_identical(audit$drift$gone, "k")
  expect_identical(pl_tables(audit), c("d reached compared", "d last unexamined", "k gone"))
})

test_that("a call that stopped had checked nothing", {
  pipe <- paste("g <- d", "dplyr::mutate(w = ifelse(v > 2, 'n/a', 'z'))", "dplyr::filter(v > %s)",
                "dplyr::mutate(q = ifelse(v > 2, 'n/a', 'z'))", sep = " |> ")
  run <- function(limit, ...) pl_halted(list(), c(pl_made, sprintf(pipe, limit)), ...)
  whole <- run("3")
  cut <- run("stop('no limit')")
  expect_identical(pl_compared(run("stop('no limit')", whole)), pl_says(new = "error", open = 2L))
  expect_identical(pl_compared(run("3", cut)),
                   pl_says(not_before = c("filter_most", "na_words", "na_words"), gone = 1L))
})

test_that("the statements that ran a script which stopped did not do all they do", {
  # What a script warns of is on record for each of them.
  files <- list(a.R = "try(source('b.R'), silent = TRUE)", b.R = c(pl_halt, "warning('careful')"), c.R = "v <- 1",
                one.R = c("d <- readRDS(f)", "if (careful) warning('careful')", pl_halt),
                two.R = c(pl_halt, "d <- readRDS(f)", "warning('careful')"))
  said <- function(old, new) {
    halted <- function(lines, ...) suppressWarnings(pl_halted(files, lines, ...))
    pl_compared(halted(new, halted(old, halt = TRUE)))
  }
  expect_identical(said("source('a.R')", "source('a.R')"), pl_says(not_before = rep("warning", 3L), gone = 1L))
  # Also when one of them is written in another way now.
  expect_identical(said("source('b.R')", files$a.R), pl_says(not_before = rep("warning", 2L), gone = 1L))
  # Or when it runs no more than what was done before it stopped.
  expect_identical(said("for (f in c('c.R', 'b.R')) source(f)",
                        c("x <- 1", "for (f in 'c.R') { source(f); warning('careful') }")),
                   pl_says(not_before = "warning", gone = 1L))
  # That also goes for one in a script, whatever it ended in.
  tried <- function(line, ...) {
    pl_run_on(list(s.R = line, c.R = "v <- 1"), c(pl_made, "try(source('s.R', local = TRUE), silent = TRUE)"), ...)
  }
  first <- tried("for (f in 'c.R') { source(f, local = TRUE); stop('no') }")
  expect_identical(pl_compared(tried(sprintf("{ source('c.R', local = TRUE); %s }", pl_note("w")), first)),
                   pl_says(not_before = "na_words", gone = 1L))
  # In a loop over files it got past what the first turn did, and no other.
  loop <- function(run, careful = FALSE) {
    c("for (f in c('a.rds', 'b.rds')) saveRDS(data.frame(v = 1:2), f)", paste("careful <-", careful),
      sprintf("for (f in c('a.rds', 'b.rds')) %s", run))
  }
  expect_identical(said(loop("source('one.R')"), loop("source('one.R')", TRUE)),
                   pl_says(new = "warning", not_before = rep("warning", 2L), gone = 1L))
  # Nor is a turn known that stopped before it had read its file.
  each <- loop("try(source('two.R'), silent = TRUE)")
  expect_identical(said(each, each), pl_says(not_before = rep("warning", 3L), gone = 2L))
  # A script that could not be read was put right since, and stopped further on
  # in it, before the rest of a loop that has a try() around it now.
  halted <- function(b, ...) pl_halted(list(b.R = b), ...)
  first <- halted("b <- (", sprintf("for (i in 1:2) { %s; %s; source('b.R') }", pl_made, pl_note("a")))
  edited <- sprintf("try(for (i in 1:2) { %s; source('b.R'); %s }, silent = TRUE)", pl_made, pl_note("a"))
  expect_identical(pl_compared(halted("stop('no')", edited, first)),
                   pl_says(not_before = "error_caught", gone = 1L, open = 1L))
})

test_that("of several scripts that are run together, each is known by its name", {
  paths <- vapply(list(c(pl_made, pl_note("a")), pl_note("k"), c(pl_note("b"), "stopifnot(going)", pl_note("e"))),
                  pl_script, character(1L))
  on.exit(unlink(paths), add = TRUE)
  run <- function(which, going, baseline = NULL) {
    env <- pl_env()
    env$going <- going
    tryCatch(
      suppressMessages(audit_pipeline(paths[which], baseline = baseline, open = FALSE, quiet = TRUE, env = env)),
      error = function(e) audit_last()
    )
  }
  # One was put before the one that stopped, or after it.
  expect_identical(pl_compared(run(1:3, TRUE, run(c(1L, 3L), FALSE))),
                   pl_says(new = "na_words", not_before = "na_words", gone = 1L))
  expect_identical(pl_compared(run(c(1L, 3L), FALSE, run(1:3, TRUE))), pl_says(new = "error", gone = 1L, open = 1L))
  expect_identical(pl_compared(run(c(1L, 3L, 2L), TRUE, run(c(1L, 3L), FALSE))),
                   pl_says(not_before = rep("na_words", 2L), gone = 1L))
})

test_that("a script that stands where another one stood is not that one", {
  files <- list(a.R = "v <- 1", b.R = c(pl_halt, pl_note("e")), c.R = pl_note("g"), e.R = c(pl_halt, pl_note("e")),
                f.R = "try(source('b.R'), silent = TRUE)")
  said <- function(old, new) {
    pl_compared(pl_halted(files, c(pl_made, new), pl_halted(files, c(pl_made, old), halt = TRUE)))
  }
  unasked <- pl_says(not_before = rep("na_words", 2L), gone = 1L)
  # It does not say that the earlier run had got past what is before it now.
  expect_identical(said("source('b.R')", c(pl_note("x"), "source('c.R')")), unasked)
  # Nor that it had done what is in it, when it was done with the other one.
  expect_identical(said(c("source('a.R')", pl_halt), "source('c.R')"), pl_says(not_before = "na_words", gone = 1L))
  # Nor is it known which of two that are there now the one that stopped was.
  expect_identical(said("try(source('b.R'), silent = TRUE)",
                        sprintf("try(source('%s'), silent = TRUE)", c("c.R", "e.R"))), unasked)
  # Nor which of two that were there then, one of which ran the one that stopped.
  expect_identical(said(c("source('a.R')", "source('f.R')"), "source('c.R')"),
                   pl_says(not_before = "na_words", gone = 1L))
  # Nor is it one that ran before what both have.
  expect_identical(said(c("try(source('b.R'), silent = TRUE)", "source('a.R')"), c("source('a.R')", "source('c.R')")),
                   pl_says(new = "na_words", gone = 1L))
})

test_that("how far a loop got is known by its files", {
  # The third file stops the loop, or the script that it runs for each file.
  body <- c("d <- read.csv(f)", "e <- dplyr::mutate(d, note = ifelse(v == 2, 'n/a', txt))",
            "stopifnot(!file.exists(paste0(f, '.bad')))",
            "h <- dplyr::mutate(e, more = ifelse(v == 2, 'n/a', txt))")
  loops <- list("in one statement" = c("for (f in list.files(pattern = 'csv$')) {", body, "}"),
                "of scripts" = "for (f in list.files(pattern = 'csv$')) source('one.R')",
                "of scripts that run another" = "for (f in list.files(pattern = 'csv$')) source('two.R')")
  run <- function(loop, files, bad = 0L, baseline = NULL, word = "a", empty = 0L, late = FALSE) {
    data <- list(c("txt,v", paste0(word, ",1"), "b,2", "c,3"))
    data <- stats::setNames(rep(data, length(files)), paste0(letters[files], ".csv"))
    if (empty) data[[paste0(letters[[empty]], ".csv")]] <- character()
    if (bad) data[[paste0(letters[[bad]], ".csv.bad")]] <- ""
    scripts <- list(one.R = body, two.R = "source('one.R')")
    pl_halted(c(data, scripts, stats::setNames(scripts, paste0("new_", names(scripts)))), loop, baseline, halt = late)
  }
  for (name in names(loops)) {
    loop <- loops[[name]]
    expect_identical(pl_compared(run(loop, 1:4, 3L, run(loop, 1:4))), pl_says(new = "error", open = 3L), label = name)
    # What was in the first file is gone, also when that is the only one it read.
    expect_identical(pl_compared(run(loop, 1:4, 1L, run(loop, 1:4, word = "n/a")))[c("new", "gone")],
                     list(new = "error", gone = 1L), label = name)
    expect_identical(pl_compared(run(loop, 1:4, baseline = run(loop, 1:4, 3L))),
                     pl_says(not_before = c(rep("na_words", 3L), "types_guessed"), gone = 1L), label = name)
    # Without the first file, the ones it got to are still the same ones.
    expect_identical(pl_compared(run(loop, 2:4, baseline = run(loop, 1:4, 3L)))$not_before,
                     c(rep("na_words", 3L), "types_guessed"), label = name)
    # If the two runs have no file in common, as with a date in the name, what
    # was found in the same turn is the same. Of all else it is not known in which
    # file it would have been.
    other <- function(...) run(loop, c(2L, 4L), ...)
    expect_identical(pl_compared(other(baseline = run(loop, c(1L, 3L), 3L))),
                     pl_says(not_before = "na_words", gone = 1L), label = name)
    expect_identical(pl_compared(other(baseline = run(loop, c(1L, 3L), 3L), word = "n/a")),
                     pl_says(not_before = rep("na_words", 3L), gone = 1L), label = name)
    expect_identical(pl_compared(other(4L, run(loop, c(1L, 3L), word = "n/a"))),
                     pl_says(new = "error", open = 3L), label = name)
    # Two runs that got through the loop are lined up as complete ones are.
    after <- c(loop, "if (file.exists('halt')) stop('the disk is full')")
    expect_identical(pl_compared(run(after, c(2L, 4L), word = "n/a", baseline = run(after, c(1L, 3L), late = TRUE))),
                     pl_says(new = rep("na_words", 2L), gone = 1L), label = name)
    # Nor is it known of a turn that could not read its file.
    first <- if (name == "in one statement") pl_says(open = 4L) else pl_says(not_before = "error", open = 5L)
    expect_identical(pl_compared(run(loop, 1:4, empty = 1L, baseline = run(loop, 1:4, empty = 3L))),
                     first, label = name)
    # A file put before them all is one that the loop had not, and went past.
    if (name == "in one statement") next
    expect_identical(pl_compared(run(loop, 1:4, baseline = run(loop, 2:4, 3L))),
                     pl_says(new = c("na_words", "na_words", "types_guessed"),
                             not_before = c(rep("na_words", 3L), "types_guessed"), gone = 1L), label = name)
    # One file does not stand for another that was read in its place, also when
    # the script that is run for each of them has another name now.
    expect_identical(pl_compared(run(sub("source('", "source('new_", loop, fixed = TRUE), 2:4,
                                     baseline = run(loop, 1:3, 3L))),
                     pl_says(not_before = c(rep("na_words", 3L), "types_guessed"), gone = 3L), label = name)
  }
  # The only file there is may have another name in each run.
  expect_identical(pl_compared(run(loops[[1L]], 2L, 2L, run(loops[[1L]], 1L))), pl_says(new = "error", open = 1L))
  # If all there is of a loop is one turn in each run, it may be of another file.
  loop <- "for (f in list.files(pattern = 'csv$')) try(source('one.R'), silent = TRUE)"
  expect_identical(pl_compared(run(loop, 1:2, 2L, run(loop, 1:2, 1L))),
                   pl_says(new = "error_caught", not_before = "na_words", gone = 1L, open = 1L))
})

test_that("the last turn of a loop is another one in a run that stopped in it", {
  # Only the tables of the last turn keep their names. The one that grows is
  # `all` after four turns in one run, and after two in the other.
  lines <- c("d <- data.frame(id = 1:8, v = 1:8)", "all <- NULL", "for (k in 1:4) {",
             "  if (k == 3 && file.exists('halt')) stop('the disk is full')",
             "  one <- dplyr::filter(d, v > c(4, 4, 4, 0)[k])",
             "  one <- dplyr::mutate(one, note = ifelse(v > 4 & k == 4, 'n/a', letters[v]))",
             "  all <- dplyr::bind_rows(all, one)", "}")
  run <- function(halt, ...) pl_halted(list(), lines, ..., halt = halt)
  after <- run(TRUE, run(FALSE))
  expect_identical(pl_compared(after), pl_says(new = "error", open = 1L))
  expect_identical(pl_tables(after), c("d only compared", "one only unexamined", "all only unexamined"))
  # What the second turn had dropped, the third one does as well, and that is known.
  after <- run(FALSE, run(TRUE))
  expect_identical(pl_compared(after), pl_says(not_before = c("filter_none", "na_words"), gone = 1L))
  expect_identical(pl_tables(after), c("d only compared", "one only unexamined", "all only unexamined"))
  expect_false(any(vapply(after$flags, function(f) identical(f$area, "drift"), logical(1L))))
  # What was found in the last turn before the stop is no other finding because
  # its table still has a name, or had not passed it on.
  known <- function(turn, then) {
    lines <- c("g <- data.frame(k = rep(1:3, 3), v = c(1:6, NA, NA, NA))", "all <- NULL", "for (i in 1:3) {",
               "  part <- dplyr::filter(g, k == i & v > 1)",
               sprintf("  if (i == %d && file.exists('halt')) stop('the disk is full')", turn), then, "}")
    run <- function(halt, ...) pl_halted(list(), lines, ..., halt = halt)
    expect_identical(pl_compared(run(TRUE, run(FALSE))), pl_says(new = "error", open = 1L), label = then)
    expect_identical(pl_compared(run(FALSE, run(TRUE))),
                     pl_says(not_before = c("filter_most", "filter_na"), gone = 1L), label = then)
  }
  known(2L, "  part <- dplyr::arrange(part, v)")
  known(1L, "  all <- dplyr::bind_rows(all, part)")
  # Nor does `kept` say that its turn was not the first one, or `all` that what
  # it was before the loop is the table of the last turn.
  lines[4:6] <- c("  if (k == 4 && file.exists('halt')) stop('the disk is full')",
                  "  one <- dplyr::filter(d, v > if (k == if (file.exists('halt')) 1 else 2) 0 else 5)",
                  "  if (k == 1) kept <- one")
  begun <- sub("NULL", "dplyr::filter(d, v > 7)", lines, fixed = TRUE)
  after <- run(FALSE, pl_halted(list(), begun, halt = TRUE))
  expect_true("filter_none" %in% pl_compared(after)$new)
  expect_identical(grep("^all", pl_tables(after), value = TRUE), c("all first unexamined", "all last unexamined"))
  # The only turn before the stop is the first one, whatever name it left.
  lines[4:5] <- c("  if (k == 2 && file.exists('halt')) stop('the disk is full')",
                  "  one <- dplyr::filter(d, v > c(2, 0, 2, 2)[k])")
  after <- run(FALSE, run(TRUE))
  expect_identical(pl_compared(after), pl_says(not_before = "filter_none", gone = 1L))
  expect_true("kept only compared" %in% pl_tables(after))
  # Of a loop with more steps than an audit keeps, what it left is on record: not
  # the tables of the turn in which the other run stopped.
  lines <- c(lines[[1L]], "for (k in 1:9) {", "  e <- dplyr::mutate(d, w = ifelse(v > 3, 'n/a', 'z'))",
             "  f <- dplyr::filter(e, v > k - 6)", "  if (k == 2 && file.exists('halt')) stop('the disk is full')", "}")
  after <- run(FALSE, run(TRUE, max_stmt_nodes = 5L), max_stmt_nodes = 5L)
  expect_identical(pl_tables(after), c("d only compared", "e only unexamined", "f only unexamined"))
  # In a loop that both runs got through, the last turns are the same one, as
  # they are in complete runs: it is the second turn that the earlier run lacks.
  done <- c(lines[[1L]], "n <- length(list.files(pattern = 'turn'))",
            "for (k in seq_len(n)) one <- dplyr::filter(d, v > c(2, 0, 2)[k])", "z <- 1", pl_halt)
  turns <- function(n, halt, ...) {
    pl_halted(stats::setNames(rep(list(""), n), paste0("turn", seq_len(n))), done, ..., halt = halt)
  }
  expect_identical(pl_compared(turns(3L, FALSE, turns(2L, FALSE)))$new, "filter_none")
  expect_identical(pl_compared(turns(3L, FALSE, turns(2L, TRUE)))$new, "filter_none")
})

test_that("a step that a run got to but has not on record was not looked at", {
  said <- function(lines, ...) {
    run <- function(halt, ...) pl_halted(list(), lines, ..., halt = halt)
    list(pl_compared(run(TRUE, run(FALSE, ...), ...)), pl_compared(run(FALSE, run(TRUE, ...), ...)))
  }
  unseen <- list(pl_says(new = "error", not_before = "na_words"), pl_says(gone = 1L, open = 1L))
  # The complete run made more steps in the loop than an audit keeps.
  expect_identical(said(c(pl_made, "for (k in 1:9) {", "  if (k == 2 && file.exists('halt')) stop('the disk is full')",
                          "  e <- dplyr::mutate(d, w = ifelse(k == 1, 'n/a', 'z'))", "}"), max_stmt_nodes = 5L), unseen)
  # If both did, the tables that the loop left are not those of the same turn.
  long <- c(pl_made, "a <- NULL", "for (k in 1:9) {", "  if (k == 7 && file.exists('halt')) stop('the disk is full')",
            "  e <- dplyr::filter(d, v < k)", "  a <- rbind(a, e)", "}")
  run <- function(halt, ...) pl_halted(list(), long, ..., max_stmt_nodes = 5L, halt = halt)
  for (halt in c(TRUE, FALSE)) {
    expect_setequal(pl_tables(run(halt, run(!halt))), c("d only compared", "a only unexamined", "e only unexamined"))
  }
  # What goes on inside a call is only on record when the call has stopped.
  expect_identical(said(c("d <- data.frame(id = 1:4, txt = c('n/a', 'b', 'c', 'd'))", "one <- function(x) {",
                          "  if (max(x$id) > 2 && file.exists('halt')) stop('the disk is full')",
                          "  dplyr::filter(x, id > 1)", "}", "n <- data.frame(g = 1:2)",
                          "n$x <- split(d, c(1, 1, 2, 2))", "n <- dplyr::mutate(n, e = lapply(x, one))")), unseen)
  # But of a loop or a call that both runs got through, both have the same.
  known <- list(pl_says(new = c("error", "na_words")), pl_says(gone = 2L))
  word <- "if (file.exists('halt')) 'n/a' else 'z'"
  expect_identical(said(c(pl_made, sprintf("for (k in 1:9) e <- dplyr::mutate(d, w = c('a', 'b', 'c', %s))", word), pl_halt),
                        max_stmt_nodes = 5L), known)
  expect_identical(said(c(pl_made, "one <- function(v) dplyr::filter(data.frame(id = 1:3), id > v)",
                          sprintf("n <- dplyr::mutate(cbind(d, w = c('a', 'b', 'c', %s)), e = lapply(v, one))", word),
                          pl_halt)), known)
})

test_that("two scripts are set side by side statement by statement", {
  shared <- tidyaudit:::.pl_pair_up
  # As many as can be paired in order, and of several that are alike the first:
  # what comes between them is then not taken for something the other run got to.
  expect_equal(shared(c("x", "a", "b"), c("a", "b", "y")), c(NA, 1L, 2L))
  expect_equal(shared(c("x", "a"), c("a", "y")), c(NA, 1L))
  expect_equal(shared(c("a", "x", "a", "y"), c("z", "a")), c(2L, NA, NA, NA))
  expect_equal(shared(c("x", "y"), c("z", "a")), c(NA_integer_, NA_integer_))
  expect_length(shared(character(), "a"), 0L)
  # However long two scripts are that begin alike.
  expect_equal(shared(rep("a", 5000L), c(rep("a", 4990L), "b")), c(1:4990, rep(NA_integer_, 10L)))
})

test_that("a script that stops inside try() leaves the rest of it unchecked, and no more", {
  steps <- c(pl_note("a"), pl_halt, pl_note("e"))
  said <- function(files, lines, less = character(), more = character()) {
    run <- function(halt, ...) {
      pl_halted(files, c(pl_made, lines, pl_note("g"), if (halt) less else more), ..., halt = halt)
    }
    list(pl_compared(run(TRUE, run(FALSE))), pl_compared(run(FALSE, run(TRUE))))
  }
  one <- list(pl_says(new = "error_caught", open = 1L), pl_says(not_before = "na_words", gone = 1L))
  expect_identical(said(list(b.R = steps), "try(source('b.R'), silent = TRUE)"), one)
  # What is left of the script that called it, too.
  through <- list(a.R = c("source('b.R')", "k <- dplyr::arrange(d, id)"), b.R = steps)
  expect_identical(said(through, "try(source('a.R'), silent = TRUE)"), one)
  # The statement that stopped had run a script before that.
  through$a.R <- c(sprintf("{ source('b.R'); %s }", pl_halt), steps[[3L]])
  through$b.R <- steps[[1L]]
  expect_identical(said(through, "try(source('a.R'), silent = TRUE)"), one)
  # With an argument that keeps the audit from following the script line by
  # line, its steps are those of the call.
  expect_identical(said(list(b.R = steps), "try(source('b.R', encoding = 'UTF-8'), silent = TRUE)"),
                   list(pl_says(open = 1L), pl_says(not_before = "na_words")))
  # A step after it that only one run has is new, or gone.
  extra <- pl_note("x", "g")
  expect_identical(said(list(b.R = steps), "try(source('b.R'), silent = TRUE)", less = extra),
                   list(pl_says(new = c("error_caught", "na_words"), open = 1L),
                        pl_says(not_before = "na_words", gone = 2L)))
  expect_identical(said(list(b.R = steps), "try(source('b.R'), silent = TRUE)", more = extra),
                   list(pl_says(new = "error_caught", gone = 1L, open = 1L),
                        pl_says(new = "na_words", not_before = "na_words", gone = 1L)))
  # A script that could not be read as R code ran no statement at all.
  run <- function(text, ...) {
    pl_run_on(list(b.R = text), c(pl_made, "try(source('b.R'), silent = TRUE)", pl_note("g")), ...)
  }
  expect_identical(pl_compared(run(c(steps, "e <- ("), run(steps))), pl_says(new = "error_caught", open = 2L))
  expect_identical(pl_compared(run(steps, run(c(steps, "e <- (")))),
                   pl_says(not_before = rep("na_words", 2L), gone = 1L))
  # One that was run again after the error, and got through, checked all of it.
  again <- c("k <- 0", sprintf("ready <- function(d) { k <<- k + 1; if (k == 1) %s; d }", pl_halt),
             "for (i in 1:2) if (!inherits(try(source('b.R'), silent = TRUE), 'try-error')) break")
  run <- function(halt, v, ...) {
    b <- c("e <- d |> dplyr::mutate(q = ifelse(v > 2, 'n/a', 'z')) |> ready()", steps[[1L]])
    pl_halted(list(b.R = b), c(sprintf("d <- data.frame(id = 1:4, v = %s)", v), again), ..., halt = halt)
  }
  expect_identical(pl_compared(run(TRUE, "c(1, 2, 1, 2)", run(FALSE, "1:4"))), pl_says(new = "error_caught", gone = 2L))
  expect_identical(pl_compared(run(FALSE, "1:4", run(TRUE, "c(1, 2, 1, 2)"))),
                   pl_says(new = rep("na_words", 2L), gone = 1L))
})

test_that("what comes right after the call that took an error was got to", {
  b <- c(pl_note("a"), pl_halt, pl_note("e"))
  call <- "try(source('b.R'), silent = TRUE)"
  run <- function(halt, lines, ..., b. = b, made = pl_made) {
    pl_halted(list(b.R = b.), c(made, lines, pl_note("g")), ..., halt = halt)
  }
  # `e` was not checked, and `x`, which only one of the runs has, is new, or gone.
  expect_identical(pl_compared(run(FALSE, c(call, pl_note("x")), run(TRUE, call))),
                   pl_says(new = "na_words", not_before = "na_words", gone = 1L))
  expect_identical(pl_compared(run(TRUE, call, run(FALSE, c(call, pl_note("x"))))),
                   pl_says(new = "error_caught", gone = 1L, open = 1L))
  # At the end of the script that stopped it was not checked.
  expect_identical(pl_compared(run(FALSE, call, run(TRUE, call), b. = c(b, pl_note("x")))),
                   pl_says(not_before = rep("na_words", 2L), gone = 1L))
  # So it is where the call was edited as well, for the script is still the same.
  other <- "try(source('b.R', echo = FALSE), silent = TRUE)"
  made <- "d <- data.frame(id = 1:4, v = if (file.exists('halt')) 1 else 1:4)"
  expect_identical(pl_compared(run(FALSE, c(other, pl_note("x")), run(TRUE, call, made = made), made = made)),
                   pl_says(new = rep("na_words", 3L), not_before = "na_words", gone = 1L))
})

test_that("a script that is not R code stops the run before the scripts after it", {
  run <- function(b, ...) {
    dir <- pl_dir()
    on.exit(unlink(dir, recursive = TRUE), add = TRUE)
    files <- list(a.R = c(pl_made, "try(source('x.R'), silent = TRUE)", pl_note("a")),
                  b.R = b, c.R = pl_note("e"), x.R = "stop('no')")
    for (name in names(files)) writeLines(files[[name]], file.path(dir, name))
    pl_in_dir(dir, tryCatch(
      suppressMessages(audit_pipeline(names(files)[1:3], open = FALSE, quiet = TRUE, ...)),
      error = function(e) audit_last()
    ))
  }
  after <- run("b <- (", baseline = run(pl_note("b")))
  expect_true(after$failed)
  expect_identical(pl_compared(after), pl_says(new = "error", open = 2L))
  expect_identical(pl_tables(after), c("d only compared", "a only compared", "b unexamined", "e unexamined"))
  expect_identical(pl_compared(run(pl_note("b"), baseline = run("b <- ("))),
                   pl_says(not_before = rep("na_words", 2L), gone = 1L))
})

test_that("of two runs that stopped, each is asked only as far as it got", {
  lines <- c(pl_made, "if (file.exists('one')) stop('no connection')", pl_note("e"),
             "if (file.exists('two')) stop('the disk is full')", pl_note("g"))
  run <- function(at, ...) pl_halted(stats::setNames(list(""), at), lines, ...)
  # An error is known by the statement it stopped.
  expect_identical(pl_compared(run("one", run("one"))), pl_says())
  expect_identical(pl_compared(run("two", run("one"))), pl_says(not_before = c("error", "na_words"), gone = 1L))
  expect_identical(pl_compared(run("one", run("two"))), pl_says(new = "error", open = 2L))
  # So is one that the script took.
  tried <- paste0("try(source('", c("b.R", "c.R"), "'), silent = TRUE)")
  caught <- function(bad, ...) {
    files <- list(b.R = c("x <- 1", if (bad == "b") "stop('no')"), c.R = c("y <- 1", if (bad == "c") "stop('no')"))
    pl_run_on(files, c(lines[[1L]], tried), ...)
  }
  expect_identical(pl_compared(caught("b", caught("b"))), pl_says())
  expect_identical(pl_compared(caught("c", caught("b"))), pl_says(new = "error_caught", gone = 1L))
})

# The audit of lines that a session runs one after the other: what audit_on()
# sets up in one, without the session. Under Rscript it ends at the first
# error, with everything around it still open, or at `error`. If `lost` is
# given, an error option lets errors pass, and of that statement there is one. In
# a `console` they pass, too. The data of the run are lower by `less`.
pl_session <- function(exprs, error = NULL, baseline = NULL, lost = NULL, less = 0L, console = FALSE) {
  force(baseline)
  on.exit(pl_end(), add = TRUE)
  # An error that says the same as the last one of the session is no news.
  try(stop("another session"), silent = TRUE)
  env <- pl_env()
  env$less <- less
  s <- tidyaudit:::.pl_start("night", mode = "tags", env = env, opts = tidyaudit:::.pl_opts(), baseline = baseline)
  s$quiet <- TRUE
  tidyaudit:::.pl_script_begin(s, if (console) "<session>" else "night.R", n_stmts = NA_integer_)
  tidyaudit:::.pl_stmt_begin(s)
  s$callback <- TRUE
  if (!console) {
    s$watch_exit <- TRUE
    s$errmsg <- geterrmessage()
    s$watch_errors <- TRUE
    tidyaudit:::.pl_watch_exit()
  }
  pass <- console || !is.null(lost)
  # What quit(status = 3) does.
  env$leave <- function() {
    tidyaudit:::.pl_quitting(list(status = 3, runLast = TRUE))
    tidyaudit:::.pl_session_exit(s)
    stop("the session is over")
  }
  # The first line of a session that is audited is the call of audit_on().
  tidyaudit:::.pl_task_callback(quote(audit_on()), NULL, TRUE, FALSE)
  for (e in exprs) {
    if (identical(e, lost)) e <- quote(stop("out of memory"))
    # An error that a try() in the line itself takes is none of the session's.
    stopped <- FALSE
    value <- try(withCallingHandlers(eval(e, env), error = function(cnd) {
      stopped <<- TRUE
      tidyaudit:::.pl_on_error(cnd)
      if (!pass) tidyaudit:::.pl_session_exit(s)
    }), silent = TRUE)
    if (!stopped) {
      tidyaudit:::.pl_task_callback(e, value, TRUE, FALSE)
    } else if (!pass) {
      return(audit_last())
    }
  }
  if (console) return(audit_off())
  if (is.character(error)) try(stop(error), silent = TRUE)
  if (is.null(error)) tidyaudit:::.pl_last()
  tidyaudit:::.pl_session_exit(s)
  audit_last()
}
pl_steps <- expression(
  d <- data.frame(id = 1:4, v = 1:4 - less),
  e <- dplyr::mutate(d, q = ifelse(v > 2, "n/a", "z")),
  g <- dplyr::mutate(d, r = ifelse(v > 2, "n/a", "z"))
)
# A script that makes `b` and `e`, and stops between the two if the data are lower.
pl_half <- c(as.character(pl_steps[1L]), pl_note("b"), "if (less > 0) stop('no connection')", pl_note("e"))

test_that("under Rscript, where the statement that stopped is not on record, the one before it is", {
  run <- pl_session
  steps <- pl_steps
  night <- run(steps[1:2], "no connection")
  expect_true(night$failed)
  expect_true(is.na(night$statements[[length(night$statements)]]$code))
  # An error is one finding, night after night, if it is in the same place or
  # says the same. That it says the same does not mean that the place is.
  expect_identical(pl_compared(run(steps[1:2], "no connection", night)), pl_says())
  expect_identical(pl_compared(run(steps[1:2], "the disk is full", night)), pl_says())
  expect_identical(pl_compared(run(steps, "no connection", night)), pl_says(not_before = "na_words"))
  expect_identical(pl_compared(run(steps, "the disk is full", night)),
                   pl_says(not_before = c("error", "na_words"), gone = 1L))
  expect_identical(pl_compared(run(steps, NULL, night)), pl_says(not_before = "na_words", gone = 1L))
  expect_identical(pl_compared(run(steps[1:2], "no connection", run(steps, NULL))),
                   pl_says(new = "error", open = 1L))
  # Statements that make no table are not on record: the place is known by their
  # number, and is not that of one that is on record, or of a script.
  b <- pl_script(pl_note("b"))
  half <- pl_script(pl_half)
  dir <- pl_dir()
  on.exit(unlink(c(b, half, dir), recursive = TRUE), add = TRUE)
  mute <- quote(k <- 1)
  later <- run(c(steps[1:2], mute), "no connection")
  expect_identical(pl_compared(run(c(steps[1:2], mute), "the disk is full", later)), pl_says())
  expect_identical(pl_compared(run(c(steps[1:2], mute, mute), "the disk is full", later)),
                   pl_says(not_before = "error", gone = 1L))
  expect_identical(pl_compared(run(c(steps[1:2], bquote(source(.(b), local = TRUE))), NULL, later)),
                   pl_says(not_before = "na_words", gone = 1L))
  # The script that stopped is known, and how far it got, and that nothing came
  # after the call of it.
  call <- c(bquote(source(.(half), local = TRUE)), steps[[3L]])
  for (lines in list(call, c(mute, call))) {
    after <- run(lines, NULL, run(call, NULL), less = 3L)
    expect_identical(pl_compared(after), pl_says(new = "error", gone = 1L, open = 2L))
    expect_identical(pl_compared(run(call, NULL, after)),
                     pl_says(new = "na_words", not_before = rep("na_words", 2L), gone = 1L))
  }
  # A statement that was running it when the session ended did not come to its end.
  expect_identical(pl_compared(run(steps[1L], "no table", run(c(steps[[1L]], call[[1L]]), NULL, less = 3L))),
                   pl_says(not_before = "error", open = 1L))
  # Nor did one that had run others before the script that stopped.
  loop <- function(files) {
    bquote({
      for (f in .(files)) source(f, local = TRUE)
      w <- dplyr::mutate(d, w = ifelse(v > 2, "n/a", "z"))
    })
  }
  for (typed in c(FALSE, TRUE)) {
    first <- run(c(steps[[1L]], loop(c(b, half))), NULL, less = 3L, console = typed)
    expect_identical(pl_compared(run(c(steps[[1L]], loop(b)), NULL, first, console = typed)),
                     pl_says(new = "na_words", not_before = "na_words", gone = 1L))
  }
  # Of a statement edited since, right before the one that stopped, it is not
  # known whether it was done. What it made is, by its call: a table that got
  # its name further down, and the turns of a loop.
  parts <- function(k) bquote(parts <- list(t = dplyr::filter(data.frame(id = 1:9), id > 8), k = .(k)))
  named <- run(list(parts(1), quote(t <- parts$t)), NULL)
  expect_identical(pl_codes(named), "filter_most")
  expect_identical(pl_compared(run(list(parts(2)), "no connection", named)), pl_says(new = "error"))
  turns <- quote(for (n in 2:4) {
    if (n + less > 4) stop("no connection")
    one <- dplyr::mutate(data.frame(v = seq_len(n)), z = v + 1)
    all <- dplyr::bind_rows(all, one)
  })
  loop <- function(k, ...) run(list(bquote(k <- data.frame(id = .(k))), quote(all <- NULL), turns), NULL, ...)
  expect_identical(pl_tables(loop(1, loop(2), less = 1L)),
                   c("k only compared", "one only unexamined", "all only unexamined"))
  # A script that failed did not end the line that ran it, and the run got to what
  # was put right after that.
  lines <- c(bquote(try(source(.(half), local = TRUE), silent = TRUE)), steps[[3L]])
  more <- append(lines, quote(x <- dplyr::mutate(d, x = ifelse(v > 2, "n/a", "z"))), 1L)
  expect_identical(pl_compared(run(more, NULL, run(lines, NULL, less = 3L))),
                   pl_says(new = rep("na_words", 3L), not_before = "na_words", gone = 1L))
  expect_identical(pl_compared(run(more, NULL, run(lines, "no connection", less = 3L))),
                   pl_says(new = rep("na_words", 3L), not_before = "na_words", gone = 2L))
  # What one of them wrote is.
  wrote <- c(steps[1:2], quote(saveRDS(d, "x.rds")), quote(saveRDS(d, "x.rds")))
  pl_in_dir(dir, {
    expect_identical(pl_compared(run(wrote, NULL, night)), pl_says(not_before = "written_twice", gone = 1L))
    expect_identical(pl_compared(run(steps[1:2], "no connection", run(wrote, NULL))),
                     pl_says(new = "error", open = 1L))
  })
  # Of a statement that an error option let pass, the one after it is.
  steps[[4L]] <- quote(h <- dplyr::arrange(d, id))
  without <- function(k, ...) run(steps, NULL, lost = steps[[k]], ...)
  expect_identical(pl_compared(without(2L, run(steps, NULL))), pl_says(new = "error_caught", open = 1L))
  expect_identical(pl_compared(run(steps, NULL, without(2L))), pl_says(not_before = "na_words", gone = 1L))
  expect_identical(pl_compared(without(2L, without(2L))), pl_says())
  expect_identical(pl_compared(without(3L, without(2L))),
                   pl_says(new = "error_caught", not_before = "na_words", open = 2L))
  # Where another run ended, one was lost: it is not the one that completed next.
  expect_identical(pl_compared(run(c(steps[[1L]], mute, steps[[4L]]), NULL, run(steps[1L], "no table"), lost = mute)),
                   pl_says(not_before = "error_caught", open = 1L))
  # The statement was taken out: the one that comes next is still the next one.
  expect_identical(pl_compared(run(steps[-2L], NULL, without(2L, less = 3L))), pl_says(new = "na_words", gone = 1L))
  # So is what it ran before the error, which is not what the next one ran.
  turns <- c(bquote(for (f in .(c(half, b))) source(f, local = TRUE)), steps[[3L]])
  after <- run(turns, NULL, run(turns, NULL), lost = TRUE, less = 3L)
  expect_identical(pl_compared(after), pl_says(new = rep("error_caught", 2L), gone = 2L, open = 2L))
  expect_identical(pl_compared(run(turns, NULL, after)),
                   pl_says(new = rep("na_words", 2L), not_before = rep("na_words", 2L), gone = 2L))
  turns <- c(steps[1:2], bquote(source(.(b), local = TRUE)), steps[[3L]])
  after <- run(turns, NULL, run(turns, NULL), lost = steps[[2L]], less = 3L)
  expect_identical(pl_compared(after), pl_says(new = "error_caught", gone = 2L, open = 1L))
  expect_identical(pl_compared(run(turns, NULL, after)),
                   pl_says(new = rep("na_words", 2L), not_before = "na_words", gone = 1L))
})

test_that("of lines that stopped one after the other, a script that failed may be the end of one", {
  half <- pl_script(pl_half)
  other <- pl_script(pl_half)
  b <- pl_script(pl_note("b"))
  k <- pl_script(pl_note("k"))
  call <- function(file) bquote(source(.(file), local = TRUE))
  leaves <- pl_script(c("if (less > 0) leave()", pl_note("l")))
  inner <- pl_script(c(deparse(call(leaves)), pl_note("m")))
  outer <- pl_script(c(pl_note("k"), deparse(call(inner)), pl_note("e")))
  on.exit(unlink(c(half, other, b, k, leaves, inner, outer)), add = TRUE)
  # An error option lets all of them pass, and only the last error is on record.
  said <- function(...) {
    full <- pl_session(c(...), lost = TRUE)
    after <- pl_session(c(...), lost = TRUE, less = 3L, baseline = full)
    c(pl_compared(after)[c("gone", "open")],
      lengths(pl_compared(pl_session(c(...), lost = TRUE, baseline = after))[c("new", "not_before")]))
  }
  both <- function(done, open) list(gone = done, open = open, new = done, not_before = open)
  # The loop stopped in the first script and never came to the second one.
  loop_over <- function(files) bquote(for (f in .(files)) source(f, local = TRUE))
  loop <- loop_over(c(half, b))
  tried <- bquote(try(source(.(other), local = TRUE), silent = TRUE))
  g <- pl_steps[[3L]]
  expect_identical(said(loop, quote(if (less > 0) stop("no table")), g), both(2L, 2L))
  expect_identical(said(loop, call(other), g), both(3L, 3L))
  expect_identical(said(loop, tried, g), both(3L, 3L))
  # So also where nothing completed after that.
  expect_identical(said(loop, call(other)), both(2L, 3L))
  expect_identical(said(loop, call(outer)), both(2L, 5L))
  # One may also have stopped before the line that ran a script and stopped.
  read <- quote(r <- if (less > 0) stop("no table") else dplyr::mutate(d, p = ifelse(v > 2, "n/a", "z")))
  expect_identical(said(pl_steps[[1L]], read, call(half), g), both(2L, 2L))
  # A script that did not fail is the end of no line: one was put after it.
  first <- pl_session(c(pl_steps[[1L]], loop_over(c(b, half))), lost = TRUE, less = 3L)
  expect_identical(pl_compared(pl_session(c(pl_steps[[1L]], loop_over(c(b, k, half))), baseline = first)),
                   pl_says(new = rep("na_words", 3L), not_before = "na_words", gone = 1L))
  # The line of a script that was still running when the session ended is not on
  # record, and is not the one that stopped further on in the other run.
  lines <- c(pl_steps[[1L]], call(outer))
  expect_identical(pl_compared(pl_session(lines, "no table", baseline = pl_session(lines, less = 3L))),
                   pl_says(new = "na_words", not_before = c("error", rep("na_words", 3L)), gone = 1L))
  # One that is on record belongs to its own script, also right before another.
  writeLines(deparse(bquote(for (f in .(c(half, b))) try(source(f, local = TRUE), silent = TRUE))), inner)
  expect_identical(said(call(inner)), both(2L, 1L))
})

test_that("in a console, a script that stopped is the end of the line that ran it", {
  half <- pl_script(pl_half)
  other <- pl_script(pl_half)
  b <- pl_script(pl_note("b"))
  on.exit(unlink(c(half, other, b)), add = TRUE)
  said <- function(lines, typed = lines) {
    full <- pl_session(lines, console = TRUE)
    after <- pl_session(typed, console = TRUE, baseline = full, less = 3L)
    expect_false(after$failed)
    list(now = pl_compared(after), then = pl_compared(pl_session(lines, console = TRUE, baseline = after)))
  }
  both <- function(gone, open, stops = 1L) {
    words <- function(n) rep("na_words", n)
    list(now = pl_says(new = rep("error_caught", stops), gone = gone, open = open),
         then = pl_says(new = words(gone), not_before = words(open), gone = stops))
  }
  call <- function(file) bquote(source(.(file), local = TRUE))
  # The session went on with something else: `g` was made, `e` was not.
  lines <- c(pl_steps[[1L]], call(half), pl_steps[[3L]])
  expect_identical(said(lines), both(gone = 2L, open = 1L))
  # Or it did not go on.
  expect_identical(said(lines, lines[1:2]), both(gone = 1L, open = 2L))
  # The rest of a loop is lost with it, also when another script stopped next.
  loop <- bquote(for (f in .(c(half, b))) source(f, local = TRUE))
  expect_identical(said(c(loop, pl_steps[[3L]])), both(gone = 2L, open = 2L))
  # The next line did not run it, whatever it says.
  for (line in c(bquote(there <- data.frame(v = file.exists(.(half)))), quote(from <- data.frame(source = 1)))) {
    expect_identical(said(c(loop, line, pl_steps[[3L]])), both(gone = 2L, open = 2L))
  }
  try_it <- bquote(try(source(.(other), local = TRUE), silent = TRUE))
  expect_identical(said(c(loop, try_it, pl_steps[[3L]])), both(gone = 3L, open = 3L, stops = 2L))
  # But not if the line that completed runs it by its name: that one ran it last.
  taken <- bquote({ try(source(.(half), local = TRUE), silent = TRUE); .(pl_steps[[3L]]) })
  expect_identical(said(c(pl_steps[[1L]], taken)), both(gone = 2L, open = 1L))
  expect_identical(said(c(pl_steps[[1L]], taken), c(pl_steps[[1L]], call(half), taken)),
                   both(gone = 2L, open = 1L, stops = 2L))
  # The line that comes next did not run it, and is asked about what it did.
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  writeLines(c(pl_note("b"), pl_halt), b)
  lines <- c(pl_steps[[1L]], call(b),
             quote(e <- if (less > 0) dplyr::select(d, v) else dplyr::mutate(d, y = ifelse(v > 2, "n/a", "z"))),
             pl_steps[[3L]])
  pl_in_dir(dir, {
    full <- pl_session(lines, console = TRUE, less = 3L)
    file.create("halt")
    stopped <- pl_session(lines, console = TRUE, less = 3L)
    expect_identical(pl_compared(pl_session(lines, console = TRUE, baseline = full)),
                     pl_says(new = c("error_caught", "na_words", "na_words", "na_words")))
    expect_identical(pl_compared(pl_session(lines, console = TRUE, baseline = stopped)),
                     pl_says(new = c("na_words", "na_words", "na_words")))
  })
  # What was put before the line that stopped is new.
  first <- pl_session(c(pl_steps[[1L]], call(half)), console = TRUE, less = 3L)
  expect_identical(pl_compared(pl_session(c(pl_steps[c(1L, 3L)], call(half)), console = TRUE, baseline = first)),
                   pl_says(new = rep("na_words", 2L), not_before = "na_words", gone = 1L))
  # A script that another one ran is no line of the console, and what was put
  # after the call of it is new.
  outer <- pl_script("")
  on.exit(unlink(outer), add = TRUE)
  inside <- function(lines, ...) {
    writeLines(lines, outer)
    pl_session(list(call(outer)), console = TRUE, ...)
  }
  lines <- c(paste(deparse(try_it), collapse = " "), as.character(pl_steps[3L]))
  first <- inside(lines, less = 3L)
  expect_identical(pl_compared(inside(append(lines, pl_note("x"), 1L), baseline = first)),
                   pl_says(new = rep("na_words", 3L), not_before = "na_words", gone = 1L))
})

test_that("a session that ended in a sourced script did not get to what follows the call", {
  skip_on_cran()
  if (!is.null(asNamespace("tidyaudit")$.__DEVTOOLS__)) skip_if_not_installed("pkgload")
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  writeLines(c("d <- data.frame(v = 1:4)", pl_note("a"), pl_halt, pl_note("b")), file.path(dir, "step.R"))
  writeLines(c("tidyaudit::audit_on(quiet = TRUE, baseline = earlier)", "source('step.R')", pl_note("e"), "done()"),
             file.path(dir, "main.R"))
  night <- function(name, earlier) {
    pl_rscript(c(sprintf("setwd('%s')", dir), sprintf("earlier <- %s", earlier),
                 sprintf("done <- function() saveRDS(tidyaudit::audit_off(), '%s')", name),
                 "options(error = quote({ done(); quit(status = 1) }))", "source('main.R')"))
    readRDS(file.path(dir, name))
  }
  expect_false(night("full.rds", "NULL")$failed)
  file.create(file.path(dir, "halt"))
  expect_identical(pl_compared(night("stopped.rds", "'full.rds'")), pl_says(new = "error", open = 2L))
})

test_that("what is found at no step in particular is known by its statement", {
  out <- "readr::write_csv(d, 'a.csv')"
  lines <- c("d <- read.csv('a.csv')", "d$v <- d$v + 1", pl_halt, "r <- sample(3)", "warning('careful')", out,
             "k <- read.csv(file.path(getwd(), 'b.csv'))", "setwd('.')")
  skip_if_not_installed("readr")
  run <- function(halt, ..., lines. = lines) {
    pl_halted(list(a.csv = c("id,v", "1,1", "2,2"), b.csv = c("id,v", "1,1")), lines., ..., halt = halt)
  }
  late <- c("absolute_paths", "raw_overwritten", "setwd", "types_guessed", "unseeded_random", "warning")
  for (values in c(TRUE, FALSE)) {
    full <- run(FALSE, values = values)
    expect_true(all(late %in% pl_codes(full)))
    after <- run(TRUE, full, values = values)
    expect_identical(pl_compared(after), pl_says(new = "error", open = 2L))
    before <- run(FALSE, run(TRUE, values = values), values = values)
    expect_identical(pl_compared(before), pl_says(not_before = late, gone = 1L))
  }
  # Before the stop they are new, or gone.
  early <- lines[c(1L, 2L, 4:6, 8L, 3L)]
  for (values in c(TRUE, FALSE)) {
    with <- run(TRUE, lines. = early, values = values)
    without <- run(TRUE, lines. = lines[1:3], values = values)
    expect_identical(pl_compared(run(TRUE, without, lines. = early, values = values)),
                     pl_says(new = c("raw_overwritten", "setwd", "unseeded_random", "warning")))
    expect_identical(pl_compared(run(TRUE, with, lines. = lines[1:3], values = values)), pl_says(gone = 2L))
  }
})

test_that("a script that was edited around the stop is asked where the two runs still agree", {
  halt <- "x <- log(stop('no'))"
  cut <- function(lines, ...) pl_halted(list(), lines, ...)
  said <- function(first, second) pl_compared(cut(second, cut(first)))
  # A step that was added before the statement that stopped, which is still
  # there, or between two that the runs have in common.
  expect_identical(said(c(pl_made, halt), c(pl_made, pl_note("e"), "x <- log(stop('no'))")), pl_says(new = "na_words"))
  expect_identical(said(c(pl_made, pl_note("a"), "b <- 'one'", halt),
                        c(pl_made, pl_note("a"), pl_note("e"), "b  <- \"one\" # 1", "x <- 2", pl_note("g"))),
                   pl_says(new = "na_words", not_before = "na_words", gone = 1L))
  # The statement that stopped was repaired: what it does now was not checked.
  expect_identical(said(c(pl_made, halt), c(pl_made, pl_note("e"), pl_note("g"))),
                   pl_says(not_before = rep("na_words", 2L), gone = 1L))
  # One that was taken out was reached by the run that had it.
  expect_identical(said(c(pl_made, pl_note("e"), "b <- 1", pl_note("g")), c(pl_made, "b <- 1", halt)),
                   pl_says(new = "error", gone = 1L, open = 1L))
  # Tables that the edited statement still makes are compared.
  audit <- cut(c(pl_made, "d <- dplyr::filter(d, v > 0)", halt, "d <- dplyr::filter(d, v > 3)"),
               cut(c(pl_made, "d <- dplyr::filter(d, v > 0.5)", "x <- log(stop('never'))")))
  expect_identical(pl_tables(audit), c("d first compared", "d last compared"))
  # One that another verb makes there now is not.
  audit <- cut(c(pl_made, "d <- dplyr::filter(d, v > 2)", halt),
               cut(c(pl_made, "d <- dplyr::mutate(d, z = v)", "d <- dplyr::arrange(d, v)")))
  expect_identical(pl_tables(audit), c("d reached compared", "d last unexamined"))
  two <- function(...) sprintf(c("a <- dplyr::filter(d, v > %s)", "b <- dplyr::filter(d, v > %s)"), c(...))
  audit <- cut(c(pl_made, rev(two(0.1, 0.2)), "x <- 1"), cut(c(pl_made, two(0.3, 0.4), halt)))
  expect_identical(pl_tables(audit), c("d only compared", "b only compared", "a only compared"))
})

test_that("a step left over from before the stop does not stand for one after it", {
  data <- function(txt, v) list(a.csv = c("id,txt,v", paste(c(NA, 2:8), c("a", txt, letters[3:8]), v, sep = ",")))
  read <- "d <- read.csv('a.csv')"
  cut <- c(read, "x <- dplyr::filter(d, v > 0)", "y <- log(stop('no'))")
  whole <- c(read, "y <- 3", "z <- dplyr::filter(d, id > 6)")
  files <- data("b", 1:8)
  expect_identical(pl_compared(pl_halted(files, whole, pl_halted(files, cut))),
                   pl_says(not_before = c("filter_most", "filter_na"), gone = 1L))
  expect_identical(pl_compared(pl_halted(files, cut, pl_halted(files, whole))),
                   pl_says(new = c("error", "filter_none"), open = 1L))
  # A table that goes by another name now, or was read by another function, is
  # still the same one.
  renamed <- c("raw <- read.table('a.csv', header = TRUE, sep = ',')", "w <- dplyr::filter(raw, v > 0)", "y <- 3")
  words <- data("n/a", c(-5:0, 7:8))
  expect_identical(pl_compared(pl_halted(words, renamed, pl_halted(files, cut))),
                   pl_says(new = c("filter_most", "na_words"), gone = 1L))
  expect_identical(pl_compared(pl_halted(files, cut, pl_halted(words, renamed))),
                   pl_says(new = c("error", "filter_none"), gone = 1L))
  twice <- list(a.csv = files$a.csv[c(1:9, 9L)])
  expect_identical(pl_compared(pl_halted(twice, c(read, "k <- dplyr::distinct(d)"),
                                         pl_halted(files, c(read, "u <- dplyr::distinct(d)", cut[[3L]])))),
                   pl_says(new = c("distinct", "duplicate_rows"), gone = 1L))
  # One of the same name that was read from another file is compared. What was
  # found in it is known to be new by a statement after it that both runs have.
  names(words) <- "b.csv"
  other <- function(...) pl_halted(words, c("d <- read.csv('b.csv')", ...), pl_halted(files, c(read, ..., cut[[3L]])))
  expect_identical(pl_tables(other()), "d only compared")
  expect_identical(pl_compared(other()), pl_says(not_before = "na_words", gone = 1L))
  expect_identical(pl_compared(other("n <- nrow(d)")), pl_says(new = "na_words", gone = 1L))
})

test_that("a run that fell short is asked at the same place, not at one like it", {
  tried <- "try(source('b.R'), silent = TRUE)"
  cases <- list(
    "a script that is run twice" = list(
      c(pl_made, "for (k in c(3, 1)) try(source('b.R'), silent = TRUE)"), "error_caught", "na_words",
      b.R = c(paste("if (k == 3)", pl_halt), "r <- dplyr::filter(d, v == k)", pl_note("r", "r")),
      tables = c("d only compared", "r first unexamined", "r last compared")),
    "a line that stands in it, too" = list(
      c(pl_made, tried, "d <- dplyr::filter(d, v > 0)", "f <- dplyr::arrange(d, id)"), "error_caught", "na_words",
      b.R = c(pl_halt, "d <- dplyr::filter(d, v > 0)", pl_note("e")),
      tables = c("d first compared", "d last compared", "f only compared", "e unexamined")),
    "a step that only the data of the stopped run needed" = list(
      c(pl_made, "if (file.exists('halt')) d <- dplyr::arrange(d, id)", pl_halt, pl_note("d")), "error", "na_words",
      tables = c("d reached compared", "d last unexamined")),
    "a file written in it, and written again" = list(
      c(pl_made, tried, "saveRDS(d, 'x.rds')"), "error_caught", "written_twice",
      b.R = c(pl_halt, "saveRDS(d, 'x.rds')")),
    "a file read in it, and written over" = list(
      c(pl_made, tried, "write.csv(d, 'a.csv')"), "error_caught", c("raw_overwritten", "types_guessed"),
      b.R = c(pl_halt, "k <- read.csv('a.csv')"), a.csv = c("id,v", "1,1"))
  )
  for (name in names(cases)) {
    case <- cases[[name]]
    files <- case[setdiff(names(case), c("", "tables"))]
    run <- function(halt, ...) pl_halted(files, case[[1L]], ..., halt = halt)
    after <- run(TRUE, run(FALSE))
    before <- run(FALSE, run(TRUE))
    expect_identical(pl_compared(after), pl_says(new = case[[2L]], open = 1L), label = paste(name, "after"))
    expect_identical(pl_compared(before), pl_says(not_before = case[[3L]], gone = 1L), label = paste(name, "before"))
    if (length(case$tables)) {
      expect_setequal(pl_tables(after), case$tables)
      expect_setequal(pl_tables(before), case$tables)
    }
  }
})

test_that("a finding that needs the name of a table is asked about where it had got one", {
  # What says that a key is not unique, or that a table is still grouped, is
  # looked at when the table gets its name, which can be long after it was made.
  made <- "parts <- lapply(1:2, function(k) data.frame(id = c(k, k, 9), v = 1:3))"
  grouped <- c("grouped <- function(k) data.frame(id = c(k, k, 9), v = 1:3) |> dplyr::group_by(id)",
               "parts <- lapply(1:2, function(k) dplyr::mutate(grouped(k), w = v + 1))")
  said <- function(lines, ..., other = lines) {
    run <- function(halt, ...) pl_halted(list(), if (halt) lines else other, ..., halt = halt)
    list(pl_compared(run(TRUE, run(FALSE, ...), ...)), pl_compared(run(FALSE, run(TRUE, ...), ...)))
  }
  open <- function(code) list(pl_says(new = "error", open = 1L), pl_says(not_before = code, gone = 1L))
  known <- list(pl_says(new = "error"), pl_says(gone = 1L))
  twice <- "d <- data.frame(id = c(1, 1), v = 1:2)"
  expect_identical(said(c(made, pl_halt, "a <- parts[[1]]"), keys = list(a = "id")), open("key_invalid"))
  expect_identical(said(c(made, "a <- parts[[1]]", pl_halt), keys = list(a = "id")), known)
  expect_identical(said(c(twice, pl_halt, "k <- d"), keys = list(k = "id")), open("key_invalid"))
  expect_identical(said(c(twice, "k <- d", pl_halt), keys = list(k = "id")), known)
  expect_identical(said(c(grouped, pl_halt, "a <- parts[[1]]")),
                   list(known[[1L]], pl_says(not_before = "still_grouped", gone = 1L)))
  expect_identical(said(c(grouped, "a <- parts[[1]]", pl_halt)), known)
  # It had got one in a statement that stopped after that, and here it had got
  # another name. That a later table has the name, too, says nothing of it.
  block <- c("{", "a <- data.frame(id = if (file.exists('halt')) 1:2 else c(1, 1), v = 1:2)", pl_halt, "}")
  expect_identical(said(block, keys = list(a = "id")),
                   list(pl_says(new = "error", gone = 1L), pl_says(new = c("constant", "key_invalid"), gone = 1L)))
  lines <- c("parts <- list(dplyr::arrange(data.frame(id = c(1, 1), v = 1:2), v))", "b <- parts[[1]]",
             "z <- 1", pl_halt)
  other <- c(sub("b", "a", lines, fixed = TRUE), "a <- data.frame(id = 1:3)")
  expect_identical(said(lines, keys = list(a = "id"), other = other),
                   list(pl_says(new = "error", gone = 1L), pl_says(new = "key_invalid", gone = 1L)))
  # What does not need the name is known of the table without it, and of the
  # right one: here it is the second one that gets a name.
  typed <- sprintf("parts <- list(a = %s, b = %s)", "dplyr::filter(data.frame(id = 1:9), id > 0)",
                   "dplyr::filter(data.frame(id = 1:9), id > 8)")
  lines <- c(typed, pl_halt, "b <- parts$b")
  expect_identical(said(lines), known)
  expect_identical(said(lines, other = sub("id > 0", "id > -1", lines, fixed = TRUE)), known)
  # Nor is it known by the later table that it went into, if only one of the
  # runs has that.
  loop <- c("d <- data.frame(id = 1:6, g = rep(1:3, each = 2), v = 1:6)", "all <- list()", "for (k in 1:3) {",
            "  p <- dplyr::mutate(dplyr::filter(d, g == k), w = ifelse(v == 1, 'n/a', 'z'))",
            "  all[[k]] <- dplyr::summarise(p, n = dplyr::n())", "}")
  expect_identical(said(c(loop, pl_halt, "all <- dplyr::bind_rows(all)")), known)
  expect_identical(said(c(loop, sprintf("all <- dplyr::bind_rows(all, %s)", pl_halt))), known)
})

test_that("an edit around the stop leaves open what it changed, and no more", {
  halt <- "x <- log(stop('no'))"
  data <- c("txt,v", "a,1", "n/a,2", "c,3", "c,3")
  cut <- function(lines, ...) pl_halted(list(a.csv = data, b.csv = data), lines, ...)
  said <- function(first, second) pl_compared(cut(second, cut(first)))
  # That a later statement begins like the one that stopped does not make it
  # that one, and what is before it was not got to.
  expect_identical(said(c(pl_made, halt), c(pl_made, pl_note("e"), "x <- 2", pl_note("g"))),
                   pl_says(not_before = rep("na_words", 2L), gone = 1L))
  expect_identical(said(c(pl_made, pl_note("e"), "x <- 2", pl_note("g")), c(pl_made, halt)),
                   pl_says(new = "error", open = 2L))
  # What the stopped run did find in a statement that is another one now is
  # neither new nor gone: the table was read by another function,
  read <- "d <- read.csv('a.csv')"
  table <- "raw <- read.table('a.csv', header = TRUE, sep = ',')"
  table <- c(table, "y <- 3", pl_note("g", "raw"))
  expect_identical(said(table, c(read, halt)), pl_says(new = "error", open = 1L))
  expect_identical(said(c(read, halt), table), pl_says(not_before = "na_words", gone = 1L))
  # or one statement was split in two, of which the second one may have stopped.
  whole <- "d <- read.csv('a.csv') |> dplyr::distinct() |> dplyr::filter(v > 1)"
  split <- c("d <- read.csv('a.csv') |> dplyr::distinct()", "d <- dplyr::filter(d, v > 1)")
  expect_identical(said(c(whole, "y <- 3"), c(split, halt)), pl_says(new = "error"))
  expect_identical(said(c(split, halt), c(whole, "y <- 3")), pl_says(gone = 1L))
  whole <- c("k <- 1", "z <- 2", "d <- read.csv('a.csv') |> dplyr::filter(v > 1)")
  split <- c("k <- 1", "raw <- read.csv('a.csv')", "d <- dplyr::filter(raw, v > stop('no'))")
  expect_identical(said(whole, split), pl_says(new = "error"))
  expect_identical(said(split, whole), pl_says(gone = 1L))
  # A step that does something else is not the same one.
  expect_identical(said(c("d <- read.csv('a.csv') |> unique()", halt),
                        c("d <- read.csv('a.csv') |> dplyr::filter(v > 2)", "y <- 3")),
                   pl_says(not_before = "filter_most", gone = 1L))
  # Nor is one that is told something else: it may have been put there since.
  expect_identical(said(c(pl_made, "e <- dplyr::filter(d, v > 1)", halt),
                        c(pl_made, "e <- dplyr::filter(d, v > 3)", "y <- 3")),
                   pl_says(not_before = "filter_most", gone = 1L))
  # Nor is one that makes a table of the same name, if there are several.
  made <- c("d <- data.frame(id = 1:4, day = 1:4, v = 1:4)", "r <- data.frame(id = 1:4, rate = c(1, 2, 3, NA))")
  rest <- c("d <- dplyr::mutate(d, v = v * rate)", "e <- dplyr::count(d, id)")
  broken <- cut(c(made, "d <- dplyr::mutate(d, day = day + 1L)", "d <- dplyr::left_join(d, r, by = 'ID')", rest))
  mended <- c(made, "d <- dplyr::left_join(d, r, by = 'id')", rest)
  after <- cut(mended, broken)
  expect_identical(pl_compared(after), pl_says(not_before = "coercion_na", gone = 1L))
  expect_identical(pl_tables(after), c("d reached compared", "d last unexamined", "r only compared", "e unexamined"))
  # Nor is what stands in the place of the line that stopped now, if that does
  # not even begin in the same way.
  expect_identical(said("e <- { d <- read.csv('a.csv'); stop('no') }", c("k <- read.csv('b.csv')", "y <- 3")),
                   pl_says(not_before = c("duplicate_rows", "na_words", "types_guessed"), gone = 3L))
  # The line that failed was repaired, and the next one fails.
  expect_identical(said(c(pl_made, "x <- log(stop('no'))", pl_note("e"), "y <- log(stop('never'))"),
                        c(pl_made, "x <- log(1)", pl_note("e"), "y <- log(stop('never'))")),
                   pl_says(not_before = c("error", "na_words"), gone = 1L))
})

test_that("a script without a statement on record has its place among the others", {
  # The main script itself could not be read as R code: nothing was looked at.
  broken <- "k <- ("
  whole <- c(pl_made, pl_note("e"))
  main <- function(lines, ...) pl_halted(list(), lines, ...)
  expect_identical(pl_compared(main(c(whole, broken), main(whole))), pl_says(new = "error", open = 1L))
  expect_identical(pl_compared(main(whole, main(c(whole, broken)))), pl_says(not_before = "na_words", gone = 1L))
  # One of several, which the main script goes on without. It is told apart from
  # another of the same name, and from the ones that are run before and after it.
  run <- function(files, lines, baseline = NULL) {
    dir <- pl_dir()
    on.exit(unlink(dir, recursive = TRUE), add = TRUE)
    for (name in names(files)) {
      dir.create(file.path(dir, dirname(name)), showWarnings = FALSE)
      writeLines(files[[name]], file.path(dir, name))
    }
    pl_in_dir(dir, pl_run(c(pl_made, lines), baseline = baseline))
  }
  files <- list("one/run.R" = c(pl_note("a"), "k <- 'source'"), "two/run.R" = pl_note("e"),
                three.R = pl_note("g"), four.R = "k <- 1")
  each <- sprintf("try(source('%s'), silent = TRUE)", names(files))
  loop <- c("for (p in c('one/run.R', 'two/run.R', 'three.R')) try(source(p), silent = TRUE)", each[[4L]])
  for (lines in list(each, loop)) {
    first <- run(replace(files, "two/run.R", list(c(pl_note("e"), broken))), lines)
    expect_identical(pl_compared(run(files, lines, first)), pl_says(not_before = "na_words", gone = 1L))
    expect_identical(pl_compared(run(replace(files, "one/run.R", list(c(files[[1L]], pl_note("b")))), lines, first)),
                     pl_says(new = "na_words", not_before = "na_words", gone = 1L))
    # An error is known by its script.
    expect_identical(pl_compared(run(replace(files, "three.R", list(broken)), lines, first)),
                     pl_says(new = "error_caught", not_before = "na_words", gone = 1L, open = 1L))
  }
  # The statement that has its name ran it: in a call of source(), or else of a
  # function that does the same. Another may only ask for the file, and one that
  # has the name of another script did not run it.
  given <- function(lines, careful, ...) {
    suppressWarnings(pl_halted(list(b.R = broken, c.R = "k <- 1"),
                               c(paste("careful <-", careful), lines, "v <- 1"), ...))
  }
  does <- "{ try(%s, silent = TRUE); if (careful) warning('careful') }"
  for (lines in list(c("go <- function(file) source(file)", sprintf(does, "go('b.R')")),
                     c("there <- file.exists('b.R')", sprintf(does, "source('b.R')")),
                     c("source('c.R')", sprintf(does, "source(dir(pattern = '^b'))")))) {
    expect_identical(pl_compared(given(lines, TRUE, given(lines, FALSE))), pl_says(not_before = "warning"))
  }
  # Without its name, it is the one that ran it in the other run.
  steps <- list(clean.R = pl_note("a"), model.R = pl_note("e"))
  half <- replace(steps, "clean.R", list(broken))
  go <- c("go <- function(step) source(paste0(step, '.R'))", "try(go('clean'), silent = TRUE)", "go('model')")
  expect_identical(pl_compared(run(steps, go, run(half, go))), pl_says(not_before = "na_words", gone = 1L))
  expect_identical(pl_compared(run(half, go, run(steps, go))), pl_says(new = "error_caught", open = 1L))
  # If that one does not say so either, there is no doubt about what the run did
  # before the others, or after it.
  model <- go[c(1L, 3L)]
  first <- run(half, c(model, "v <- 1", go[[2L]]))
  expect_identical(pl_compared(run(half, c(model, pl_note("x"), "v <- 1"), first)),
                   pl_says(new = "na_words", gone = 1L))
  expect_identical(pl_compared(run(half, c(model, go[[2L]], pl_note("x")), run(half, c(model, go[[2L]])))),
                   pl_says(new = "na_words"))
  # It was run before the next one that has any, whatever may have run it later.
  lines <- c(loop[[1L]], "for (p in dir(pattern = '^four')) try(source(p), silent = TRUE)")
  first <- run(replace(files, "two/run.R", list(c(pl_note("e"), broken))), lines)
  expect_identical(pl_compared(run(files, lines, first)), pl_says(not_before = "na_words", gone = 1L))
  # One that does nothing may be the last of those that one statement ran.
  parts <- list(b.R = pl_note("b"), none.R = "# nothing yet", c.R = pl_note("c"))
  lines <- c(pl_made, "for (f in c('b.R', 'none.R')) source(f)", pl_note("e"),
             "for (f in dir(pattern = '^c')) source(f)")
  first <- pl_halted(parts, append(lines, pl_halt, 2L), halt = TRUE)
  expect_identical(pl_compared(pl_halted(parts, lines, first)), pl_says(not_before = rep("na_words", 2L), gone = 1L))
  # Or was run by the one that stopped, which is not on record under Rscript.
  b <- pl_script(pl_note("b"))
  k <- pl_script("k <- 1")
  none <- pl_script("# nothing yet")
  on.exit(unlink(c(b, k, none)), add = TRUE)
  with_it <- function(file, line) bquote({ source(.(file), local = TRUE); .(line) })
  ends <- function(last) c(pl_steps[[1L]], bquote(source(.(b), local = TRUE)), with_it(none, last))
  expect_identical(pl_compared(pl_session(ends(pl_steps[[3L]]), baseline = pl_session(ends(quote(stop("no")))))),
                   pl_says(not_before = "na_words", gone = 1L))
  # The one that has its name ran it, also when it was edited since: it came after
  # one that an error option let pass, whatever may have run it before that.
  lines <- append(ends(pl_steps[[3L]]), with_it(k, pl_steps[[2L]]), 2L)
  edited <- replace(lines, 4L, list(with_it(none, quote(g <- dplyr::arrange(d, id)))))
  expect_identical(pl_compared(pl_session(edited, lost = lines[[3L]], baseline = pl_session(lines))),
                   pl_says(new = "error_caught", open = 2L))
})

test_that("a script that could not be read as R code is known by the line that ran it", {
  steps <- pl_steps
  b <- pl_script("")
  k <- pl_script(pl_note("k"))
  half <- pl_script(pl_half)
  outer <- pl_script(c(pl_note("k"), deparse(bquote(source(.(b), local = TRUE))), pl_note("e")))
  on.exit(unlink(c(b, k, half, outer)), add = TRUE)
  # `bad` is a line in the middle of it.
  broken <- "b <- ("
  run <- function(lines, bad = NULL, baseline = NULL, ...) {
    force(baseline)
    writeLines(c(as.character(steps[1L]), pl_note("a"), bad, pl_note("b")), b)
    pl_session(lines, baseline = baseline, ...)
  }
  # In the run that had it the data are lower, so what was found where it got to
  # is gone, or new in the run after it.
  said <- function(lines, ...) {
    after <- run(lines, broken, baseline = run(lines, ...), less = 3L, ...)
    list(now = pl_compared(after), then = pl_compared(run(lines, baseline = after, ...)))
  }
  both <- function(error, gone, open) {
    words <- function(n) rep("na_words", n)
    list(now = pl_says(new = error, gone = gone, open = open),
         then = pl_says(new = words(gone), not_before = words(open), gone = length(error)))
  }
  call <- function(file) bquote(source(.(file), local = TRUE))
  tried <- function(line) bquote(try(.(line), silent = TRUE))
  # Under Rscript it stopped the run, and every script that it was run from.
  expect_identical(said(c(steps[1:2], call(b), steps[[3L]])), both("error", gone = 1L, open = 3L))
  expect_identical(said(c(steps[1:2], call(outer), steps[[3L]])), both("error", gone = 2L, open = 4L))
  # What was put before it all since is new.
  x <- quote(x <- dplyr::mutate(data.frame(v = 3 - less), x = ifelse(v > 2, "n/a", "z")))
  first <- run(c(steps[1:2], call(b)), broken)
  expect_identical(pl_compared(run(c(x, steps[1:2], call(b)), baseline = first)),
                   pl_says(new = "na_words", not_before = rep("na_words", 2L), gone = 1L))
  # Another line that stopped a run after the same ones is not the one that ran it.
  other <- c(steps[1:2], quote(stop("no connection")))
  another <- pl_says(not_before = "error", open = 1L)
  expect_identical(pl_compared(run(other, baseline = first)), another)
  expect_identical(pl_compared(run(c(steps[1:2], call(b)), broken, baseline = run(other))), another)
  # It was put right, and the next run stopped further on in it. Both had done the
  # line before, which wrote the same file again in the first one.
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  wrote <- c(steps[[1L]], quote(saveRDS(d, "x.rds")), quote(saveRDS(d, if (less > 0) "x.rds" else "y.rds")), call(b))
  pl_in_dir(dir, {
    expect_identical(pl_compared(run(wrote, "stop('no')", baseline = run(wrote, broken, less = 3L))),
                     pl_says(not_before = c("error", "na_words"), gone = 2L))
  })
  # An error option had let the first one go on, to lines that this one never saw.
  first <- run(c(call(b), steps[1:2]), broken, lost = TRUE)
  expect_identical(pl_compared(run(c(call(b), steps[1:2]), "stop('no')", baseline = first)),
                   pl_says(not_before = c("error", "na_words"), gone = 1L, open = 2L))
  # Or the run went on, as it always does in a console. A later line that asks for
  # the file is not the one that ran it.
  asks <- bquote(there <- data.frame(v = file.exists(.(b))))
  for (console in c(FALSE, TRUE)) for (line in c(if (console) call(b), tried(call(b)))) {
    label <- paste(deparse(line)[[1L]], if (console) "in a console")
    expect_identical(said(c(steps[1:2], line, steps[[3L]]), console = console),
                     both("error_caught", gone = 2L, open = 2L), label = label)
    expect_identical(said(c(steps[1:2], line, steps[[3L]], asks), console = console),
                     both("error_caught", gone = 2L, open = 2L), label = label)
    expect_identical(said(c(x, line), console = console),
                     both("error_caught", gone = 1L, open = 2L), label = label)
    expect_identical(said(c(line, steps[1:2]), console = console),
                     both("error_caught", gone = 1L, open = 2L), label = label)
    expect_identical(said(c(steps[1:2], line, call(k), steps[[3L]]), console = console),
                     both("error_caught", gone = 3L, open = 2L), label = label)
  }
  # Two of them in one session.
  writeLines(c(pl_note("k"), "if (less > 0) stop('no connection')", pl_note("l")), k)
  expect_identical(said(c(call(b), steps[1:2], call(k), steps[[3L]]), console = TRUE),
                   both(rep("error_caught", 2L), gone = 3L, open = 3L))
  # Nor are the statements of one that is read in another encoding on record. What
  # it made before it stopped is.
  line <- tried(bquote(source(.(half), local = TRUE, encoding = "UTF-8")))
  for (console in c(FALSE, TRUE)) {
    expect_identical(said(c(steps[[1L]], line, steps[[3L]]), console = console),
                     both(character(), gone = 2L, open = 1L), label = paste("console", console))
  }
  # If it did not stop, the run got to what was put after it since.
  lines <- c(steps[[1L]], line, steps[2:3])
  first <- run(c(lines, call(b)), broken)
  expect_identical(pl_compared(run(append(lines, x, 2L), baseline = first)), pl_says(new = "na_words", gone = 1L))
  # One that another script ran is no line of the console: what was put after it
  # there is new.
  writeLines(deparse(tried(call(b))), outer)
  first <- run(list(call(outer)), broken, console = TRUE)
  writeLines(c(deparse(tried(call(b))), deparse(x)), outer)
  expect_identical(pl_compared(run(list(call(outer)), broken, baseline = first, console = TRUE)),
                   pl_says(new = "na_words"))
})

test_that("a script that left nothing on record may have been run by a line that was lost", {
  steps <- pl_steps
  b <- pl_script("")
  m <- pl_script(pl_note("m"))
  half <- pl_script(pl_half)
  none <- pl_script("# nothing yet")
  call <- function(file) bquote(source(.(file), local = TRUE))
  tried <- function(line) bquote(try(.(line), silent = TRUE))
  outer <- pl_script(c(deparse(call(none)), pl_note("k"), "if (less > 0) stop('no k')", deparse(call(m))))
  on.exit(unlink(c(b, m, half, none, outer)), add = TRUE)
  # `b` cannot be read as R code if the data are lower.
  run <- function(lines, less = 0L, baseline = NULL, ...) {
    force(baseline)
    writeLines(c(pl_note("a"), if (less > 0) "b <- (", pl_note("b")), b)
    pl_session(c(steps[[1L]], lines, quote(h <- dplyr::arrange(d, id))), less = less, baseline = baseline, ...)
  }
  said <- function(lines, ...) {
    after <- run(lines, 3L, baseline = run(lines, ...), ...)
    then <- pl_compared(run(lines, baseline = after, ...))
    c(pl_compared(after)[c("gone", "open")], list(new = length(then$new), not_before = length(then$not_before)),
      errors = then$gone)
  }
  both <- function(errors, gone, open) list(gone = gone, open = open, new = gone, not_before = open, errors = errors)
  stops <- bquote({ .(call(none)); if (less > 0) stop("no table"); .(steps[[2L]]) })
  # The next line that completes has the error of the last one that was lost.
  expect_identical(said(c(stops), lost = TRUE), both(errors = 1L, gone = 0L, open = 1L))
  expect_identical(said(c(call(m), stops), lost = TRUE), both(errors = 1L, gone = 1L, open = 1L))
  expect_identical(said(c(call(b), stops), lost = TRUE), both(errors = 2L, gone = 0L, open = 3L))
  expect_identical(said(c(stops, call(b)), lost = TRUE), both(errors = 2L, gone = 0L, open = 3L))
  expect_identical(said(c(call(b), call(m)), lost = TRUE), both(errors = 2L, gone = 1L, open = 2L))
  expect_identical(said(c(call(b), call(b), call(half)), lost = TRUE), both(errors = 3L, gone = 1L, open = 5L))
  expect_identical(said(c(call(half), steps[[3L]], call(b)), lost = TRUE), both(errors = 4L, gone = 2L, open = 3L))
  # What was put before them since is new.
  lines <- c(call(none), call(b))
  expect_identical(pl_compared(run(c(steps[[3L]], lines), baseline = run(lines, 3L, lost = TRUE), lost = TRUE)),
                   pl_says(new = "na_words", not_before = rep("na_words", 2L), gone = 2L))
  # Under Rscript it was the line that ended the session.
  ends <- bquote({ cat(if (less > 0) "b <- (", file = .(none)); .(call(none)) })
  expect_identical(said(c(tried(call(b)), ends)), both(errors = 2L, gone = 0L, open = 2L))
  writeLines("# nothing yet", none)
  expect_identical(said(c(tried(call(outer)), stops)), both(errors = 2L, gone = 1L, open = 2L))
  # In a console every line that stops is lost, and nothing says so.
  expect_identical(said(c(call(m), bquote({ .(call(b)); .(call(m)) }), steps[[3L]]), console = TRUE),
                   both(errors = 1L, gone = 2L, open = 3L))
})

test_that("in a loop over files or scripts, one more of them leaves the others what they were", {
  csv <- c("txt,v", "a,1", "n/a,2", "c,3")
  one <- c("d <- read.csv(f)", "e <- dplyr::mutate(d, w = ifelse(v == 2, 'n/a', 'z'))")
  lines <- c("for (f in list.files(pattern = 'csv$')) source('one.R')", pl_halt)
  run <- function(names, halt, ...) {
    pl_halted(c(list(one.R = one), stats::setNames(rep(list(csv), length(names)), paste0(names, ".csv"))),
              lines, ..., halt = halt)
  }
  # The same error, after a loop that both runs got through.
  more <- c(rep("na_words", 2L), "types_guessed")
  expect_identical(pl_compared(run(letters[1:3], TRUE, run(letters[1:2], TRUE))), pl_says(new = more))
  expect_identical(pl_compared(run(letters[1:3], FALSE, run(letters[1:2], TRUE))), pl_says(new = more, gone = 1L))
  expect_identical(pl_compared(run(letters[1:2], TRUE, run(letters[1:3], FALSE))), pl_says(new = "error", gone = 2L))
  # The loop went on after the script that failed, and so got to the place of the
  # one that is new now, or was taken out.
  steps <- list(step_1.R = pl_note("a"), step_2.R = c(pl_note("b"), pl_halt, pl_note("k")), step_3.R = pl_note("c"))
  night <- function(files, halt, ...) {
    pl_halted(files, c(pl_made, "for (p in list.files(pattern = '^step')) try(source(p), silent = TRUE)"), ...,
              halt = halt)
  }
  for (name in c("step_1b.R", "step_2b.R")) {
    extra <- c(steps, stats::setNames(list(pl_note("x")), name))
    expect_identical(pl_compared(night(extra, FALSE, night(steps, TRUE))),
                     pl_says(new = "na_words", not_before = "na_words", gone = 1L), label = name)
    expect_identical(pl_compared(night(steps, TRUE, night(extra, FALSE))),
                     pl_says(new = "error_caught", gone = 1L, open = 1L), label = name)
  }
})

test_that("in the statement that stopped, a step is known by what it does", {
  # The function stops at the file that is named in `halt`.
  data <- list(a.csv = c("txt,v", "a,1", "b,2", "c,3", "c,3"), b.csv = c("txt,v", "a,1", "b,2", "c,3", "d,4"))
  ready <- c("ready <- function(d, f) {", "  force(d)",
             "  if (file.exists('halt') && f == readLines('halt')) stop('no connection')", "  d", "}")
  said <- function(lines, at = "a.csv", other = lines) {
    run <- function(halt, lines, ...) pl_halted(c(data, if (halt) list(halt = at)), c(ready, lines), ...)
    list(pl_compared(run(TRUE, lines, run(FALSE, other))), pl_compared(run(FALSE, other, run(TRUE, lines))))
  }
  open <- function(code) list(pl_says(new = "error", open = 1L), pl_says(not_before = code, gone = 1L))
  # What cbind() made was looked at when the next step was given it.
  more <- "cbind(w = 'n/a') |> dplyr::arrange(v) |> ready(%s) |> dplyr::mutate(k = ifelse(v == 1, 'n/a', 'z'))"
  expect_identical(said(paste("d <- data.frame(id = 1:4, v = 1:4) |>", sprintf(more, "'a.csv'"))), open("na_words"))
  # In a loop the steps of a file are asked for the same file, also where the
  # loop was edited, or the statement before it as well.
  loop <- paste("for (f in c('a.csv', 'b.csv')) d <- read.csv(f) |> dplyr::distinct() |>", sprintf(more, "f"))
  edited <- function(lines) gsub("read.csv\\(([^)]*)\\)", "read.csv(\\1, strip.white = TRUE)", lines)
  expect_identical(said(loop, "b.csv"), open(c("na_words", "types_guessed")))
  expect_identical(said(loop, "b.csv", edited(loop)), open(c("na_words", "types_guessed")))
  loop <- c("z <- read.csv('a.csv')", loop)
  expect_identical(said(loop, "b.csv", edited(loop)), open(c("na_words", "types_guessed")))
  # The table that the last step before the stop gave a name.
  expect_identical(said(c("{", "d <- read.csv('a.csv')", "d <- dplyr::distinct(d)", "ready(1, 'a.csv')",
                          "e <- dplyr::mutate(d, k = ifelse(v == 1, 'n/a', 'z'))", "}")), open("na_words"))
  # A step that only the run that stopped had to make does not stand for the one
  # of the next turn.
  turns <- c(pl_made, "for (k in 1:3) {", "  e <- dplyr::filter(d, v > c(0, 4, 0)[k])", "  if (file.exists('halt')) {",
             "    e <- dplyr::filter(e, id > 0)", "    stop('no connection')", "  }", "}")
  expect_identical(said(turns), open("empty_result"))
  # Nor does one that was added since stand for one of the same verb further down.
  loop <- function(added) {
    c("d <- data.frame(id = 1:6, v = c(1:5, NA))", "for (k in 1) {", "  e <- dplyr::arrange(d, id)", added,
      "  if (file.exists('halt')) stop('no connection')", "  e <- dplyr::filter(e, v > 1)", "}")
  }
  more <- loop("  e <- dplyr::filter(e, id > 1)")
  expect_identical(said(more, other = loop(NULL)), open("filter_na"))
  expect_identical(said(loop(NULL), other = more), open("filter_na"))
  # A table without a name yet is the same one also when its call was edited.
  parts <- function(v) {
    c(pl_made, "parts <- list()", "for (k in 1:2) {",
      sprintf("  parts[[k]] <- dplyr::mutate(d[d$id > k, ], w = ifelse(v > %s, 'n/a', 'z'))", v), "}",
      "if (file.exists('halt')) stop('no connection')", "e <- dplyr::bind_rows(parts)")
  }
  expect_identical(said(parts(2), other = parts(3)), list(pl_says(new = "error"), pl_says(gone = 1L)))
  # The same statement can call a function that was edited. What it does now can
  # stand in the place of what it did, or be done before that.
  edited <- function(v) {
    c(pl_made, sprintf("one <- function(x) dplyr::mutate(x, w = ifelse(v > %s, 'n/a', 'z'))", v),
      "for (k in 1:3) {", "  e <- one(d)", "  if (k == 2 && file.exists('halt')) stop('no connection')", "}")
  }
  unclear <- rep("na_words", 3L)
  expect_identical(said(edited(9), other = edited(2)),
                   list(pl_says(new = "error", open = 3L), pl_says(not_before = unclear, gone = 1L)))
  expect_identical(said(edited(2), other = edited(9)),
                   list(pl_says(new = "error", not_before = unclear[-1L]), pl_says(gone = 1L, open = 2L)))
  # What a table goes into after the stop can have another name since.
  grown <- function(name) {
    c("d <- data.frame(id = 1:9, v = c(1:8, NA))", paste(name, "<- NULL"), "for (k in 1:3) {",
      "  e <- dplyr::filter(d, v > k - 1)", "  if (file.exists('halt')) stop('no connection')",
      "  e <- dplyr::mutate(e, w = 1)", sprintf("  %s <- dplyr::bind_rows(%s, e)", name, name), "}")
  }
  expect_identical(said(grown("rows"), other = grown("all")), open("filter_na"))
})

test_that("the report says that a run did not get to a table", {
  skip_if_no_page()
  lines <- c("d <- read.csv('a.csv')", "d <- dplyr::filter(d, v > 0)", pl_halt, "d <- dplyr::filter(d, v > 3)",
             pl_note("e"))
  run <- function(halt, ...) {
    pl_halted(list(a.csv = c("id,v", sprintf("%d,%d", 1:5, 1:5)[1:(if (halt) 4 else 5)])), lines, ..., halt = halt)
  }
  after <- run(TRUE, run(FALSE))
  text <- pl_text(pl_pages(after)$overview)
  expect_match(text, "d final not compared: this run did not get there", fixed = TRUE)
  expect_match(text, "e not compared: this run did not get there", fixed = TRUE)
  expect_match(text, "d as far as both runs got 5 4", fixed = TRUE)
  expect_match(text, "1 finding from the earlier run could not be looked for", fixed = TRUE)
  expect_match(text, "2 tables not compared", fixed = TRUE)
  before <- run(FALSE, run(TRUE))
  text <- pl_text(pl_pages(before)$overview)
  expect_match(text, "d final not compared: the earlier run did not get there", fixed = TRUE)
  expect_match(text, "e not compared: the earlier run did not get there", fixed = TRUE)
  expect_match(text, "not checked before", fixed = TRUE)
  # A run that went on without the rest of a script did not stop.
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  writeLines(c("a <- data.frame(id = 1:3)", "stop('broke')", "b <- data.frame(id = 1:9)"),
             file.path(dir, "part.R"))
  first <- pl_run(c("a <- data.frame(id = 1:3)", "b <- data.frame(id = 1:9)", "z <- data.frame(id = 1:2)"))
  later <- pl_in_dir(dir, pl_run(c("try(source('part.R', local = TRUE), silent = TRUE)",
                                   "z <- data.frame(id = 1:2)"), baseline = first))
  expect_false(later$failed)
  text <- pl_text(pl_pages(later)$overview)
  expect_match(text, "b not compared: this run did not get there", fixed = TRUE)
})

test_that("an audit of a stopped run that was saved by an earlier version is asked in the same way", {
  lines <- c(pl_made, "r <- sample(3)", "try(source('b.R'), silent = TRUE)", "try(source('c.R'), silent = TRUE)",
             pl_halt, pl_note("e"), "warning('careful')")
  run <- function(halt, ...) pl_halted(list(b.R = "stop('no')", c.R = "stop('no')"), lines, ..., halt = halt)
  aged <- function(audit) {
    audit$flags <- lapply(audit$flags, function(f) f[setdiff(names(f), c("basis", "also_at", "stmt"))])
    audit$unchecked <- NULL
    audit
  }
  cases <- list(
    list(then = TRUE, now = TRUE, says = pl_says()),
    list(then = TRUE, now = FALSE, says = pl_says(not_before = c("na_words", "warning"), gone = 1L)),
    list(then = FALSE, now = TRUE, says = pl_says(new = "error", open = 1L)),
    list(then = FALSE, now = FALSE, says = pl_says())
  )
  for (case in cases) {
    first <- run(case$then)
    expect_identical(pl_compared(run(case$now, first)), case$says, label = paste(case$then, case$now))
    expect_identical(pl_compared(run(case$now, aged(first))), case$says, label = paste(case$then, case$now, "aged"))
  }
})

