# When two runs are compared: the turns of a loop, and the paths of the files.

# These take long, and are not run on CRAN.
skip_on_cran()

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
