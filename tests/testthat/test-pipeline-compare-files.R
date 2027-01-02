# When two runs are compared: which table, and which file, a name stands for.

# These take long, and are not run on CRAN.
skip_on_cran()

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
  full <- pl_says(new = type, gone = 1L)
  unread <- function(said) if (pl_match_loads()) full else said
  pl_ways("the type of a key", merged, merged, codes("11a"), full, files_after = codes("11"),
          lazy = unread(pl_says(new = type)), later = unread(pl_says(new = type, open = 1L)),
          earlier = unread(pl_says(new = type)))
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
