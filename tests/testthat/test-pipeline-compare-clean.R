# When two runs are compared: what a table that was looked at, and was clean, says
# of the tables made from it and of those it was made from.

# These take long, and are not run on CRAN.
skip_on_cran()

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
  joins <- sprintf("dplyr::%s(a, b, by = c(cust = 'id'))", c("right_join", "full_join"))
  merged <- "merge(a, b, by.x = 'cust', by.y = 'id', all = TRUE)"
  for (join in c(joins, if (pl_match_loads()) merged)) {
    made_by(join, lazy = pl_says(not_before = "na_words", gone = 1L),
            later = pl_says(not_before = "na_words", gone = 1L, open = 1L),
            earlier = pl_says(not_before = twice, gone = 1L))
  }
  # merge() reads no key that vroom can tell apart by itself.
  if (!pl_match_loads()) {
    made_by(merged, lazy = pl_says(open = 1L), later = pl_says(open = 3L),
            earlier = pl_says(not_before = twice))
  }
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
