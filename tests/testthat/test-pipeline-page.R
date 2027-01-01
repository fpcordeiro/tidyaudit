# The report as a page: what is written to the file, and what a browser makes of it.

pl_template <- function() {
  file <- system.file("templates", "pipeline_report.html", package = "tidyaudit")
  paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

test_that("the report is the same page whatever the locale of the session", {
  skip_if_not_installed("jsonlite")
  audit <- pl_run("d <- data.frame(k = c('a', '\\u00e9t\\u00e9'))")
  written <- function() {
    file <- tempfile(fileext = ".html")
    on.exit(unlink(file), add = TRUE)
    audit_export(audit, file)
    readBin(file, "raw", file.size(file))
  }
  bytes <- written()
  page <- rawToChar(bytes)
  expect_true(validUTF8(page))
  expect_true(endsWith(trimws(page), "</html>"))
  # The marks the page draws with, and the text that came with the data.
  marks <- utf8ToInt(paste0(pl_template(), "\u00e9"))
  expect_length(setdiff(marks[marks > 127L], utf8ToInt(page)), 0L)

  locale <- Sys.getlocale("LC_CTYPE")
  on.exit(Sys.setlocale("LC_CTYPE", locale), add = TRUE)
  for (other in c("C", "en_US.ISO8859-15", "en_US.ISO8859-1", locale)) {
    # A machine may not have it.
    if (!nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", other)))) next
    # R reads and writes files in the encoding that this option names.
    for (encoding in c("native.enc", "UTF-8", "latin1")) {
      old <- options(encoding = encoding)
      page <- written()
      options(old)
      expect_identical(page, bytes, label = paste(other, encoding))
    }
  }
})

test_that("a box of the graph is as high as what is in it", {
  template <- pl_template()
  # A number of the template, by what stands around it.
  size <- function(pattern) as.numeric(regmatches(template, regexec(pattern, template))[[1L]][-1L])
  # The page places the boxes by the first of these, and draws them by the second.
  expect_identical(size("HEAD = ([0-9]+)"), size("\n[.]box-head [{] height: ([0-9]+)px"))
  expect_identical(size("[{ ]ROW = ([0-9]+)"), size("\n[.]step [{] height: ([0-9]+)px"))
  # A line of a pixel above and one below.
  file <- size("\n[.]box[.]file [.]box-head [{] height: ([0-9]+)px; padding: ([0-9]+)px")
  expect_identical(size("FILEH = ([0-9]+)"), file[[1L]] + 2)
  # The name of the file and the line below it.
  text <- size("\nbody [{][^}]*font-size: ([0-9.]+)px; line-height: ([0-9.]+)")
  below <- size("\n[.]box-sub [{] font-size: ([0-9.]+)px")
  expect_gte(file[[1L]], file[[2L]] + (text[[1L]] + below) * text[[2L]])
})

test_that("the page counts one of a kind as one", {
  skip_if_no_page()
  read <- function(audit) {
    pages <- pl_pages(audit)
    list(tabs = pl_text(pages$tabs), overview = pl_text(pages$overview))
  }
  one <- read(pl_run("d <- data.frame(k = c(1.5, NaN))"))
  expect_match(one$tabs, "Overview 1 finding Pipeline", fixed = TRUE)
  expect_match(one$overview, "1 script 1 statement 1 table named data frame 1 step recorded transformation 0 / 0",
               fixed = TRUE)
  two <- read(pl_run(c("d <- data.frame(k = c(1.5, NaN))", "e <- data.frame(k = c(NaN, 2.5))")))
  expect_match(two$tabs, "Overview 2 findings Pipeline", fixed = TRUE)
  expect_match(two$overview, "1 script 2 statements 2 tables named data frames 2 steps recorded transformations 0 / 0",
               fixed = TRUE)
})

test_that("a report without findings points to what was not checked only when there is something", {
  skip_if_no_page()
  run <- function(...) pl_run("d <- data.frame(id = 1:3, v = c(1.5, 2, 4))", ...)
  first <- run()
  expect_match(pl_text(pl_pages(first)$tabs), "Overview Pipeline", fixed = TRUE)
  below <- "What the audit could not see"
  overview <- pl_text(pl_pages(first)$overview)
  expect_match(overview, "No findings. See below for what could not be checked.", fixed = TRUE)
  expect_match(overview, below, fixed = TRUE)
  overview <- pl_text(pl_pages(run(keys = list(d = "id"), baseline = first))$overview)
  expect_match(overview, "No findings.", fixed = TRUE)
  expect_false(grepl("See below", overview, fixed = TRUE))
  expect_false(grepl(below, overview, fixed = TRUE))
})

test_that("a change of 5 percentage points in missing values is listed", {
  run <- function(missing, rows = 100) {
    pl_run(sprintf("d <- data.frame(v = c(rep(NA, %d), seq_len(%d) / 7))", missing, rows - missing))
  }
  listed <- function(before, after) {
    moved <- tidyaudit:::.pl_drift(after, before)$tables[[1L]]$missing
    vapply(moved, function(m) sprintf("%.0f to %.0f", 100 * m$from, 100 * m$to), "")
  }
  # For most of these the difference is not 0.05 to the last digit.
  shares <- seq(0, 65, by = 5)
  audits <- lapply(shares, run)
  for (k in seq_along(shares)[-1L]) {
    expect_identical(listed(audits[[k - 1L]], audits[[k]]), paste(shares[[k - 1L]], "to", shares[[k]]))
    expect_identical(listed(audits[[k]], audits[[k - 1L]]), paste(shares[[k]], "to", shares[[k - 1L]]))
  }
  expect_length(listed(run(200, 2000), run(299, 2000)), 0L)
  limit <- "^A change in missing values is listed from 5 percentage points"
  expect_match(tidyaudit:::.pl_drift(audits[[2L]], audits[[1L]])$remarks[[2L]], limit)
})

test_that("a table whose mean moved is not one in which no change was found", {
  skip_if_no_page()
  run <- function(by, ...) {
    pl_run(c(
      sprintf("sales <- data.frame(amount = rep(c(10, 20, 30), 10) * %s, id = 1:30)", by),
      "kinds <- data.frame(amount = sales$amount, kind = rep(c('x', 'y', 'z'), 10))",
      "shops <- data.frame(shop = c('a', 'b'))"
    ), ...)
  }
  since <- function(audit) {
    remarks <- audit$drift$remarks
    expect_match(remarks[[2L]], if (audit$values) "mean of a column from 25%.$" else "percentage points.$")
    sub(".*Columns Categories Missing ", "", pl_text(pl_pages(audit)$overview))
  }
  first <- run(1)
  said <- since(run(10, baseline = first))
  # No column of the first table has categories.
  expect_match(said, "^sales 30 30 mean of amount 20 \u2192 200 none compared no change found")
  expect_match(said, "kinds 30 30 mean of amount 20 \u2192 200 no change found no change found")
  expect_match(said, "1 other table state compared: no change found.", fixed = TRUE)
  # By less than a quarter, or in a run that kept no values.
  for (audit in list(run(1.2, baseline = first), run(10, baseline = first, values = FALSE))) {
    expect_match(since(audit), "^3 other table states compared: no change found.")
  }
})

test_that("no line of the graph runs under a box", {
  skip_if_no_page()
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  scripts <- list(
    # A lookup that is used all the way through, and an early table that is referred to.
    lookup = c(
      "ref <- data.frame(g = 1:3, name = c('a', 'b', 'c'))",
      "d <- data.frame(id = 1:30, g = rep(1:3, 10))",
      "s1 <- dplyr::left_join(d, ref, by = 'g')",
      "s2 <- dplyr::filter(s1, id > 2)",
      "s3 <- dplyr::mutate(s2, w = id / 7)",
      "s4 <- dplyr::left_join(s3, dplyr::rename(ref, other = name), by = 'g')",
      "s5 <- dplyr::filter(s4, id > 3)",
      "s5$of <- max(d$id)",
      "s6 <- dplyr::left_join(s5, dplyr::rename(ref, third = name), by = 'g')"
    ),
    # Tables that are saved, read back and joined to themselves.
    circles = c(
      "d <- data.frame(id = 1:10, v = 1:10 / 7)",
      "saveRDS(d, 'first.rds')",
      "saveRDS(d, 'second.rds')",
      "d <- dplyr::mutate(d, w = v * 2)",
      "e <- readRDS('first.rds')",
      "d <- dplyr::left_join(d, dplyr::rename(e, before = v), by = 'id')",
      "f <- dplyr::rename(readRDS('second.rds'), start = v)",
      "g <- dplyr::filter(f, id > 1)",
      "d <- dplyr::left_join(d, g, by = 'id')",
      "o <- dplyr::filter(d, w > 0)",
      "saveRDS(o, 'last.rds')"
    )
  )
  js <- paste(
    "{ faults: faults(page, page.G), crossings: crossings(page, page.G),",
    "references: page.G.edges.filter(function (e) { return e.kind === 'ref'; }).length }"
  )
  graphs <- lapply(scripts, function(code) pl_pages(pl_in_dir(dir, pl_run(code)), js = js)$js)
  expect_identical(graphs$lookup$faults, list())
  expect_identical(graphs$lookup$references, 1L)
  expect_identical(graphs$circles$faults, list())
  # Boxes change places when fewer lines cross then.
  expect_identical(graphs$circles$crossings, 0L)
  # Many more, with links of every kind at random.
  random <- pl_pages(pl_run("d <- data.frame(id = 1)"), js = paste(
    "Array.apply(null, Array(300)).map(function (_, k) {",
    "return faults(page, randomGraph(page, k + 1)).slice(0, 3); })"
  ))$js
  expect_length(random, 300L)
  expect_identical(unlist(random), NULL)
})

test_that("the graph reads from left to right, with every table next to what it is used for", {
  skip_if_no_page()
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  # What stands in each column, and how high the middle of each box is.
  js <- paste(
    "page.G.boxes.map(function (b) {",
    "return { name: page.boxPlain(b).replace(/ v[0-9]+$/, ''), column: b.rank, middle: b.y + b.h / 2 }; })"
  )
  columns <- function(...) {
    boxes <- pl_pages(pl_in_dir(dir, pl_run(c(...))), js = js)$js
    names <- vapply(boxes, `[[`, "", "name")
    at <- vapply(boxes, `[[`, 1L, "column")
    list(columns = unname(lapply(split(names, at), sort)),
         middle = stats::setNames(vapply(boxes, function(b) as.numeric(b$middle), 1), names))
  }
  # Boxes of different heights that follow from each other are level.
  chain <- columns(
    "a <- data.frame(id = 1:9)", "b <- a |> dplyr::filter(id > 1) |> dplyr::mutate(v = id / 7)",
    "c <- dplyr::filter(b, id > 2)", "d <- c |> dplyr::arrange(v) |> dplyr::mutate(w = v) |> dplyr::filter(id > 3)"
  )
  expect_identical(chain$columns, list("a", "b", "c", "d"))
  expect_lte(diff(range(chain$middle)), 1)
  # A table that is only referred to does not pull them out of line.
  refers <- columns(
    "total <- data.frame(n = 5)", "a <- data.frame(id = 1:9)", "b <- dplyr::filter(a, id > 1)",
    "b$of <- total$n", "c <- dplyr::filter(b, id > 2)"
  )
  expect_identical(refers$columns, list(c("a", "total"), "b", "c"))
  expect_lte(diff(range(refers$middle[c("a", "b", "c")])), 1)
  # What is only used late stands late, with all it is made from.
  late <- columns(
    "a <- data.frame(id = 1:9)", "look <- data.frame(id = 1:9, u = 1:9 / 7)", "up <- dplyr::filter(look, u > 0)",
    "b <- dplyr::filter(a, id > 1)", "c <- dplyr::filter(b, id > 2)", "d <- dplyr::left_join(c, up, by = 'id')"
  )
  expect_identical(late$columns, list("a", c("b", "look"), c("c", "up"), "d"))
  # In a circle, what comes first in time comes first.
  circle <- columns(
    "d <- data.frame(id = 1:9, v = 1:9 / 7)", "saveRDS(d, 'd.rds')", "e <- readRDS('d.rds')",
    "d <- dplyr::left_join(d, dplyr::rename(e, w = v), by = 'id')", "saveRDS(d, 'last.rds')", "o <- dplyr::filter(d, v > 0)"
  )
  expect_identical(circle$columns[[1L]], "d")
  expect_identical(circle$columns[[2L]], c("d.rds", "last.rds", "o"))
})

test_that("an arrow leaves from the step that it carries on from", {
  skip_if_no_page()
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  audit <- pl_in_dir(dir, pl_run(c(
    "d <- data.frame(id = 1:9, v = 1:9 / 7)", "saveRDS(d, 'before.rds')",
    "d <- dplyr::filter(d, id > 1)", "write.csv(d, 'after.csv')", "d <- dplyr::mutate(d, w = v)"
  )))
  from <- pl_pages(audit, js = paste(
    "page.G.edges.map(function (e) { return { to: page.boxPlain(page.G.byId[e.to]), step: e.out }; })"
  ))$js
  steps <- vapply(from, function(e) audit$nodes[[e$step]]$op, "")
  expect_identical(stats::setNames(steps, vapply(from, `[[`, "", "to")),
                   c("before.rds" = "data.frame", "after.csv" = "filter"))
})
