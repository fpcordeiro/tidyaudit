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
  for (other in c("C", "en_US.ISO8859-15", "en_US.ISO8859-1")) {
    # A machine may not have it.
    if (!nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", other)))) next
    expect_identical(written(), bytes, label = other)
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
  expect_length(listed(run(100, 1000), run(149, 1000)), 0L)
  expect_true("A change in missing values is listed from 5 percentage points." %in%
                tidyaudit:::.pl_drift(audits[[2L]], audits[[1L]])$remarks)
})
