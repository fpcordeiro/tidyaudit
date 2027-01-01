read_embedded_trail <- function(path) {
  line <- grep('id="trail-data"', readLines(path, encoding = "UTF-8"), value = TRUE)
  jsonlite::fromJSON(sub("</script>$", "", sub("^[^>]+>", "", line)),
                     simplifyVector = FALSE)
}

test_that("label maps retain instants and HTML carries literal names as data", {
  skip_if_not_installed("jsonlite")
  when <- as.POSIXct("2025-11-02 05:30:00", tz = "UTC") + c(0, 3600)
  attr(when, "tzone") <- "America/New_York"
  d <- data.frame(k = c("__proto__", "</ScRiPt>"), when = when)
  trail <- audit_trail()
  tab_tap(d, k, when, .trail = trail, .label = "2")
  tab_tap(d, when, k, .trail = trail, .label = "1")
  audit_tap(d, trail, "__proto__")
  path <- tempfile(fileext = ".json")
  write_trail(trail, path, "json")
  restored <- read_trail(path)
  value <- restored$snapshots[[1]]$custom[[1]]$label_map$columns$value
  expect_identical(value[1:2], when)
  html <- tempfile(fileext = ".html")
  audit_export(trail, html)
  payload <- read_embedded_trail(html)
  expect_named(payload$snapshots, c("2", "1", "__proto__"))
  expect_setequal(unlist(payload$snapshots[[2]]$custom[[1]]$column_labels), d$k)
})

test_that("legacy untagged tabulations restore without claiming unrelated lists", {
  skip_if_not_installed("jsonlite")
  trail <- audit_trail()
  tab_tap(mtcars, cyl, .trail = trail)
  tab_tap(mtcars, cyl, gear, .trail = trail)
  audit_tap(mtcars, trail, .fns = list(obj = function(d) list(type = "oneway")))
  old <- trail_to_list(trail)
  for (i in 1:2) old$snapshots[[i]]$custom <- trail$snapshots[[i]]$custom
  path <- tempfile(fileext = ".json")
  jsonlite::write_json(old, path, auto_unbox = TRUE, null = "null")
  restored <- read_trail(path)
  for (i in 1:2) {
    expect_equal(restored$snapshots[[i]]$custom, trail$snapshots[[i]]$custom)
  }
  expect_identical(restored$snapshots[[3]]$custom$obj, list(type = "oneway"))
})

test_that("tabulations keep their axes, values, label maps and native methods", {
  skip_if_not_installed("jsonlite")
  d <- data.frame(r = c("A", "B", "Total", NA, "<NA>"),
                  s = c("r", NA, "Total", "X", "<NA>"), w = c(0.1, 2, 3, 4, 5))
  trail <- audit_trail()
  tab_tap(d, r, .trail = trail)
  tab_tap(d, r, .wt = w, .cutoff = 2, .trail = trail)
  tab_tap(d, r, s, .trail = trail)
  tab_tap(d, r, s, .wt = w, .na = "only", .display = "row_pct",
          .cutoff = 1, .trail = trail)
  tab_tap(d[1, ], r, s, .trail = trail)
  tab_tap(d[0, ], r, s, .trail = trail)
  tab_tap(d[0, ], r, .trail = trail)
  for (ext in c("json", "rds")) {
    path <- tempfile(fileext = paste0(".", ext))
    write_trail(trail, path, format = ext)
    restored <- read_trail(path)
    for (i in seq_along(trail$snapshots)) {
      result <- restored$snapshots[[i]]$custom[[1]]
      original <- trail$snapshots[[i]]$custom[[1]]
      expect_s3_class(result, "tidyaudit_tab")
      expect_equal(result, original)
      expect_equal(as.data.frame(result), as.data.frame(original))
    }
    printed <- capture.output(audit_report(restored), type = "message")
    expect_true(any(grepl("Crosstabulation", printed, ignore.case = TRUE)))
  }
  html <- tempfile(fileext = ".html")
  audit_export(trail, html)
  embedded <- read_embedded_trail(html)$snapshots
  single <- embedded[[5]]$custom[[1]]
  expect_identical(single$row_labels, list("A"))
  expect_identical(single$column_labels, list("r.1"))
  expect_equal(single$counts, list(list(1)))
  expect_length(embedded[[6]]$custom[[1]]$counts, 0L)
})

test_that("small shifts and exceptional values survive JSON and HTML", {
  skip_if_not_installed("jsonlite")
  trail <- audit_trail()
  for (v in c(1.00002, 1.00004)) {
    audit_tap(data.frame(value = v, small = 1e-23, missing = NA_real_,
                         positive = Inf, negative = -Inf), trail)
  }
  path <- tempfile(fileext = ".json")
  html <- tempfile(fileext = ".html")
  write_trail(trail, path, "json")
  audit_export(trail, html)
  expect_no_warning(restored <- read_trail(path))
  delta <- function(x) audit_diff(x, 1, 2)$numeric_shifts$mean_shift
  expect_equal(delta(restored), delta(trail), tolerance = 0)
  for (i in 1:2) {
    expect_equal(restored$snapshots[[i]]$numeric_summary,
                 trail$snapshots[[i]]$numeric_summary, tolerance = 0)
  }
  payload <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  expect_equal(read_embedded_trail(html), payload, tolerance = 0)
  expect_identical(payload$snapshots[[1]]$numeric_summary[[1]]$mean, 1.00002)
  expect_null(payload$snapshots[[1]]$numeric_summary[[3]]$mean)
})

test_that("empty labels and a total that is not known round-trip", {
  skip_if_not_installed("jsonlite")
  trail <- audit_trail()
  audit_tap(mtcars, trail, "")
  audit_tap(mtcars, trail, "end")
  # The missing values of a very large table can be too many for an integer.
  trail$snapshots[[2]]$total_nas <- NA_integer_
  trail$snapshots[[2]]$changes$na_delta <- NA_integer_
  path <- tempfile(fileext = ".json")
  write_trail(trail, path, "json")
  expect_no_warning(restored <- read_trail(path))
  expect_identical(restored$labels, trail$labels)
  expect_identical(restored$snapshots[[2]]$total_nas, NA_integer_)
  expect_identical(restored$snapshots[[2]]$changes$na_delta, NA_integer_)
  expect_no_error(capture.output(print(restored), type = "message"))
})

test_that("empty joins and missing statistics restore as typed diagnostics", {
  skip_if_not_installed("jsonlite")
  trail <- audit_trail()
  x <- data.frame(id = 1L, value = 0)
  left_join_tap(x[0, ], x, by = "id", .stat = value, .trail = trail)
  filter_tap(x, dplyr::if_any(id, is.na), .quiet = TRUE, .trail = trail)
  path <- tempfile(fileext = ".json")
  write_trail(trail, path, "json")
  restored <- read_trail(path)
  d <- restored$snapshots[[1]]$diagnostics
  expect_identical(d$match_rate$x, NA_real_)
  expect_identical(d$stat$y$rate, NA_real_)
  expect_identical(restored$snapshots[[2]]$diagnostics$n_na_in_filter, NA_integer_)
  expect_no_error(capture.output(print(restored), type = "message"))
  # Older files encoded missing numbers as strings.
  old <- trail_to_list(trail)
  old$snapshots[[1]]$numeric_summary[[1]]$mean <- "NA"
  old$snapshots[[1]]$diagnostics$match_rate$x <- "NA"
  old$snapshots[[1]]$diagnostics$stat$x$total <- "NaN"
  jsonlite::write_json(old, path, auto_unbox = TRUE, null = "null")
  expect_no_warning(restored <- read_trail(path))
  d <- restored$snapshots[[1]]$diagnostics
  expect_identical(d$match_rate$x, NA_real_)
  expect_true(is.nan(d$stat$x$total))
  expect_no_error(capture.output(print(restored), type = "message"))
})
