# The article "What the pipeline audit checks" lists every check. This compares
# it with the code.

# The article, from the sources or from the installed package. It is not there
# when the package was installed without its vignettes.
checks_article <- function() {
  path <- c(test_path("../../vignettes/checks.Rmd"),
            system.file("doc", "checks.Rmd", package = "tidyaudit"))
  path <- path[file.exists(path)]
  if (!length(path)) skip("the article is not installed")
  readLines(path[[1L]], encoding = "UTF-8")
}

checks_levels <- function(words) {
  paste(intersect(c("high", "medium", "info"), words), collapse = ", ")
}

# The rows of its tables, each with the heading above it.
checks_listed <- function(lines) {
  heading <- startsWith(lines, "## ")
  rows <- grep("^\\| `", lines)
  cells <- strsplit(lines[rows], " | ", fixed = TRUE)
  cell <- function(i) vapply(cells, `[[`, character(1L), i)
  words <- strsplit(cell(3L), "[^a-z]+")
  data.frame(
    check = gsub("[|` ]", "", cell(1L)),
    area = sub("^## ", "", lines[heading])[cumsum(heading)[rows]],
    level = vapply(words, checks_levels, character(1L))
  )
}

# Every finding is made by a call `add(node, severity, code, area, ...)`. The
# rules for changes since an earlier run leave out the area.
checks_in_code <- function() {
  areas <- tidyaudit:::.pl_areas
  title <- stats::setNames(vapply(areas, `[[`, character(1L), "title"),
                           vapply(areas, `[[`, character(1L), "id"))
  found <- list()
  strings <- function(e) {
    if (is.character(e)) e else if (is.call(e)) unlist(lapply(as.list(e)[-1L], strings))
  }
  walk <- function(e) {
    if (!is.call(e)) return(invisible(NULL))
    if (identical(e[[1L]], quote(add)) && length(e) > 4L) {
      level <- checks_levels(strings(e[[3L]]))
      area <- if (is.character(e[[5L]]) && e[[5L]] %in% names(title)) e[[5L]] else "drift"
      for (check in if (nzchar(level)) grep("^[a-z_]+$", strings(e[[4L]]), value = TRUE)) {
        found[[length(found) + 1L]] <<- data.frame(check = check, area = title[[area]], level = level)
      }
    }
    for (i in seq_along(e)) if (!rlang::is_missing(e[[i]])) walk(e[[i]])
  }
  ns <- asNamespace("tidyaudit")
  for (name in ls(ns, all.names = TRUE)) {
    if (is.function(ns[[name]])) walk(body(ns[[name]]))
  }
  unique(do.call(rbind, found))
}

test_that("the article lists every check, with its area and its levels", {
  lines <- checks_article()
  listed <- checks_listed(lines)
  known <- checks_in_code()
  expect_setequal(listed$check, known$check)
  sorted <- function(d) {
    d <- d[order(d$check), ]
    rownames(d) <- NULL
    d
  }
  expect_equal(sorted(listed), sorted(known))

  # The numbers in its first lines.
  n <- nrow(known)
  n_keys <- sum(startsWith(known$check, "key_"))
  n_earlier <- sum(known$area == "Changes since the last run")
  expect_match(
    paste(lines, collapse = " "),
    sprintf("%d checks: %d on its own, %d if you declare `keys`, and %d if you compare",
            n, n - n_keys - n_earlier, n_keys, n_earlier),
    fixed = TRUE
  )

  # The ones that look only at new tables.
  of_new <- grepl("new table", grep("^\\| `", lines, value = TRUE), fixed = TRUE)
  expect_setequal(listed$check[of_new], tidyaudit:::.pl_of_entry)
})
