# What the tests of the pipeline audit share.

pl_script <- function(lines, dir = tempdir()) {
  path <- tempfile("pl-", tmpdir = dir, fileext = ".R")
  writeLines(lines, path)
  path
}

pl_run <- function(lines, ...) {
  path <- pl_script(lines)
  on.exit(unlink(path), add = TRUE)
  suppressWarnings(suppressMessages(
    audit_pipeline(path, open = FALSE, quiet = TRUE, ...)
  ))
}

# Scripts are sourced into a child of the global environment, as a user's
# would be: an environment that inherits from a namespace resolves `::` and
# imported verbs before it ever reaches the search path.
pl_env <- function() new.env(parent = globalenv())

pl_named <- function(audit, name, version = NULL) {
  hits <- Filter(function(n) {
    identical(n$name, name) && (is.null(version) || identical(n$version, version))
  }, audit$nodes)
  if (length(hits)) hits[[length(hits)]] else NULL
}

pl_codes <- function(audit) vapply(audit$flags, `[[`, character(1L), "code")

pl_clean <- function() {
  is.null(tidyaudit:::.pl$session) && !("tidyaudit:shims" %in% search())
}

# Ends an audit a test started by hand and did not get to finish, so that a
# failure in one test cannot take the following ones down with it.
pl_end <- function() {
  s <- tidyaudit:::.pl$session
  if (!is.null(s)) try(tidyaudit:::.pl_finish(s), silent = TRUE)
  invisible(NULL)
}

pl_flag <- function(audit, code) {
  hits <- Filter(function(f) identical(f$code, code), audit$flags)
  if (length(hits)) hits[[1L]] else NULL
}

# A folder whose path can be pasted into script text on any platform.
pl_dir <- function() {
  dir <- normalizePath(tempfile("pl-"), winslash = "/", mustWork = FALSE)
  dir.create(dir)
  dir
}

# Run `lines` in an environment that counts calls in `n`, audited or not.
pl_counted <- function(lines, audited = TRUE, ...) {
  env <- pl_env()
  env$n <- 0L
  path <- pl_script(lines)
  on.exit(unlink(path), add = TRUE)
  if (audited) {
    env$audit <- suppressWarnings(suppressMessages(
      audit_pipeline(path, env = env, open = FALSE, quiet = TRUE, ...)
    ))
  } else {
    suppressWarnings(source(path, local = env))
  }
  env
}

# Run lines with Rscript, with tidyaudit available as it is in this session.
pl_rscript <- function(lines, timeout = 0) {
  ns <- asNamespace("tidyaudit")
  head <- character()
  if (!is.null(ns$.__DEVTOOLS__)) {
    root <- normalizePath(getNamespaceInfo("tidyaudit", "path"), winslash = "/")
    head <- sprintf("suppressMessages(pkgload::load_all('%s', quiet = TRUE))", root)
  }
  path <- pl_script(c(head, lines))
  libs <- Sys.getenv("R_LIBS", unset = NA)
  Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  on.exit({
    unlink(path)
    if (is.na(libs)) Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS = libs)
  }, add = TRUE)
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),
                                  c("--vanilla", shQuote(path)),
                                  stdout = TRUE, stderr = TRUE, timeout = timeout))
  list(status = attr(out, "status") %||% 0L, output = out)
}

# What audit_on() sets up under Rscript, without the session it would close.
pl_as_rscript <- function() {
  s <- tidyaudit:::.pl_start("exit", mode = "tags", env = pl_env(),
                             opts = tidyaudit:::.pl_opts())
  s$quiet <- TRUE
  tidyaudit:::.pl_script_begin(s, "<session>", n_stmts = NA_integer_)
  tidyaudit:::.pl_stmt_begin(s)
  s$callback <- TRUE
  s$watch_exit <- TRUE
  s$errmsg <- geterrmessage()
  tidyaudit:::.pl_watch_exit()
  s
}

# Evaluate `code` with `dir` as the working directory.
pl_in_dir <- function(dir, code) {
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  force(code)
}

# TRUE for what stands where a value was not taken.
pl_ne <- function(x) inherits(x, "pl_unexamined")

# A file of 100 rows read lazily. `id` parses everywhere, `amt` is missing in
# two rows, the first value of `bad` does not parse, and each `txt` occurs
# twice.
pl_lazy_wide <- function(lazy = TRUE) {
  paste0(
    "readr::read_csv(I(paste0('id,amt,bad,txt\\n', paste(1:100, c(NA, NA, 3:100), ",
    "c('oops', 2:100), sprintf('t%d', rep(1:50, 2)), sep = ',', collapse = '\\n'), '\\n')), ",
    "col_types = 'dddc', lazy = ", lazy, ")"
  )
}

# The JavaScript engine to run it with: node where there is one, or the one
# macOS comes with. "" when there is neither.
pl_engine <- function() {
  node <- unname(Sys.which("node"))
  if (nzchar(node)) return(node)
  jsc <- "/System/Library/Frameworks/JavaScriptCore.framework/Versions/Current/Helpers/jsc"
  if (file.exists(jsc)) jsc else ""
}

# The parts of the report of `audit` as the page draws them: the tabs, the
# overview, the list of tables, and for each of `nodes` what is shown when that
# step, and the table it belongs to, is selected. The page is given the little of a
# browser it asks for, and its script is run as it is, with one line added
# that hands out some of its functions and sizes. `js` is an expression that
# gets them as `page` and can use what is in pipeline-graph.js.
pl_pages <- function(audit, nodes = character(), js = NULL) {
  report <- tempfile(fileext = ".html")
  file <- tempfile(fileext = ".js")
  drawn <- tempfile(fileext = ".json")
  said <- tempfile(fileext = ".txt")
  on.exit(unlink(c(report, file, drawn, said)), add = TRUE)
  audit_export(audit, report)
  page <- paste(readLines(report, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  cut <- function(open, close) {
    rest <- substring(page, regexpr(open, page, fixed = TRUE) + nchar(open))
    substring(rest, 1L, regexpr(close, rest, fixed = TRUE) - 1L)
  }
  data <- cut('<script type="application/json" id="pipeline-data">', "</script>")
  code <- cut("<script>\n", "</script>\n</body>")
  end <- "init();\n})();"
  if (!grepl(end, code, fixed = TRUE)) stop("the report's script does not end as expected")
  code <- sub(end, paste0(
    "init();\n__api = { select: select, G: G, layout: layout, linePath: linePath, boxPlain: boxPlain, ",
    "use: function (graph) { G = graph; }, ",
    "BOXW: BOXW, HEAD: HEAD, ROW: ROW, FILEH: FILEH, COLGAP: COLGAP };\n})();"
  ), code, fixed = TRUE)
  driver <- c(
    "var __els = {}, __api = null;",
    paste0(
      "function __el(id) { if (!__els[id]) __els[id] = { id: id, innerHTML: '', textContent: '', ",
      "value: '', checked: true, style: {}, dataset: {}, clientWidth: 0, clientHeight: 0, ",
      "scrollTop: 0, parentNode: { style: {}, insertBefore: function () {} }, ",
      "classList: { add: function () {}, remove: function () {}, toggle: function () {}, ",
      "contains: function () { return false; } }, addEventListener: function () {}, ",
      "setAttribute: function () {}, getBoundingClientRect: function () { return { left: 0, top: 0 }; } }; ",
      "return __els[id]; }"
    ),
    paste0(
      "var document = { getElementById: __el, querySelectorAll: function () { return []; }, ",
      "addEventListener: function () {}, documentElement: { dataset: {} }, ",
      "createElement: function () { return __el('__new'); } };"
    ),
    paste0("var window = { matchMedia: function () { return { matches: false }; }, ",
           "addEventListener: function () {} };"),
    # The page scrolls a selection into view a moment later: nothing to do here.
    "var setTimeout = function () {};",
    paste0("__el('pipeline-data').textContent = ", jsonlite::toJSON(data, auto_unbox = TRUE), ";"),
    code,
    paste0("var __out = { tabs: __el('tabs').innerHTML, overview: __el('page-overview').innerHTML, ",
           "tables: __el('page-tables').innerHTML, steps: {}, boxes: {} };"),
    paste0("var __ids = ", jsonlite::toJSON(as.character(nodes)), ";"),
    "__ids.forEach(function (id) {",
    "  __api.select('node', id, false); __out.steps[id] = __el('a-body').innerHTML;",
    "  __api.select('box', __api.G.boxOf[id], false); __out.boxes[id] = __el('a-body').innerHTML;",
    "});",
    if (!is.null(js)) {
      c(readLines(test_path("pipeline-graph.js"), warn = FALSE),
        paste0("__out.js = (function (page) { return ", js, "; })(__api);"))
    },
    # Written out in ASCII, whatever the console of the machine makes of the rest.
    paste0("var __text = JSON.stringify(__out).replace(/[\\u0080-\\uffff]/g, function (c) { ",
           "return '\\\\u' + ('0000' + c.charCodeAt(0).toString(16)).slice(-4); });"),
    "(typeof print === 'function' ? print : console.log)(__text);"
  )
  writeLines(enc2utf8(driver), file, useBytes = TRUE)
  # What the page said goes to a file, and what the engine has to say for
  # itself to another. Taken from the engine's output directly, a line this
  # long comes back from Windows cut into pieces of some 8,000 bytes. It is
  # one line of JSON, with no line break in it but the one that ends it.
  suppressWarnings(system2(pl_engine(), shQuote(file), stdout = drawn, stderr = said))
  out <- if (file.exists(drawn)) paste(readLines(drawn, warn = FALSE), collapse = "") else ""
  pages <- tryCatch(jsonlite::fromJSON(out, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(pages)) {
    why <- c(substr(out, 1L, 200L),
             if (file.exists(said)) utils::head(readLines(said, warn = FALSE), 5L))
    stop("the report's script failed: ", paste(why, collapse = " "))
  }
  pages
}

# What a part of the page reads as: its text, without the markup.
pl_text <- function(html) {
  x <- gsub("<[^>]+>", " ", html)
  for (entity in list(c("&nbsp;", " "), c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""),
                      c("&#39;", "'"), c("&amp;", "&"))) {
    x <- gsub(entity[[1L]], entity[[2L]], x, fixed = TRUE)
  }
  # A mark set apart from a word only by the markup between them belongs to it.
  gsub(" ([,;])", "\\1", trimws(gsub("[[:space:]]+", " ", x)))
}

skip_if_no_page <- function() {
  # A machine of CRAN may have an engine of any age.
  skip_on_cran()
  skip_if(!nzchar(pl_engine()), "no JavaScript engine to run the report's script with")
}

# What a comparison with an earlier run says of the findings: the codes of
# those it calls new and of those it says were not checked before, and how many
# of the earlier run it says are gone, and how many could not be looked for.
# `but` names a table that is left out.
pl_compared <- function(audit, but = NULL) {
  of <- function(findings) Filter(function(f) !isTRUE(f$table %in% but), findings)
  marked <- function(mark) {
    hits <- Filter(function(f) isTRUE(f[[mark]]), of(audit$flags))
    sort(vapply(hits, `[[`, character(1L), "code"))
  }
  list(new = marked("new"), not_before = marked("not_checked_before"),
       gone = length(of(audit$drift$resolved)), open = length(of(audit$drift$unconfirmed)))
}

pl_says <- function(new = character(), not_before = character(), gone = 0L, open = 0L) {
  list(new = new, not_before = not_before, gone = gone, open = open)
}

# Runs a script in a folder of its own that has the files `files`, each given
# by its lines: a file that was read lazily cannot be written again on Windows.
# A file is as old as in another run when the same is in it, and is not otherwise.
pl_run_on <- function(files, lines, baseline = NULL, ...) {
  force(baseline)
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  for (name in names(files)) {
    writeLines(files[[name]], file.path(dir, name))
    age <- strtoi(substr(rlang::hash(files[[name]]), 1L, 6L), 16L)
    Sys.setFileTime(file.path(dir, name), as.POSIXct("2026-01-01", tz = "UTC") + age)
  }
  pl_in_dir(dir, pl_run(lines, baseline = baseline, ...))
}

# The audit of a script on such files. A comparison takes several of them, and other
# ones take the same again.
pl_audits <- new.env(parent = emptyenv())

pl_audit_of <- function(files, lines, keys = NULL) {
  key <- rlang::hash(list(files, lines, keys, tidyaudit:::.pl_default_opts()))
  if (is.null(pl_audits[[key]])) {
    audit <- pl_run_on(files, lines, keys = keys)
    expect_length(audit$notes, 0L)
    assign(key, audit, envir = pl_audits)
  }
  pl_audits[[key]]
}

# What pl_compared() says of an audit next to an earlier one, compared as they are at
# the end of a run that is given a baseline (.pl_result()).
pl_next_to <- function(audit, baseline, but = NULL) {
  audit$drift <- tidyaudit:::.pl_drift(audit, baseline)
  audit$flags <- tidyaudit:::.pl_flags(audit)
  marked <- tidyaudit:::.pl_mark_new(audit, baseline)
  audit$drift[c("resolved", "unconfirmed")] <- marked[c("resolved", "unconfirmed")]
  audit$flags <- marked$flags
  pl_compared(audit, but)
}

# Expects what is said of the run of the script `after` next to that of `before`,
# each on files of its own, when what is `LAZY` in them is read lazily in both
# runs, in the later one, in the earlier one, and in none: that nothing is new,
# or gone, or not known to be, unless it is given.
pl_expect_ways <- function(before, after, files, both_lazy = pl_says(), later_lazy = pl_says(),
                           earlier_lazy = pl_says(), both_full = pl_says(), files_after = files,
                           keys = NULL, label = NULL) {
  run <- function(lines, files) {
    lapply(c(lazy = "TRUE", full = "FALSE"), function(lazy) {
      pl_audit_of(files, gsub("LAZY", lazy, lines), keys)
    })
  }
  first <- run(before, files)
  then <- run(after, files_after)
  said <- function(one, other) pl_next_to(then[[other]], first[[one]], but = c("cfg", "path"))
  expect_identical(
    list("lazy, then lazy" = said("lazy", "lazy"), "full, then lazy" = said("full", "lazy"),
         "lazy, then full" = said("lazy", "full"), "full, then full" = said("full", "full")),
    list("lazy, then lazy" = both_lazy, "full, then lazy" = later_lazy,
         "lazy, then full" = earlier_lazy, "full, then full" = both_full),
    label = paste("what is said of", label), expected.label = "what is given"
  )
}

# pl_expect_ways() for cases in which the comparison of two full runs (`full`) is
# what the other ones say too, unless they are given.
pl_ways <- function(label, before, after, files, full = pl_says(), lazy = full, later = full,
                    earlier = full, files_after = files, keys = NULL) {
  pl_expect_ways(before, after, files, lazy, later, earlier, full, files_after, keys, label)
}

# The same script with its tables read by base R, which keeps nothing of the path that it was
# given: which file it was is not known then, when the path was not in memory.
pl_by_base <- function(lines) {
  tables <- !grepl("cfg.csv", lines, fixed = TRUE)
  lines[tables] <- sub("readr::read_csv\\((.*), col_types = 'ddc', lazy = (LAZY|FALSE)\\)",
                       "utils::read.csv(\\1, colClasses = c('numeric', 'numeric', 'character'))",
                       lines[tables])
  lines
}

# pl_ways() for scripts that take the paths of their tables from a file which is read lazily or
# not. A reader that keeps its path says which file each table is of, so that every comparison
# says what the one of two full runs does. By base R `unsure` is said, when it is given.
pl_by_path <- function(label, before, after, files, full = pl_says(), unsure = NULL,
                       files_after = files) {
  pl_ways(label, before, after, files, full, files_after = files_after)
  if (is.null(unsure)) return(invisible(NULL))
  pl_ways(paste(label, "by base R"), pl_by_base(before), pl_by_base(after), files, full, unsure,
          unsure, unsure, files_after)
}

# The lines of a file, and a line of a script that reads one into a table.
pl_rows <- function(txt, v = seq_along(txt), id = seq_along(txt)) {
  c("id,v,txt", paste(id, v, txt, sep = ","))
}

pl_reads <- function(name, path = sprintf("'%s.csv'", name), lazy = "LAZY") {
  sprintf("%s <- readr::read_csv(%s, col_types = 'ddc', lazy = %s)", name, path, lazy)
}

# pl_ways() for a script that is run twice on files with a problem that both runs
# would find: when one of them did not look for it, it is not known to be new, or
# gone, each of the `n` times it is raised.
pl_unseen <- function(label, lines, files, code = "na_words", n = 1L) {
  pl_ways(label, lines, lines, files, later = pl_says(open = n),
          earlier = pl_says(not_before = rep(code, n)))
}

# What is said of the run of the script `after` next to that of `before` when both
# read everything.
pl_in_full <- function(before, after, files, files_after = files, keys = NULL) {
  run <- function(lines, files, baseline = NULL) {
    pl_run_on(files, gsub("LAZY", "FALSE", lines), baseline, keys = keys)
  }
  pl_compared(run(after, files_after, run(before, files)))
}

# What a run that read everything finds in `then` and the other run, which looked
# at nothing but what `lines` made of the same tables, has nothing on: the codes
# that are said to be new, and to be gone the other way round (`known`), and those
# that are not known to be (`open`).
pl_says_above <- function(read, lines, files, worse, keys = NULL) {
  run <- function(lines, files, lazy, baseline = NULL) {
    pl_run_on(files, gsub("LAZY", lazy, lines), baseline, keys = keys)
  }
  there <- pl_compared(run(read, worse, FALSE, run(c(read, lines), files, TRUE)))
  back <- pl_compared(run(c(read, lines), files, TRUE, run(read, worse, FALSE)))
  expect_identical(back[c("gone", "open")],
                   list(gone = length(there$new), open = length(there$not_before)),
                   label = paste("the other way round:", lines))
  list(known = there$new, open = there$not_before)
}

# The codes of the findings that the rules named here raise, each with the area
# of the report it belongs to, read off the rules themselves. While covr measures
# coverage, its counters are in the rules too, and what they hold is no code.
pl_rule_areas <- function(...) {
  found <- character()
  text <- function(e) if (is.character(e)) e else if (is.call(e)) unlist(lapply(as.list(e)[-1L], text))
  walk <- function(e) {
    if (!is.call(e)) return(invisible(NULL))
    if (identical(e[[1L]], quote(add)) && length(e) > 4L) {
      codes <- grep("^[a-z_]+$", text(e[[4L]]), value = TRUE)
      found[codes] <<- e[[5L]]
    }
    for (i in seq_along(e)) if (!rlang::is_missing(e[[i]])) walk(e[[i]])
  }
  for (rule in c(...)) walk(body(get(rule, asNamespace("tidyaudit"))))
  found
}

# Whether looking something up in text that was read lazily brings it into memory. Before R 4.6
# it does, as match() copies all of the text at once: merge() looks up its keys that way, and
# dplyr the names of keys and groups. An audit then knows them, and says what it says of text
# that was not read lazily.
pl_match_loads <- function() {
  text <- readr::read_csv(I("key\nid\n"), col_types = "c", lazy = TRUE)$key
  match("id", text)
  tidyaudit:::.pl_in_memory(text)
}

# Evaluates `code` with every vector that has an attribute `held` taken for one
# that is not in memory, on its own or written into an expression. No reader puts
# off a column of TRUE and FALSE, so a flag has to be made one.
pl_holding <- function(code, held = TRUE) {
  real <- tidyaudit:::.pl_in_memory
  away <- function(x) {
    if (missing(x)) return(FALSE)
    if (!is.call(x)) return(!is.null(attr(x, "held")))
    any(vapply(seq_along(x), function(i) away(x[[i]]), logical(1L)))
  }
  testthat::with_mocked_bindings(
    code, .pl_in_memory = function(x) !(held && away(x)) && real(x), .package = "tidyaudit"
  )
}

# Runs `lines` on the files `files`. The values `values` are variables in it, each
# a column of `cfg`, a table of one row that was read lazily or not.
pl_run_cfg <- function(values, lines, files, lazy, baseline = NULL) {
  cfg <- list(cfg.csv = c(paste(names(values), collapse = ","), paste(values, collapse = ",")))
  read <- c(sprintf("cfg <- readr::read_csv('cfg.csv', col_types = '%s', lazy = %s)",
                    strrep("c", length(values)), lazy), sprintf("%1$s <- cfg$%1$s", names(values)))
  pl_run_on(c(cfg, files), c(read, lines), baseline = baseline)
}
