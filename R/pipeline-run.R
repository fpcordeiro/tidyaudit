# Pipeline audit: running scripts under the tracer.
#
# PROTOTYPE. Three ways to learn where a top-level statement begins and ends,
# all feeding the same .pl_stmt_begin()/.pl_stmt_end() protocol:
#   * audit_pipeline() parses the scripts and evaluates them itself;
#   * audit_on() inside a script run with source() takes over the statements
#     that source() has not evaluated yet;
#   * audit_on() at the console or under Rscript uses a task callback.

#' Audit a Data Pipeline Without Changing It
#'
#' @description
#' **Experimental prototype.**
#'
#' Runs one or more R scripts exactly as written and records what happens to
#' every data frame along the way: each dplyr/tidyr verb, each join, each file
#' read or written. The result is a pipeline graph with summary statistics at
#' every step and automatic findings: joins that repeat or lose rows, keys
#' that only differ by case or whitespace, rows silently dropped by `NA`
#' conditions, values lost in type conversion, duplicated rows, placeholder
#' values, changes since an earlier run, and more.
#'
#' No taps, wrappers or other edits to the scripts are needed. To audit part
#' of a script, or a chunk of a report, wrap it instead:
#' `audit_pipeline({ ... })`.
#'
#' @details
#' While the scripts run, tidyaudit places instrumented stand-ins for the
#' tracked functions at the top of the search path. Calls written in your
#' scripts (`filter()`, `dplyr::left_join()`, `read_csv()`, ...) pass through
#' them; the functions themselves, and any package that calls them internally,
#' are untouched. Results are identical to an unaudited run.
#'
#' Nothing in the scripts is evaluated a second time, with one exception that
#' cannot run code of yours. To count the rows a `filter()` dropped because
#' its condition was `NA`, the condition is evaluated once more when
#' everything it calls is a function of base R, dplyr, stringr or lubridate
#' without side effects, and everything it reads is an ordinary column or
#' variable. A condition that calls anything else, or that injects anything
#' but a variable that already holds a value (`!!f()`), is left alone, and
#' the audit's `coverage` lists it as not checked. The tables your code
#' produces are inspected much as printing them would inspect them.
#'
#' One kind of data is not inspected: values that are not in memory.
#' `readr::read_csv(lazy = TRUE)` and `vroom::vroom()` return columns that
#' are parsed when your code first reads them, and warn then, once, about
#' values that do not parse. arrow converts its columns in the same way. The
#' audit reads a column only once it is in memory, so that it neither does
#' work your script may never do nor raises a reader's warning in the
#' script's place. Of a column that is not in memory it records the type and
#' nothing else. Whatever needs such a column (the missing cells and the
#' repeated rows of its table, a declared key, a join's match rates, the
#' cells a step changed, the comparison with an earlier run) is reported as
#' not examined, never as a number, as none or as fine. A step is recorded as
#' it was when it ran: a column that comes into memory later is examined in
#' the steps that follow, and the earlier ones are left as they were. The
#' same goes for anything else a step is given: the keys of a join or an
#' option handed over as a vector that is not in memory, or a variable a
#' condition names, are not read, and what the step did is reported as not
#' checked as far as it depends on them. The path of a file is known all the
#' same if its reader makes text of it that is in memory, as those of readr
#' and vroom do. A table whose names or other attributes are not in memory is
#' not followed at all. The audit's `coverage` lists what was not examined,
#' and `unchecked` holds one record for each check that was not made. To have
#' everything examined, read into memory: `lazy = FALSE` (readr's default),
#' `altrep = FALSE` (vroom), `options(arrow.use_altrep = FALSE)` (arrow). The
#' column of file names that readr and vroom add for `id` is not in memory
#' even then, in the table they return; it is in most tables made from that
#' one.
#'
#' Data frames are followed by object identity, so pipes, nested calls, helper
#' functions and loops are all traced. Changes made outside the tracked
#' functions (`df$x <- ...`, base R, other packages) are picked up at the end
#' of each top-level statement and shown as untracked steps.
#'
#' Scripts are evaluated in order in one shared environment, like running them
#' one after another in a fresh session. A file written by one script and read
#' by a later one links the two in the graph.
#'
#' @param scripts Character vector of paths to `.R` scripts, run in order.
#'   Alternatively a braced block of code, `audit_pipeline({ ... })`, which is
#'   audited in place: its assignments land in the calling environment.
#' @param name Optional name for the audit. Defaults to the script name(s).
#' @param report Path of the HTML report to write. With `NULL` (the default)
#'   the report goes to a temporary file in interactive sessions and is not
#'   written otherwise. A relative path is taken from the working directory at
#'   the time of the call, whatever the scripts do to it afterwards. The
#'   report is never written over one of the scripts that ran or over a file
#'   the pipeline read or wrote, under whatever name the path leads there. A
#'   file that is already at that path is replaced only if it is empty or is
#'   the report of an earlier audit.
#' @param open Logical. Open the report in a browser when it is written.
#' @param env Environment in which to evaluate the scripts. Defaults to a new
#'   child of the global environment.
#' @param chdir Logical. If `TRUE`, each script runs with its own directory as
#'   the working directory, like `source(chdir = TRUE)`.
#' @param echo Logical. If `TRUE`, print each statement and its visible value.
#' @param quiet Logical. If `TRUE`, do not print the summary when finished.
#' @param values Logical. If `TRUE` (the default) the audit records values
#'   from the data: the smallest and largest value, the quartiles and the
#'   total of each column, the most frequent categories of text columns,
#'   examples of unmatched join keys, and what warnings and errors say. Set to
#'   `FALSE` for an audit that records no value from the data: no cell, no
#'   minimum, maximum, mean, total or quartile, no category, no example and no
#'   message text. What remains are names, types, and counts and shares of
#'   rows. Findings that would quote a value are then stated without it, and
#'   the checks that compare totals or means are skipped. Column names are
#'   always recorded, including names that a step such as `pivot_wider()`
#'   makes out of values, and so are the paths of the files read and written.
#'   Data handed to a reader in the call itself, as in `read_csv(I(text))`, is
#'   never recorded as a path, with or without `values`. Findings taken over
#'   from a `baseline` are worded as that audit recorded them, so a baseline
#'   made with values can bring values into the comparison.
#' @param keys Optional named list giving the columns that should identify
#'   the rows of a table, by the name the table has in the script, e.g.
#'   `list(orders = "order_id", lines = c("order_id", "line"))`. Each time a
#'   table of that name is assigned, the key is checked for repeated and
#'   missing values.
#' @param baseline Optional audit of an earlier run of the same pipeline: the
#'   object returned then, or the path of one saved with [saveRDS()]. Tables
#'   are compared by name with that run, and changes in columns, types, row
#'   counts, categories and missing values are flagged. Findings are compared
#'   step by step: one is marked as new if the earlier run made the same check
#'   at the same step and found nothing, or had no such step, and as not
#'   checked before if the earlier run could not make the check. A finding of
#'   the earlier run that this one lacks is listed in the same way: as one that
#'   no longer appears, or as one that could not be looked for. If one of the
#'   two runs stopped with an error, or went on without the rest of a sourced
#'   script that did, a step it never got to counts as one it could not check,
#'   and a table is compared in the last state that both runs have. If
#'   both have an error, it is the same finding only if it stopped the
#'   same statement in both. How far a run got is known by the statements
#'   the two have in common; where an edit leaves that open, as it can
#'   within the statement that stopped, the step counts as not checked.
#'   Steps given up inside other code that handles an error, such as
#'   a block in [tryCatch()], are not on record as given up, and count
#'   as steps the run did not have. So does a line typed at the console
#'   that stopped with an error. A step is known by the table it makes and by
#'   its call, in a loop over files also by the file, and in any other loop by
#'   its order. If the script was edited in between, it is known by what is
#'   still the same of these: a file read with another function is the same
#'   step, and a table that was only given another name is the same table, if
#'   the audit knows the file it was read from or the call that made it. Two
#'   files are the same if they are in the same place, or in the same place as
#'   seen from the directory the run began in. What one of the runs does not
#'   know, because it was not in memory (see the details of
#'   [audit_pipeline()]), is not taken for a difference: a finding that depends
#'   on it is marked as not checked before, or listed as one that could not be
#'   looked for. The same goes for a problem that was found only further up, if
#'   a step in between may have made it anew, and for rows that a step left out
#'   before the earlier run had looked at them. A finding in the other rows is
#'   still marked as new if both runs left out rows by the same rule. The audit
#'   knows that when the step has the same call, with nothing in it but columns
#'   that were read and made in the same way, values that the script gives
#'   once, and common functions that take one row at a time, such as
#'   `amount > 100` or `!is.na(id)`.
#' @param messages Logical. If `TRUE`, the audit reports as the code runs:
#'   after each statement it prints one line for every join and every filter,
#'   and one for anything else that raised a finding of high or medium
#'   severity. Steps with nothing to report stay silent. The lines come from
#'   the same rules as the report. For `audit_on()`, the default `NULL` means
#'   `TRUE` when statements are typed at the console of an interactive
#'   session and `FALSE` when a script is run.
#' @param ... Advanced options overriding the profiling defaults, e.g.
#'   `sample_above = 1e6` or `max_stmt_nodes = 500`.
#'
#' @returns A `pipeline_audit` object, invisibly. Print it for a summary, or
#'   pass it to [audit_export()] to write the HTML report again. Its `flags`
#'   say what deserves a look; its `coverage` says what could not be checked,
#'   so an audit without flags is not proof that nothing is wrong. A value
#'   that was not taken because the data was not in memory is held as a
#'   marker of class `pl_unexamined` that says why, and that is an error to
#'   reckon with: it is never `0`, `NA` or `NULL`. When the
#'   run stops with an error, the error surfaces as usual and the audit of
#'   everything up to that point is kept: [audit_last()] returns it, with
#'   `failed` set to `TRUE` and `error` saying where it stopped.
#'
#' @examples
#' script <- tempfile(fileext = ".R")
#' writeLines(c(
#'   "orders <- data.frame(id = 1:6, cust = c('a', 'b', 'b', 'c', NA, 'A '),",
#'   "                     amount = c(10, 20, NA, 40, 50, 60))",
#'   "custs  <- data.frame(cust = c('a', 'b', 'b'), region = c('N', 'S', 'S'))",
#'   "big    <- dplyr::filter(orders, amount > 15)",
#'   "joined <- dplyr::left_join(big, custs, by = 'cust')"
#' ), script)
#' audit <- audit_pipeline(script, open = FALSE)
#' audit
#'
#' # The same for a block of code, with a declared key:
#' audit_pipeline({
#'   items <- data.frame(sku = c("a", "b", "b"), qty = 1:3)
#'   stock <- dplyr::count(items, sku, wt = qty)
#' }, keys = list(items = "sku"), open = FALSE)
#'
#' @family pipeline audit
#' @export
audit_pipeline <- function(scripts, name = NULL, report = NULL,
                           open = interactive(), env = NULL, chdir = FALSE,
                           echo = FALSE, quiet = FALSE, values = TRUE,
                           keys = NULL, baseline = NULL, messages = FALSE,
                           ...) {
  code <- substitute(scripts)
  block <- is.call(code) && identical(code[[1L]], quote(`{`))
  if (block) {
    if (is.null(env)) env <- parent.frame()
    scripts <- character()
  } else {
    if (!is.character(scripts) || !length(scripts) || anyNA(scripts)) {
      cli::cli_abort(
        "{.arg scripts} must be a character vector of file paths or a braced block of code."
      )
    }
    missing_files <- scripts[!file.exists(scripts)]
    if (length(missing_files)) {
      cli::cli_abort("Script{?s} not found: {.path {missing_files}}")
    }
    if (is.null(env)) env <- new.env(parent = globalenv())
  }
  if (!is.environment(env)) {
    cli::cli_abort("{.arg env} must be an environment or {.val NULL}.")
  }
  report <- .pl_check_report(report, scripts)
  # Where each script is, taken now: one of them may change the working
  # directory before the next is read.
  paths <- normalizePath(scripts, winslash = "/", mustWork = FALSE)
  messages <- .pl_messages(messages)
  if (is.null(name)) {
    name <- if (block) "code block" else {
      paste0(paste(utils::head(basename(scripts), 3L), collapse = " + "),
             if (length(scripts) > 3L) " + \u2026" else "")
    }
  }

  s <- .pl_start(name, mode = "pipeline", env = env,
                 opts = .pl_opts(values = values, keys = keys, ...),
                 baseline = baseline)
  s$report <- report
  s$open <- open
  s$quiet <- quiet
  s$messages <- messages
  # A failing pipeline still yields a report of everything up to the error,
  # and the error itself then surfaces unchanged. Leaving this function before
  # the last script has ended is a failed run, whatever made it leave: an
  # error in a statement, a script that cannot be parsed, an interrupt.
  finished <- FALSE
  on.exit(
    if (!finished) {
      .pl_fail(s)
      .pl_end(s, report, open, quiet)
    },
    add = TRUE
  )
  # Whatever becomes of that, no audit is left running behind this call.
  on.exit(try(.pl_let_go(s), silent = TRUE), add = TRUE)
  if (block) {
    .pl_run_block(s, code, env, echo = echo)
  } else {
    for (i in seq_along(scripts)) {
      # A script that asks which file it is looks for `ofile` in the first
      # frame of the call stack, where source() keeps it. Run from here, that
      # frame is this one.
      ofile <- scripts[[i]]
      .pl_run_script(s, .pl_script_path(scripts[[i]], paths[[i]]), env, echo = echo,
                     chdir = isTRUE(chdir), label = scripts[[i]])
    }
  }
  finished <- TRUE
  invisible(.pl_end(s, report, open, quiet))
}

#' Audit a Script From the Inside
#'
#' @description
#' **Experimental prototype.**
#'
#' Put `tidyaudit::audit_on()` at the top of a script and, optionally,
#' `tidyaudit::audit_off()` at the bottom. Everything in between is recorded
#' exactly as [audit_pipeline()] would record it, however the script is run:
#' with `source()` (including an editor's Source button), with `Rscript`, or
#' line by line at the console.
#'
#' @details
#' Without an explicit `audit_off()`, the audit finishes when the sourced file
#' ends or when the `Rscript` session exits. At the console, call
#' `audit_off()` to finish. A script that stops with an error leaves an audit
#' as well, marked as failed. So does one that ends the session itself, with
#' `quit()` or through its own `options(error = )`: that audit is marked as
#' failed when an error went unhandled or the exit status is not 0. (A status
#' that a reader had deferred is not read to find out: `coverage` then says
#' that the outcome is not known.) The same holds when the script calls
#' `audit_off()` on its way out, from its error option or from `.Last()`.
#'
#' To see errors that nothing handles, `audit_on()` written as a statement of
#' its own in a script run with `Rscript` registers a handler for the session
#' (see [globalCallingHandlers()]). `audit_off()` written as a statement of
#' its own removes it again. Ended any other way, the audit leaves the
#' handler in place, where it does nothing, until the session closes. Any
#' other handlers are left as they were.
#'
#' Under `Rscript` there is no browser to open, so pass `report` to say where
#' the HTML file should go.
#'
#' Typed at the console, `audit_on()` also reports as you work: each join and
#' each filter you run prints one line saying what it did to the rows, and
#' anything else that raises a finding says so. Use `messages = FALSE` to
#' keep the console quiet, and `open = FALSE` if no report should open when
#' the audit ends.
#'
#' @inheritParams audit_pipeline
#'
#' @returns `audit_on()` returns `NULL` invisibly. `audit_off()` returns the
#'   `pipeline_audit` object invisibly; [audit_last()] retrieves it later.
#'
#' @examples
#' \dontrun{
#' tidyaudit::audit_on(report = "orders-audit.html")
#'
#' orders <- readr::read_csv("orders.csv")
#' clean  <- dplyr::filter(orders, amount > 0)
#'
#' tidyaudit::audit_off()
#' }
#'
#' @family pipeline audit
#' @export
audit_on <- function(name = NULL, report = NULL, open = interactive(),
                     quiet = FALSE, values = TRUE, keys = NULL,
                     baseline = NULL, messages = NULL, ...) {
  env <- parent.frame()
  frame <- .pl_source_frame()
  file <- if (is.null(frame)) .pl_rscript_file() else .pl_source_file(frame)
  if (is.null(name)) name <- if (is.null(file)) "session" else basename(file)
  path <- if (is.null(frame)) file else .pl_source_path(frame, file)
  report <- .pl_check_report(report, path)
  # Typed at the console, as opposed to written in a script that is being run.
  console <- is.null(frame) && interactive()
  messages <- .pl_messages(messages, console = console)

  s <- .pl_start(name, mode = "tags", env = env,
                 opts = .pl_opts(values = values, keys = keys, ...),
                 baseline = baseline)
  # An audit that cannot be set up is not left half running.
  ready <- FALSE
  on.exit(if (!ready) .pl_cancel(s), add = TRUE)
  s$report <- report
  s$open <- open
  s$quiet <- quiet
  s$messages <- messages
  if (console && messages && !isTRUE(quiet)) {
    cli::cli_alert_info(
      "Auditing this session. Joins, filters and findings are reported as you go; {.fn audit_off} ends the audit."
    )
  }

  taken <- !is.null(frame) && .pl_takeover(s, frame, file, path)
  if (!taken) {
    .pl_script_begin(s, file %||% "<session>", n_stmts = NA_integer_)
    .pl_stmt_begin(s)
    addTaskCallback(.pl_task_callback, name = "tidyaudit-pipeline")
    s$callback <- TRUE
    if (!interactive()) {
      # Under Rscript nothing marks the end of the script but the session
      # closing, and R reports a statement only once it has completed. So the
      # audit watches for errors that nothing handles, and for whether R ran
      # `.Last()` on its way out; see .pl_session_exit().
      s$watch_exit <- TRUE
      s$errmsg <- geterrmessage()
      .pl_watch_exit()
      .pl_watch_errors(s)
    }
  }
  ready <- TRUE
  invisible(NULL)
}

#' @rdname audit_on
#' @export
audit_off <- function() {
  s <- .pl$session
  if (is.null(s)) {
    cli::cli_abort(c(
      "No pipeline audit is running.",
      "i" = "Start one with {.fn audit_on}, or run scripts with {.fn audit_pipeline}."
    ))
  }
  if (identical(s$mode, "pipeline")) {
    cli::cli_abort("{.fn audit_off} cannot stop an {.fn audit_pipeline} run.")
  }
  # Whatever becomes of ending it, no audit is left running behind this call.
  on.exit(try(.pl_let_go(s), silent = TRUE), add = TRUE)
  # A script may end its audit on the way out of a run that is failing: from
  # its error option, from `.Last()`, from a `finally`. What is known about
  # the run at that moment counts just as it does when the session closes
  # with the audit still running.
  end <- .pl_exit_verdict(.pl_exit_facts(s, closing = FALSE))
  if (end$failed) .pl_fail(s, end$message, end$status)
  s$exit_unread <- end$unread
  invisible(.pl_end(s))
}

#' Retrieve the Most Recent Pipeline Audit
#'
#' Returns the result of the last [audit_pipeline()] run or
#' [audit_on()]/[audit_off()] session, including one that ended because the
#' script failed.
#'
#' @returns A `pipeline_audit` object, or `NULL` if no audit has finished in
#'   this session.
#'
#' @examples
#' audit_last()
#'
#' @family pipeline audit
#' @export
audit_last <- function() .pl$last


# -- Session lifecycle --------------------------------------------------------

# The report must be an HTML file of its own: a mistyped argument must never
# overwrite one of the scripts being audited. Returns the path made absolute.
# The report is written when the audit ends, and by then the script may have
# changed the working directory, or source(chdir = TRUE) may have gone back to
# the one it started from; a relative path would then name another file.
#
# Whether the report is one of the scripts is a question about files, not
# about paths: a link, or a file system that ignores letter case, gives one
# file two names. It is asked again when the report is written, of every
# script that ran and every file the pipeline read or wrote; see .pl_export().
.pl_check_report <- function(report, scripts = NULL) {
  if (is.null(report)) return(NULL)
  call <- rlang::caller_env()
  if (!is.character(report) || length(report) != 1L || is.na(report) ||
      !tolower(tools::file_ext(report)) %in% c("html", "htm")) {
    cli::cli_abort("{.arg report} must be the path of an {.file .html} file.", call = call)
  }
  if (!dir.exists(dirname(report))) {
    cli::cli_abort("The folder for {.arg report} does not exist: {.path {dirname(report)}}",
                   call = call)
  }
  report <- .pl_abs_path(report)
  if (.pl_is_one_of(report, as.character(scripts))) {
    cli::cli_abort("{.arg report} must not be one of the scripts.", call = call)
  }
  report
}

# TRUE when `a` and `b` are one file under two names, so that writing to
# either changes the other. A path that leads nowhere yet is no file.
#
# normalizePath() sees through symbolic links, `..` and, where the file system
# ignores it, letter case. A hard link it cannot see: that is a second name
# which no path says anything about. Such a name shares the size and the times
# of the file to the last digit, and its content, which is what is compared.
.pl_same_file <- function(a, b) {
  ok <- function(p) is.character(p) && length(p) == 1L && !is.na(p) && nzchar(p)
  if (!ok(a) || !ok(b) || !file.exists(a) || !file.exists(b)) return(FALSE)
  full <- function(p) normalizePath(p, winslash = "/", mustWork = FALSE)
  if (identical(full(a), full(b))) return(TRUE)
  ia <- file.info(a, extra_cols = FALSE)
  ib <- file.info(b, extra_cols = FALSE)
  if (isTRUE(ia$isdir) || isTRUE(ib$isdir) || is.na(ia$size) || is.na(ib$size)) return(FALSE)
  alike <- identical(ia$size, ib$size) && identical(ia$mtime, ib$mtime) &&
    identical(ia$ctime, ib$ctime)
  # An empty file has no content to compare. Neither has a pipe or a device,
  # which reports no size either and must not be opened to find out: reading
  # one waits for whoever writes to it.
  if (!alike || ia$size == 0) return(alike)
  identical(.pl_file_ends(a, ia$size), .pl_file_ends(b, ib$size))
}

# TRUE for a file with content that stays where it is, so that reading it a
# second time gives what the first reading gave and does not wait. A pipe, a
# terminal and a device report no size: what was read from one is gone, and
# opening it again waits for somebody to write.
.pl_regular_file <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path)) return(FALSE)
  # A link is asked about the file behind it: on Windows the link itself
  # reports no size.
  info <- file.info(normalizePath(path, winslash = "/", mustWork = FALSE), extra_cols = FALSE)
  isFALSE(info$isdir) && isTRUE(info$size > 0)
}

# A value put into a call in place of the expression that gave it. A call or
# a name held as a value would be evaluated there, so it is quoted.
.pl_inline <- function(value) {
  if (is.language(value)) as.call(list(quote, value)) else value
}

# The first and the last bytes of a file: enough to tell two files apart
# without reading a large one from end to end.
.pl_file_ends <- function(path, size, n = 65536L) {
  tryCatch({
    con <- file(path, open = "rb")
    on.exit(close(con), add = TRUE)
    head <- readBin(con, "raw", n = min(n, size))
    if (size <= n) return(head)
    seek(con, where = size - n)
    list(head, readBin(con, "raw", n = n))
  }, error = function(e) NULL)
}

.pl_is_one_of <- function(path, files) {
  any(vapply(files, function(f) .pl_same_file(path, f), logical(1L)))
}

# What the report of audit `x` must not be written over: the scripts that
# ran, and the files the pipeline read and wrote.
.pl_protected <- function(x) {
  scripts <- unlist(lapply(x$scripts, function(sc) sc$full), use.names = FALSE)
  files <- Filter(function(f) identical(f$kind, "file"), x$files)
  keys <- vapply(files, function(f) f$key %||% NA_character_, character(1L))
  unique(stats::na.omit(c(scripts, unname(keys))))
}

# The absolute path of a file that may not exist yet, in a folder that does.
# normalizePath() alone returns such a path as it was given.
.pl_abs_path <- function(path) {
  dir <- normalizePath(dirname(path), winslash = "/", mustWork = FALSE)
  paste0(sub("/+$", "", dir), "/", basename(path))
}

# The path to read a script from: the one it was given by for as long as that
# still leads to the same file, so that messages and source references name it
# the way the user did, and its absolute path once it does not.
.pl_script_path <- function(given, absolute) {
  same <- file.exists(given) &&
    identical(normalizePath(given, winslash = "/", mustWork = FALSE), absolute)
  if (same) given else absolute
}

.pl_check_keys <- function(keys, call = rlang::caller_env()) {
  if (is.null(keys)) return(NULL)
  ok <- is.list(keys) && !is.null(names(keys)) && all(nzchar(names(keys))) &&
    !anyDuplicated(names(keys)) &&
    all(vapply(keys, function(k) {
      is.character(k) && length(k) > 0L && !anyNA(k) && all(nzchar(k))
    }, logical(1L)))
  if (!ok) {
    cli::cli_abort(c(
      "{.arg keys} must be a named list of column names.",
      "i" = "For example {.code list(orders = \"order_id\", lines = c(\"order_id\", \"line\"))}."
    ), call = call)
  }
  # Copies, for the reason given at .pl_col_names(): what was declared with
  # `list(orders = key(orders))` stays what it was when it was declared, and
  # stays declared for the tables it was declared for.
  keys <- lapply(keys, function(k) k[seq_along(k)])
  names(keys) <- names(keys)[seq_along(keys)]
  keys
}

.pl_opts <- function(values = TRUE, keys = NULL, ...) {
  opts <- .pl_default_opts()
  extra <- list(...)
  unknown <- setdiff(names(extra), names(opts))
  if (length(unknown) || (length(extra) && is.null(names(extra)))) {
    cli::cli_abort(c(
      "Unknown option{?s}: {.arg {unknown}}",
      "i" = "Available: {.arg {names(opts)}}"
    ), call = rlang::caller_env())
  }
  opts[names(extra)] <- extra
  opts$values <- isTRUE(values)
  opts$keys <- .pl_check_keys(keys, call = rlang::caller_env())
  opts
}

.pl_start <- function(name, mode, env, opts, baseline = NULL) {
  baseline <- .pl_read_baseline(baseline, call = rlang::caller_env())
  if (!is.null(.pl$session)) {
    cli::cli_abort(c(
      "A pipeline audit is already running.",
      "i" = "Finish it with {.fn audit_off} first."
    ), call = rlang::caller_env())
  }
  s <- .pl_new_session(name, mode, env, opts)
  s$baseline <- baseline
  # A session that closes while the audit is running takes the audit with it:
  # the script called quit(), its error option did, or, under Rscript, it
  # simply reached its end.
  if (!interactive()) reg.finalizer(s, .pl_session_exit, onexit = TRUE)
  # Data frames that already exist are inputs to explain only if used.
  for (nm in .pl_env_names(env)) {
    val <- get0(nm, envir = env, inherits = FALSE)
    if (.pl_any_table(val)) s$seen[[nm]] <- rlang::obj_address(val)
  }
  .pl$session <- s
  tryCatch(.pl_install_shims(), error = function(e) {
    .pl$session <- NULL
    .pl_remove_shims()
    cli::cli_abort("Could not start the pipeline audit.", parent = e)
  })
  s
}

# Take down an audit that could not finish starting. Nothing was recorded, so
# there is nothing to deliver.
.pl_cancel <- function(s) {
  if (!identical(.pl$session, s)) return(invisible(NULL))
  try(removeTaskCallback("tidyaudit-pipeline"), silent = TRUE)
  try(.pl_unwatch_errors(s), silent = TRUE)
  .pl$session <- NULL
  .pl_remove_shims()
  invisible(NULL)
}

# End an audit: close it and deliver its result.
.pl_end <- function(s, report = s$report, open = s$open, quiet = s$quiet) {
  invisible(.pl_deliver(.pl_finish(s), report, open, quiet))
}

# Close the session and build the result. Safe to call more than once.
#
# However this is left, the audit is over: the session is given up and the
# stand-ins come off the search path, so that nothing of it stands in the way
# of the script or of the next audit. Closing what is still open is the last
# of the recording. What goes wrong in it is noted, like any other failure of
# the audit's own, and the result is put together from what there is.
.pl_finish <- function(s) {
  if (!identical(.pl$session, s)) return(.pl$last)
  on.exit(try(.pl_let_go(s), silent = TRUE), add = TRUE)
  if (isTRUE(s$callback)) {
    try(removeTaskCallback("tidyaudit-pipeline"), silent = TRUE)
  }
  .pl_unwatch_errors(s)
  tryCatch(.pl_close_open(s), error = function(e) .pl_note(s, "closing the audit failed", e))
  try(.pl_let_go(s), silent = TRUE)
  result <- tryCatch(.pl_result(s), error = function(e) {
    cli::cli_warn("Could not assemble the pipeline audit: {conditionMessage(e)}")
    NULL
  })
  .pl$last <- result
  result
}

# Give the session up and take the stand-ins off the search path. The session
# goes first, so that it is gone whatever becomes of the rest. Does nothing
# once that is done.
.pl_let_go <- function(s) {
  if (!identical(.pl$session, s)) return(invisible(NULL))
  .pl$session <- NULL
  if (isTRUE(s$callback)) try(removeTaskCallback("tidyaudit-pipeline"), silent = TRUE)
  .pl_remove_shims()
  invisible(NULL)
}

# Close the statements and scripts that are still open.
.pl_close_open <- function(s) {
  # A run that ends without having failed handled whatever failed inside it,
  # even if the statement that did the handling never got to complete (it
  # called audit_off(), or quit()).
  if (!isTRUE(s$failed)) .pl_caught(s)
  .pl_tag_rest_end(s)
  open <- s$stmt_stack
  while (length(s$stmt_stack)) .pl_stmt_end(s)
  # At the console and under Rscript a statement is always open: the one that
  # called audit_off(), or the one that would have come next. With nothing in
  # it, it is not a statement of the pipeline.
  if (isTRUE(s$callback)) {
    for (sid in open) {
      stmt <- s$stmts[[sid]]
      if (!is.null(stmt) && !length(stmt$nodes) && !length(stmt$assigned) &&
          is.null(stmt$error) && !.pl_code_matters(stmt$code)) {
        rm(list = sid, envir = s$stmts)
      }
    }
  }
  while (!is.null(s$script)) .pl_script_end(s)
  invisible(NULL)
}

# Write the report (if asked for) and print the summary.
.pl_deliver <- function(result, report, open, quiet) {
  if (is.null(result) || isTRUE(result$delivered)) return(invisible(result))
  path <- NULL
  if (!is.null(report) || (isTRUE(open) && interactive())) {
    path <- tryCatch(
      .pl_export(result, report, open = open),
      error = function(e) {
        cli::cli_warn("Could not write the audit report: {conditionMessage(e)}")
        NULL
      }
    )
  }
  result$report <- path
  result$delivered <- TRUE
  .pl$last <- result
  if (!isTRUE(quiet)) print(result)
  invisible(result)
}


# -- Evaluating statements ----------------------------------------------------

# `path` is how the script is shown; `file` is where it can be read from now,
# when that is not the same thing. The audit keeps where the file is, so that
# its report is never written over it.
#
# Opening and closing a script is work of the audit's own, done in the middle
# of a statement when one script runs another; see .pl_own_code().
.pl_script_begin <- function(s, path, n_stmts, file = path) {
  invisible(.pl_own_code(s, "warning at the start of a script",
                         .pl_script_open(s, path, n_stmts, file)))
}

.pl_script_end <- function(s, id = s$script, failed = FALSE) {
  invisible(.pl_own_code(s, "warning at the end of a script", .pl_script_close(s, id, failed)))
}

.pl_script_open <- function(s, path, n_stmts, file = path) {
  id <- paste0("p", length(s$scripts) + 1L)
  # A copy, as in .pl_path_info().
  path <- path[seq_along(path)]
  known <- is.character(file) && length(file) == 1L && !is.na(file) && file.exists(file)
  s$scripts[[id]] <- list(
    id = id, path = path, name = basename(path), n_stmts = n_stmts,
    full = if (known) normalizePath(file, winslash = "/", mustWork = FALSE),
    t0 = .pl_now(), duration = NA_real_, parent = s$script, status = "ok"
  )
  s$script <- id
  invisible(id)
}

.pl_script_close <- function(s, id = s$script, failed = FALSE) {
  if (is.null(id) || is.null(s$scripts[[id]])) return(invisible(NULL))
  sc <- s$scripts[[id]]
  if (is.na(sc$duration)) sc$duration <- .pl_now() - sc$t0
  if (failed) sc$status <- "failed"
  s$scripts[[id]] <- sc
  s$script <- sc$parent
  invisible(NULL)
}

# Run one script, statement by statement. Returns what the last statement
# returned, as withVisible() gives it, or NULL for a script without any: the
# value source() hands back.
.pl_run_script <- function(s, file, env, echo = FALSE, chdir = FALSE, label = file,
                           call = NULL) {
  id <- .pl_script_begin(s, label, n_stmts = NA_integer_, file = file)
  done <- FALSE
  # However this is left, the script is closed: a caller that handles the
  # error carries on in its own script, not in this one.
  on.exit(if (identical(.pl$session, s)) {
    if (done) .pl_script_end(s, id) else .pl_script_unwound(s, id)
  }, add = TRUE)
  # A script that cannot be parsed stops before its first statement, so the
  # script itself carries the error. Raised from source(), the error names
  # that call, as it does without the audit.
  # The file is read once. It may not be there to read a second time (a pipe
  # is not), and a file read twice can be two different scripts.
  unread <- NULL
  lines <- NULL
  exprs <- tryCatch({
    lines <- readLines(file, warn = FALSE)
    parse(text = lines, keep.source = TRUE,
          srcfile = srcfilecopy(file, lines, isFile = TRUE))
  }, error = function(e) {
    unread <<- e
    NULL
  })
  if (!is.null(unread)) {
    .pl_fault(s, script = id, message = .pl_valid_text(conditionMessage(unread)))
    stop(if (is.null(call)) unread else simpleError(conditionMessage(unread), call))
  }
  # Source text is read up front: the file may move out of reach once the
  # script changes the working directory.
  src <- .pl_own_code(s, "warning while reading a script",
                      .pl_srcref_text(attr(exprs, "srcref"), length(exprs), exprs))
  sc <- s$scripts[[id]]
  sc$n_stmts <- length(exprs)
  s$scripts[[id]] <- sc
  # The lines above need the source references. What is evaluated keeps them
  # only if the session does, so a function the script defines prints the same
  # with and without the audit.
  if (!isTRUE(getOption("keep.source"))) exprs <- parse(text = lines, keep.source = FALSE)
  # As in source(): `chdir` is looked at once the file was read, and there is
  # nowhere to go for a file that is named without a folder.
  if (chdir) {
    path <- dirname(file)
    if (path != ".") {
      owd <- getwd()
      if (is.null(owd)) {
        stop(simpleError("cannot 'chdir' as current directory is unknown", call))
      }
      on.exit(setwd(owd), add = TRUE)
      setwd(path)
    }
  }
  out <- NULL
  for (i in seq_along(exprs)) {
    out <- .pl_eval_stmt(s, exprs[[i]], env, code = src$code[[i]],
                         line1 = src$line1[[i]], line2 = src$line2[[i]],
                         echo = echo, calls = src$calls[[i]])
    if (isTRUE(echo) && isTRUE(out$visible)) print(out$value)
  }
  done <- TRUE
  out
}

# A braced block passed to audit_pipeline(), audited statement by statement.
.pl_run_block <- function(s, code, env, echo = FALSE) {
  stmts <- as.list(code)[-1L]
  refs <- attr(code, "srcref")
  refs <- if (length(refs) == length(stmts) + 1L) refs[-1L] else NULL
  file <- tryCatch(attr(refs[[1L]], "srcfile")$filename, error = function(e) NULL)
  src <- .pl_own_code(s, "warning while reading a script",
                      .pl_srcref_text(refs, length(stmts), code))
  label <- if (is.character(file) && length(file) == 1L && nzchar(file)) file else "<code block>"
  id <- .pl_script_begin(s, label, length(stmts))
  done <- FALSE
  on.exit(if (identical(.pl$session, s)) .pl_script_end(s, id, failed = !done),
          add = TRUE)
  for (i in seq_along(stmts)) {
    out <- .pl_eval_stmt(s, stmts[[i]], env, code = src$code[[i]],
                         line1 = src$line1[[i]], line2 = src$line2[[i]],
                         echo = echo, calls = src$calls[[i]])
    if (isTRUE(echo) && isTRUE(out$visible)) print(out$value)
  }
  done <- TRUE
  invisible(NULL)
}

# Source text and line range of each top-level expression, and where each
# function call inside it is written (when `parsed` carries parse data).
.pl_srcref_text <- function(srcrefs, n, parsed = NULL) {
  code <- vector("list", n)
  calls <- vector("list", n)
  line1 <- rep(NA_integer_, n)
  line2 <- rep(NA_integer_, n)
  tokens <- if (is.null(parsed)) NULL else {
    tryCatch(utils::getParseData(parsed), error = function(e) NULL)
  }
  if (!is.null(tokens)) {
    tokens <- tokens[tokens$token == "SYMBOL_FUNCTION_CALL", , drop = FALSE]
  }
  for (i in seq_len(n)) {
    if (length(srcrefs) < i || is.null(srcrefs[[i]])) next
    sr <- srcrefs[[i]]
    code[[i]] <- tryCatch(paste(as.character(sr), collapse = "\n"),
                          error = function(e) NULL)
    line1[[i]] <- sr[[1L]]
    line2[[i]] <- sr[[3L]]
    if (!is.null(tokens) && nrow(tokens)) {
      inside <- tokens$line1 >= sr[[1L]] & tokens$line2 <= sr[[3L]]
      calls[[i]] <- list(text = tokens$text[inside], line = tokens$line1[inside])
    }
  }
  list(code = code, line1 = line1, line2 = line2, calls = calls)
}

# Evaluate one top-level statement as part of session `s`. Warnings, messages
# and errors are recorded and then left to propagate exactly as usual.
.pl_eval_stmt <- function(s, expr, env, code = NULL, line1 = NA_integer_,
                          line2 = NA_integer_, echo = FALSE, calls = NULL) {
  if (isTRUE(echo) && !is.null(code)) {
    cat(paste0("> ", gsub("\n", "\n+ ", code, fixed = TRUE)), "\n", sep = "")
  }
  sid <- .pl_stmt_begin(s, expr, code = code, line1 = line1, line2 = line2,
                        calls = calls)
  update <- function(field, value) {
    if (!identical(.pl$session, s)) return(invisible(NULL))
    stmt <- s$stmts[[sid]]
    stmt[[field]] <- value
    s$stmts[[sid]] <- stmt
    invisible(NULL)
  }
  # A loop can warn many thousands of times. Every warning is counted, and
  # what is kept is each different text once, up to a limit.
  warned <- function(text) {
    if (!identical(.pl$session, s)) return(invisible(NULL))
    stmt <- s$stmts[[sid]]
    if (is.null(stmt)) return(invisible(NULL))
    stmt$n_warnings <- (stmt$n_warnings %||% 0L) + 1L
    if (!text %in% stmt$warnings) {
      if (length(stmt$warnings) < .pl_max_warnings) {
        stmt$warnings <- c(stmt$warnings, text)
      } else {
        stmt$warnings_more <- TRUE
      }
    }
    s$stmts[[sid]] <- stmt
    n <- length(s$stack)
    if (n) s$stack[[n]]$warnings <- .pl_keep_text(s$stack[[n]]$warnings, text)
    invisible(NULL)
  }
  # The handlers only take notes. Whether the statement really failed is
  # decided by whether control comes back here: an error that user code
  # catches further in never unwinds this frame.
  completed <- FALSE
  on.exit(if (!completed) .pl_stmt_unwound(s, sid), add = TRUE)
  out <- withCallingHandlers(
    withVisible(eval(expr, env)),
    warning = function(w) warned(.pl_cnd_text(s, w)),
    error = function(e) {
      update("error", .pl_cnd_text(s, e))
      update("error_at", .pl_tick(s))
    },
    interrupt = function(i) {
      update("error", "Interrupted.")
      update("error_at", .pl_tick(s))
    }
  )
  completed <- TRUE
  # An error that was signalled but handled inside the statement is not a
  # failure of the statement, and whatever unwound inside it was handled.
  update("error", NULL)
  update("error_at", NULL)
  if (identical(.pl$session, s)) .pl_caught(s)
  if (identical(.pl$session, s) && identical(s$stmt, sid)) .pl_stmt_end(s)
  out
}

# What a condition says, as the audit keeps it: always one text. Messages quote
# data freely ("In group 1: `patient = ...`"), so without `values` the text is
# withheld.
#
# conditionMessage() asks the class of the condition what it says, and that can
# read anything the condition holds. A script can put a value of its data into
# one and never look at it: signalled for its class alone, or caught by it. So
# the class is asked only when all of the condition is in memory. Otherwise
# what stands as its message is taken as it is, if that is in memory.
.pl_cnd_text <- function(s, cnd) {
  if (!isTRUE(s$opts$values)) return(.pl_withheld)
  text <- if (.pl_in_memory(cnd)) {
    conditionMessage(cnd)
  } else if (is.list(cnd) || is.environment(cnd)) {
    .pl_taken(.subset2(cnd, "message"), "message")
  }
  if (.pl_is_away(text)) return(.pl_unread_text)
  text <- .pl_valid_text(as.character(text))
  # A copy, as in .pl_path_info().
  if (length(text) == 1L && !is.na(text)) text[1L] else paste(text, collapse = "\n")
}

.pl_withheld <- "(text withheld: the audit was run with values = FALSE)"
.pl_unread_text <- "(the text was not in memory when the audit looked)"

# Different warnings kept for one statement, and for one step.
.pl_max_warnings <- 100L

# `texts` with `text` added, unless it is there already or there is no room.
.pl_keep_text <- function(texts, text, max = .pl_max_warnings) {
  if (text %in% texts || length(texts) >= max) texts else c(texts, text)
}

# Control left a statement without finishing it. That closes the statement,
# and whatever it left open, but says nothing yet about the run: a script
# sourced inside `tryCatch()` fails and the script that sourced it carries on.
# The run has failed when the outermost statement goes the same way.
.pl_stmt_unwound <- function(s, sid) {
  if (!identical(.pl$session, s)) return(invisible(NULL))
  tryCatch({
    stmt <- s$stmts[[sid]]
    if (is.null(stmt$error)) stmt$error <- "Stopped before completing."
    s$stmts[[sid]] <- stmt
    if (!is.null(stmt$script) && !is.null(s$scripts[[stmt$script]])) {
      s$scripts[[stmt$script]]$status <- "failed"
    }
    # One error is seen by every statement around it before any of them
    # unwinds. An error this statement saw only after a statement inside it
    # had unwound is therefore another one: the first was handled, and this
    # is a failure of its own.
    now <- .pl_tick(s)
    if (length(s$unwinding) && isTRUE(stmt$error_at > s$unwound_at)) .pl_caught(s)
    if (!length(s$unwinding)) s$unwound_at <- now
    s$unwinding <- c(s$unwinding, sid)
    .pl_fault(s, stmt = sid, message = stmt$error)

    while (sid %in% s$stmt_stack) .pl_stmt_end(s)
    if (!length(s$stmt_stack)) {
      s$failed <- TRUE
      # A tagged script has no caller of ours to finish the audit, unless
      # source() itself was given that job.
      if (identical(s$mode, "tags") && !isTRUE(s$exit_hook)) {
        .pl_end(s)
      }
    }
  }, error = function(e) NULL)
  invisible(NULL)
}

# Control left a script without finishing it. When what stopped it is a
# failure of its own (it could not be parsed), the script is where the error
# began, and its unwinding counts as that of a statement would: an error the
# statement around it sees after this moment is another one.
.pl_script_unwound <- function(s, id) {
  fault <- s$fault
  if (!is.null(fault) && is.null(fault$stmt) && identical(fault$script, id)) {
    if (!length(s$unwinding)) s$unwound_at <- .pl_tick(s)
    s$unwinding <- c(s$unwinding, paste0("script:", id))
  }
  .pl_script_end(s, id, failed = TRUE)
}

# A counter that orders the errors statements see and the moments they unwind.
.pl_tick <- function(s) {
  s$tick <- (s$tick %||% 0L) + 1L
  s$tick
}

# Where a failure began: the innermost statement or script it was seen in.
# Kept until the failure turns out to have been handled.
.pl_fault <- function(s, stmt = NULL, script = NULL, message = NULL) {
  if (!identical(.pl$session, s) || !is.null(s$fault)) return(invisible(NULL))
  # A copy, as in .pl_path_info(): a script that handles the error can keep
  # what it says.
  message <- message[seq_along(message)]
  s$fault <- list(stmt = stmt, script = script, message = message)
  if (is.null(stmt) && !is.null(script) && !is.null(s$scripts[[script]])) {
    sc <- s$scripts[[script]]
    sc$error <- message
    sc$status <- "failed"
    s$scripts[[script]] <- sc
  }
  invisible(NULL)
}

# A statement completed, so whatever failed inside it was handled there.
.pl_caught <- function(s) {
  if (!length(s$unwinding) && is.null(s$fault)) return(invisible(NULL))
  # The first statement to unwind is where the error happened; the others only
  # stood between it and its handler.
  origin <- if (length(s$unwinding)) s$unwinding[[1L]] else NULL
  if (!is.null(origin) && !is.null(s$stmts[[origin]])) {
    stmt <- s$stmts[[origin]]
    stmt$caught <- TRUE
    s$stmts[[origin]] <- stmt
  }
  fault <- s$fault
  if (is.null(fault$stmt) && !is.null(fault$script) && !is.null(s$scripts[[fault$script]])) {
    sc <- s$scripts[[fault$script]]
    sc$caught <- TRUE
    s$scripts[[fault$script]] <- sc
  }
  s$unwinding <- character()
  s$unwound_at <- NULL
  s$fault <- NULL
  invisible(NULL)
}

# The run is over and did not get to its end. `message` is used when nothing
# more specific is known about why. `status` is given when no error stopped
# the run and the script ended the session itself, with that exit status: the
# report then says so, and does not call it an error.
.pl_fail <- function(s, message = NULL, status = NULL) {
  if (!identical(.pl$session, s)) return(invisible(NULL))
  # No error is on its way out when the script leaves with a status, so one
  # that is still on record was handled: it is a finding, not what ended
  # the run.
  if (!is.null(status)) .pl_caught(s)
  if (is.null(s$fault)) {
    sid <- s$stmt
    stmt <- if (is.null(sid)) NULL else s$stmts[[sid]]
    known <- !is.null(stmt) && !is.null(stmt$error)
    if (!is.null(stmt)) {
      if (!known) stmt$error <- message %||% "Stopped before completing."
      s$stmts[[sid]] <- stmt
      if (!is.null(stmt$script) && !is.null(s$scripts[[stmt$script]])) {
        s$scripts[[stmt$script]]$status <- "failed"
      }
      .pl_fault(s, stmt = sid, message = stmt$error)
    } else {
      .pl_fault(s, script = s$script,
                message = message %||% "Stopped before completing.")
    }
    if (!known && !is.null(status) && !is.null(s$fault)) s$fault$status <- status
  }
  s$failed <- TRUE
  invisible(NULL)
}

# Replacement for source() inside an audited run, so that a master script that
# sources the steps of a pipeline is audited statement by statement too. It
# returns what source() returns.
#
# It is installed with the formals of base::source() (.pl_source_shim()), so
# its arguments are matched exactly as R matches them: by position, by partial
# name, with the same defaults. A script is run here, statement by statement,
# when the call says no more than which file, where, and whether to echo or
# change directory. Any other call is handed on to source() itself.
#
# Either way the audit has to know two things, and works them out here, once:
# which file is run, because a script that ran must never be replaced by the
# report, and where it runs, because the scripts of audit_pipeline() share an
# environment of their own and not the global one. Whatever else the call
# says is left to be evaluated if and when source() would. source() looks at
# `local` first, then at `echo`, and stops there if it can make nothing of
# them; it does not look at `file` at all when it is given `exprs`, and at
# `chdir` only when it has read the file. So it is done here in the same order,
# and a call that will not come to `file` is handed on with that not evaluated.
.pl_source <- function(file, local = FALSE, echo = FALSE, chdir = FALSE) {
  given <- names(match.call(expand.dots = FALSE))[-1L]
  s <- .pl$session
  if (is.null(s)) {
    call <- sys.call()
    call[[1L]] <- quote(base::source)
    return(eval(call, parent.frame()))
  }
  where <- if (isTRUE(local)) parent.frame()
           else if (!isFALSE(local)) local
           else if (identical(s$mode, "pipeline")) s$env
           else globalenv()
  flag <- function(x) isTRUE(x) || isFALSE(x)
  goes_on <- is.environment(where) && (!"echo" %in% given || flag(echo))
  reads <- goes_on && "file" %in% given && !"exprs" %in% given
  script <- NULL
  if (reads) {
    # Where source() keeps the name of the file it is running, for the scripts
    # that look it up there (`sys.frame(1)$ofile`).
    ofile <- file
    plain <- .pl_bare_path(file)
    if (is.character(plain) && length(plain) == 1L && !is.na(plain) && file.exists(plain)) {
      script <- plain
    }
  }
  followed <- !s$paused && !is.null(script)
  if (followed && all(given %in% c("file", "local", "echo", "chdir"))) {
    return(invisible(.pl_run_script(s, script, where, echo = echo, chdir = chdir,
                                    call = sys.call())))
  }

  # Handed on: the call as it was written, with what was worked out above in
  # place of the expressions that gave it, so that none is evaluated a second
  # time. A constant needs no replacing. `local` is replaced whenever it was
  # given: an expression that came to FALSE here may not come to FALSE again.
  # Anything but an environment for it is for source() to refuse, in its own
  # words, and so is an `echo` that is neither TRUE nor FALSE.
  written <- sys.call()
  call <- match.call(expand.dots = FALSE)
  call[[1L]] <- quote(source)
  if (reads && is.language(call$file)) call["file"] <- list(.pl_inline(file))
  if (is.environment(where) && is.language(call$echo)) call["echo"] <- list(.pl_inline(echo))
  if ("local" %in% given || !identical(where, globalenv())) {
    call["local"] <- list(.pl_inline(where))
  }
  # The file is usually given first and without its name.
  first <- names(written)[2L]
  if (length(call) > 1L && identical(names(call)[2L], "file") &&
      (is.null(first) || is.na(first) || !nzchar(first))) {
    names(call)[2L] <- ""
  }
  if (followed) {
    id <- .pl_script_begin(s, script, n_stmts = NA_integer_)
    done <- FALSE
    on.exit(if (identical(.pl$session, s)) .pl_script_end(s, id, failed = !done),
            add = TRUE)
  }
  # Called by its own name, so that its errors name the call the way they do
  # without the audit, with that name standing for R's function and not for
  # this one. The other arguments are still evaluated where they were written.
  real <- list(source = get("source", envir = baseenv()))
  out <- withVisible(eval(call, real, parent.frame()))
  done <- TRUE
  if (out$visible) out$value else invisible(out$value)
}

.pl_source_shim <- function() {
  shim <- .pl_source
  formals(shim) <- formals(base::source)
  shim
}


# -- audit_on(): source() and Rscript -----------------------------------------

# Frame of the innermost running source() call, or NULL.
.pl_source_frame <- function() {
  n <- sys.nframe()
  for (k in rev(seq_len(n))) {
    if (.pl_runs(k, "source")) return(sys.frame(k))
  }
  NULL
}

.pl_source_file <- function(frame) {
  file <- get0("ofile", envir = frame, inherits = FALSE)
  if (is.character(file) && length(file) == 1L) file else NULL
}

# Where that file is, seen from the folder the session is in now. With
# `chdir = TRUE`, source() has moved into the script's folder and keeps the one
# it came from in `owd`; the name it was given is relative to that one.
.pl_source_path <- function(frame, file) {
  if (is.null(file)) return(NULL)
  owd <- get0("owd", envir = frame, inherits = FALSE)
  if (is.character(owd) && length(owd) == 1L && !is.na(owd)) {
    from <- file.path(owd, file)
    if (file.exists(from)) return(normalizePath(from, winslash = "/", mustWork = FALSE))
  }
  file
}

.pl_rscript_file <- function() {
  arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(arg)) sub("^--file=", "", arg[[1L]]) else NULL
}

# Hand the statements source() has not reached yet to the tracer. source()
# reads its expression vector afresh on every iteration, so replacing the
# remaining entries with calls back into tidyaudit gives per-statement control
# without re-running anything. Returns FALSE when the frame does not look as
# expected, in which case the caller falls back to a task callback.
.pl_takeover <- function(s, frame, file, path = file) {
  exprs <- get0("exprs", envir = frame, inherits = FALSE)
  i <- get0("i", envir = frame, inherits = FALSE)
  if (!is.expression(exprs) || !is.numeric(i) || length(i) != 1L) return(FALSE)
  n <- length(exprs)

  srcrefs <- attr(exprs, "srcref")
  parsed <- exprs
  if (is.null(srcrefs) && .pl_regular_file(path)) {
    # source() kept no source text, so the file is read again for it, where
    # it can be: not a pipe, which has nothing left to give. The text is used
    # only if it parses to the very statements source() is running. The file
    # may have changed since source() read it.
    again <- tryCatch({
      lines <- readLines(path, warn = FALSE)
      same <- identical(as.list(parse(text = lines, keep.source = FALSE)), as.list(exprs))
      if (same) parse(text = lines, keep.source = TRUE,
                      srcfile = srcfilecopy(path, lines, isFile = TRUE))
    }, error = function(e) NULL)
    if (!is.null(again)) {
      parsed <- again
      srcrefs <- attr(again, "srcref")
      # Lets source(echo = TRUE) print the script's own lines rather than the
      # calls that now stand in for them.
      assign("srcrefs", srcrefs, envir = frame)
    }
  }
  id <- paste0("t", format(as.numeric(Sys.time()) * 1000, scientific = FALSE))
  src <- .pl_own_code(s, "warning while reading a script", .pl_srcref_text(srcrefs, n, parsed))
  .pl$tags[[id]] <- list(orig = as.list(exprs), src = src, n = n)
  s$tag_id <- id
  .pl_script_begin(s, file %||% "<source>", n_stmts = n, file = path %||% file)

  # The statement that called audit_on() is still running, and what is left
  # of it is audited like any other: a script may be one braced block.
  if (i >= 1L && i <= n) {
    s$tag_rest <- .pl_stmt_begin(s, exprs[[i]], code = src$code[[i]],
                                 line1 = src$line1[[i]], line2 = src$line2[[i]],
                                 calls = src$calls[[i]])
  }
  runner <- call(":::", quote(tidyaudit), quote(.pl_tag_stmt))
  for (j in seq_len(n)) {
    if (j > i) exprs[[j]] <- as.call(list(runner, j, id))
  }
  assign("exprs", exprs, envir = frame)

  # The audit ends when source() returns, however it returns: after the last
  # statement, or on its way out with an error. source() registers its own
  # exit handlers before it starts evaluating, so adding one here is safe.
  s$errmsg <- geterrmessage()
  hook <- bquote(.(.pl_source_exit)(.(id), returnValue(default = .(.pl_missing))))
  s$exit_hook <- tryCatch({
    do.call(on.exit, list(hook, TRUE), envir = frame)
    TRUE
  }, error = function(e) FALSE)
  TRUE
}

# What is left of the statement audit_on() was called in has run.
.pl_tag_rest_end <- function(s) {
  sid <- s$tag_rest
  if (is.null(sid)) return(invisible(NULL))
  s$tag_rest <- NULL
  if (!identical(s$stmt, sid)) return(invisible(NULL))
  .pl_stmt_end(s)
  # Usually that statement is the call to audit_on() and nothing else.
  stmt <- s$stmts[[sid]]
  if (!is.null(stmt) && !length(stmt$nodes) && !length(stmt$assigned) &&
      is.null(stmt$error) && !.pl_code_matters(stmt$code)) {
    rm(list = sid, envir = s$stmts)
  }
  invisible(NULL)
}

# One statement of a tagged script, called by source() in place of the
# statement itself.
.pl_tag_stmt <- function(j, id) {
  tag <- .pl$tags[[id]]
  env <- parent.frame()
  expr <- tag$orig[[j]]
  last <- j >= tag$n
  s <- .pl$session
  if (is.null(s) || !identical(s$tag_id, id)) {
    # The audit already ended; the rest of the script runs normally.
    if (last) rm(list = id, envir = .pl$tags)
    return(eval(expr, env))
  }
  .pl_tag_rest_end(s)
  out <- .pl_eval_stmt(s, expr, env, code = tag$src$code[[j]],
                       line1 = tag$src$line1[[j]], line2 = tag$src$line2[[j]],
                       calls = tag$src$calls[[j]])
  if (last && !isTRUE(s$exit_hook)) {
    rm(list = id, envir = .pl$tags)
    if (identical(.pl$session, s)) .pl_end(s)
  }
  if (out$visible) out$value else invisible(out$value)
}

# source() is returning from a tagged script: `value` is what it returns, or
# the `tidyaudit_missing` marker when an error is taking it out.
.pl_source_exit <- function(id, value) {
  if (exists(id, envir = .pl$tags, inherits = FALSE)) rm(list = id, envir = .pl$tags)
  s <- .pl$session
  if (is.null(s) || !identical(s$tag_id, id)) return(invisible(NULL))
  tryCatch({
    # Statements run by .pl_tag_stmt() report their own failure. An error in
    # the statement audit_on() was called in is only seen from here.
    if (.pl_is_missing(value) && !isTRUE(s$failed)) {
      .pl_fail(s, .pl_errmsg_text(s))
    }
    .pl_end(s)
  }, error = function(e) NULL)
  invisible(NULL)
}

# The message of the error R is reporting, when there is a new one since the
# audit last looked. R words it "Error in call : message" and, in a script,
# adds the calls that led to it.
.pl_errmsg_text <- function(s) {
  msg <- geterrmessage()
  if (identical(msg, s$errmsg) || !nzchar(msg)) return(NULL)
  if (!isTRUE(s$opts$values)) return(.pl_withheld)
  msg <- .pl_valid_text(msg)
  msg <- sub("\nCalls: [^\n]*\n?$", "", msg)
  if (startsWith(msg, "Error: ")) {
    msg <- substring(msg, 8L)
  } else if (startsWith(msg, "Error in ")) {
    at <- regexpr(" : |:\n", msg)
    if (at > 0L) msg <- substring(msg, at + attr(at, "match.length"))
  }
  # An error raised inside a verb arrives as "Caused by error:" and its cause.
  msg <- sub("^\\s*Caused by error[^\n]*:\n!\\s*", "", msg)
  trimws(msg)
}

# Console and Rscript: R reports each completed top-level statement.
.pl_task_callback <- function(expr, value, ok, visible) {
  s <- .pl$session
  if (is.null(s) || !isTRUE(s$callback)) return(FALSE)
  tryCatch({
    sid <- s$stmt
    if (!is.null(sid)) {
      # It completed, so a script that failed inside it was handled there.
      .pl_caught(s)
      # An error that nothing handled was raised since the last statement
      # completed, and here is another one completing: the session's error
      # option let the script carry on. R reports an error before it runs
      # that option, so a report that has not changed means the error was
      # only signalled and stopped nothing.
      passed <- s$top_error
      if (identical(geterrmessage(), s$top_error_was)) passed <- NULL
      s$top_error <- NULL
      .pl_stmt_end(s, expr)
      stmt <- s$stmts[[sid]]
      if (!is.null(passed)) {
        stmt$passed <- passed
        s$stmts[[sid]] <- stmt
      }
      # Statements that touched no data frame are not worth listing, unless
      # the checks on code need them (a seed being set, for one).
      if (!length(stmt$nodes) && !length(stmt$assigned) && is.null(passed) &&
          !.pl_code_matters(stmt$code)) {
        rm(list = sid, envir = s$stmts)
      }
    }
    s$errmsg <- geterrmessage()
    .pl_stmt_begin(s)
  }, error = function(e) NULL)
  TRUE
}

# -- A session that closes while the audit is running ---------------------------

# R calls `.Last()` when a session ends in an orderly way and skips it when an
# error halts a script. While a script is audited under Rscript the audit's
# own environment on the search path provides a `.Last()` that leaves a mark.
# One defined in the global environment takes precedence over it, as it always
# does; one further along the search path is called from here, whatever it
# holds: nothing is asked of it but to run.
.pl_last <- function() {
  s <- .pl$session
  if (!is.null(s)) s$clean_exit <- TRUE
  env <- .pl$shim_env
  nxt <- if (is.null(env)) NULL else .pl_find_fn(".Last", parent.env(env), raw = TRUE)
  if (is.function(nxt)) nxt()
  invisible(NULL)
}

.pl_watch_exit <- function() {
  env <- .pl$shim_env
  if (!is.null(env)) assign(".Last", .pl_last, envir = env)
  invisible(NULL)
}

# Under Rscript the audit learns of a statement only when it has completed, so
# an error that stops one would go unseen. A calling handler registered for
# the whole session sees every error that no other handler takes, at the
# moment it is raised and before R decides what to do about it: halt, or run
# the script's own error option, which may end the session in good order
# (`quit()` runs `.Last()` like any other ending) or let the script carry on.
.pl_on_error <- function(e) {
  s <- .pl$session
  if (is.null(s) || !isTRUE(s$watch_errors)) return(invisible(NULL))
  tryCatch({
    s$top_error <- .pl_cnd_text(s, e)
    # What R last reported, before it reports this one: see .pl_task_callback().
    s$top_error_was <- geterrmessage()
  }, error = function(err) NULL)
  invisible(NULL)
}

# R registers such a handler only while the handlers in force are the ones of
# the session itself, in every call on the stack, and answers anything else
# with an error. That error cannot be caught: catching it takes a handler, and
# a handler is what makes it. So the audit has to know beforehand.
#
# Handlers are set up by functions that stay on the call stack for as long as
# they apply (tryCatch(), suppressMessages(), ...), so none of those is in
# force when every call on the stack is the audit's own, which is the case
# for audit_on() and audit_off() written as statements of their own. Three
# more things can make the handlers in force differ from the session's
# without a call to show for it, and each is ruled out by what it leaves
# behind:
#
# * R empties the list while it deals with an error nothing handled, which is
#   when it runs the script's error option. The audit's own handler has seen
#   that error by then (`s$top_error`).
# * `.Last()` is called with whatever was in force when quit() was, on a call
#   stack that has been cleared. It shows as the outermost call, and quit()
#   as a note on the session (`s$exit`).
# * A task callback or a finalizer runs with no handlers at all, and anything
#   registered from one is gone when it returns. A condition signalled from
#   there does not reach the audit's handlers, so one is signalled to see.
.pl_only_ours <- function() {
  ns <- topenv(environment(.pl_only_ours))
  for (k in seq_len(sys.nframe())) {
    if (!.pl_env_within(parent.env(sys.frame(k)), ns)) return(FALSE)
  }
  TRUE
}

.pl_in_last <- function() {
  outermost <- sys.call(1L)
  is.call(outermost) && identical(outermost[[1L]], as.name(".Last"))
}

# TRUE for each handler of the session that is one of the audit's.
.pl_watching <- function() {
  vapply(globalCallingHandlers(), function(h) {
    .pl_is_fn(h, .pl_on_error) || .pl_is_fn(h, .pl_on_probe)
  }, logical(1L))
}

.pl_on_probe <- function(cnd) {
  .pl$probed <- TRUE
  invisible(NULL)
}

# TRUE when a condition signalled here reaches the audit's handlers.
.pl_probe <- function() {
  .pl$probed <- FALSE
  signalCondition(structure(class = c("tidyaudit_probe", "condition"),
                            list(message = "", call = NULL)))
  isTRUE(.pl$probed)
}

.pl_watch_errors <- function(s) {
  if (!.pl_only_ours() || .pl_in_last()) return(invisible(FALSE))
  if (!any(.pl_watching())) {
    globalCallingHandlers(error = .pl_on_error, tidyaudit_probe = .pl_on_probe)
  }
  s$watch_errors <- TRUE
  invisible(TRUE)
}

# Takes the handlers down again, leaving any others as they were. That is
# done from audit_off() written as a statement of its own, with no error
# pending and the session not on its way out. Anywhere else they stay, and do
# nothing without an audit to report to.
.pl_unwatch_errors <- function(s) {
  if (!isTRUE(s$watch_errors)) return(invisible(NULL))
  s$watch_errors <- FALSE
  if (!.pl_only_ours() || .pl_in_last() || !is.null(s$top_error) || !is.null(s$exit)) {
    return(invisible(NULL))
  }
  if (!.pl_probe()) return(invisible(NULL))
  known <- globalCallingHandlers()
  mine <- .pl_watching()
  if (!any(mine)) return(invisible(NULL))
  globalCallingHandlers(NULL)
  if (!all(mine)) globalCallingHandlers(known[!mine])
  invisible(NULL)
}

# quit() and q() were called from the script; `exit` holds the status and
# whether `.Last()` is to run, or NULL when the session did not end after all.
# What the status says is worked out now. It is wanted when the session is
# closing, and a column given as the status may be gone by then.
.pl_quitting <- function(exit) {
  s <- .pl$session
  if (is.null(s)) return(invisible(NULL))
  if (!is.null(exit)) exit$status <- .pl_exit_status(exit)
  s$exit <- exit
  invisible(NULL)
}

# The session is closing with the audit still running.
.pl_session_exit <- function(s) {
  if (!identical(.pl$session, s)) return(invisible(NULL))
  was <- .pl_gate_closing(TRUE)
  on.exit(.pl_gate_closing(was), add = TRUE)
  s$closing <- TRUE
  try({
    end <- .pl_exit_verdict(.pl_exit_facts(s))
    if (end$failed) .pl_fail(s, end$message, end$status)
    s$exit_unread <- end$unread
    .pl_end(s, open = FALSE)
  }, silent = TRUE)
  invisible(NULL)
}

# What can be known about a run as its audit ends: because the session is
# `closing` with the audit still running, or because the script ended it with
# audit_off(), which it may do from an error option or from `.Last()`.
.pl_exit_facts <- function(s, closing = TRUE) {
  callback <- isTRUE(s$callback)
  # A statement the audit does not run itself, and so learns nothing about
  # until it completes: any statement under Rscript, and what was left of the
  # one that called audit_on() in a sourced script.
  unseen <- callback || (!is.null(s$tag_rest) && identical(s$stmt, s$tag_rest))
  list(
    closing = closing,
    callback = callback,
    # The message of an error that nothing handled and that no statement has
    # completed since.
    error = if (callback) s$top_error else .pl_error_in_flight(s),
    # The exit status the script asked for, if it is ending the session.
    status = .pl_exit_status(s$exit),
    last_ran = isTRUE(s$clean_exit),
    own_last = exists(".Last", envir = globalenv(), inherits = FALSE),
    # The message of the error R last reported, when there is a new one since
    # the statement that is running began.
    message = if (unseen) .pl_errmsg_text(s) else NULL,
    # Whether R only handed that error to a handler. One that it reports ends
    # its line, and so does one that went through try().
    handled = !grepl("\n$", geterrmessage(), useBytes = TRUE)
  )
}

# Did the run fail, and what is there to say about it? In order of how much
# each fact proves:
#
# 1. An error that nothing handled ends the run as failed, whatever the
#    script's error option did next and whatever status it left with.
# 2. A script that ends the session itself says how with the status: anything
#    but 0 is a failure. A status that was not in memory when the script gave
#    it says nothing: the run is called neither, and `unread` tells the report
#    to say so.
# 3. The rest is for a session that closes with the audit still running, in
#    the middle of a statement the audit does not run itself. Under Rscript a
#    session that R closed in good order ran `.Last()`, and one it halted did
#    not. With a `.Last()` of the script's own in the way of the audit's, or
#    in a sourced script, a new error message is the only sign left of an
#    error, and it is none when a handler took that error.
.pl_exit_verdict <- function(f) {
  failed <- function(message, status = NULL) {
    list(failed = TRUE, message = message, status = status, unread = FALSE)
  }
  fine <- list(failed = FALSE, message = NULL, status = NULL, unread = FALSE)
  if (!is.null(f$error)) return(failed(f$error))
  if (.pl_is_away(f$status)) return(list(failed = FALSE, unread = TRUE))
  if (!is.null(f$status)) {
    if (f$status == 0L) return(fine)
    text <- sprintf("The script ended the session with status %d.", f$status)
    # Often the reason is an error the script handled by leaving.
    if (!is.null(f$message)) text <- paste0(text, " The last error R reported: ", f$message)
    return(failed(text, f$status))
  }
  if (!isTRUE(f$closing)) return(fine)
  if (f$callback) {
    if (f$last_ran) return(fine)
    if (!f$own_last) {
      return(failed(f$message %||% "The session ended before this statement finished."))
    }
  }
  if (is.null(f$message) || isTRUE(f$handled)) fine else failed(f$message)
}

# The status quit() was called with, the way R reads it: anything that is not
# a number counts as 0. NULL when the script did not call quit(), and the
# marker for a value that was not taken when it is not in memory.
.pl_exit_status <- function(exit) {
  if (is.null(exit)) return(NULL)
  status <- .pl_taken(exit$status, "status")
  if (.pl_is_away(status)) return(status)
  if (!is.atomic(status)) return(0L)
  status <- tryCatch(suppressWarnings(as.integer(unclass(status))[1L]), error = function(e) NA)
  if (length(status) != 1L || is.na(status)) 0L else status
}

# Where the audit runs the statements itself, each one notes the errors that
# pass through it. One noted on the statement now running, and not followed
# by the failure of a statement or a script inside it, is an error nothing has
# handled. So is the failure of a script to parse while that script is still
# open: R runs the error option before anything unwinds.
.pl_error_in_flight <- function(s) {
  fault <- s$fault
  if (!is.null(fault) && is.null(fault$stmt) && !is.null(fault$script) &&
      identical(s$script, fault$script)) {
    return(fault$message %||% "Stopped before completing.")
  }
  stmt <- if (is.null(s$stmt)) NULL else s$stmts[[s$stmt]]
  if (is.null(stmt) || is.null(stmt$error) || is.null(stmt$error_at)) return(NULL)
  if (!is.null(s$unwound_at) && stmt$error_at <= s$unwound_at) return(NULL)
  stmt$error
}
