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
#'   written otherwise.
#' @param open Logical. Open the report in a browser when it is written.
#' @param env Environment in which to evaluate the scripts. Defaults to a new
#'   child of the global environment.
#' @param chdir Logical. If `TRUE`, each script runs with its own directory as
#'   the working directory, like `source(chdir = TRUE)`.
#' @param echo Logical. If `TRUE`, print each statement and its visible value.
#' @param quiet Logical. If `TRUE`, do not print the summary when finished.
#' @param values Logical. If `TRUE` (the default) the audit records some data
#'   values: the most frequent categories of text columns and examples of
#'   unmatched join keys. Set to `FALSE` to record metadata only.
#' @param keys Optional named list giving the columns that should identify
#'   the rows of a table, by the name the table has in the script, e.g.
#'   `list(orders = "order_id", lines = c("order_id", "line"))`. Each time a
#'   table of that name is assigned, the key is checked for repeated and
#'   missing values.
#' @param baseline Optional audit of an earlier run of the same pipeline: the
#'   object returned then, or the path of one saved with [saveRDS()]. Tables
#'   are compared by name with that run, and changes in columns, types, row
#'   counts, categories and missing values are flagged.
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
#'   so an audit without flags is not proof that nothing is wrong.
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
  .pl_check_report(report, scripts)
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
  # and the error itself then surfaces unchanged.
  finished <- FALSE
  on.exit(
    if (!finished) .pl_deliver(.pl_finish(s), report, open, quiet),
    add = TRUE
  )
  if (block) {
    .pl_run_block(s, code, env, echo = echo)
  } else {
    for (file in scripts) .pl_run_script(s, file, env, echo = echo, chdir = chdir)
  }
  finished <- TRUE
  invisible(.pl_deliver(.pl_finish(s), report, open, quiet))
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
#' `audit_off()` to finish.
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
  .pl_check_report(report, file)
  # Typed at the console, as opposed to written in a script that is being run.
  console <- is.null(frame) && interactive()
  messages <- .pl_messages(messages, console = console)

  s <- .pl_start(name, mode = "tags", env = env,
                 opts = .pl_opts(values = values, keys = keys, ...),
                 baseline = baseline)
  s$report <- report
  s$open <- open
  s$quiet <- quiet
  s$messages <- messages
  if (console && messages && !isTRUE(quiet)) {
    cli::cli_alert_info(
      "Auditing this session. Joins, filters and findings are reported as you go; {.fn audit_off} ends the audit."
    )
  }

  taken <- !is.null(frame) && .pl_takeover(s, frame, file)
  if (!taken) {
    .pl_script_begin(s, file %||% "<session>", n_stmts = NA_integer_)
    .pl_stmt_begin(s)
    addTaskCallback(.pl_task_callback, name = "tidyaudit-pipeline")
    s$callback <- TRUE
    if (!interactive()) {
      # Under Rscript nothing marks the end of the script but the session
      # closing, so finish from a finalizer.
      reg.finalizer(s, function(e) {
        if (identical(.pl$session, e)) {
          try(.pl_deliver(.pl_finish(e), e$report, FALSE, e$quiet), silent = TRUE)
        }
      }, onexit = TRUE)
    }
  }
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
  invisible(.pl_deliver(.pl_finish(s), s$report, s$open, s$quiet))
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
# overwrite one of the scripts being audited.
.pl_check_report <- function(report, scripts = NULL) {
  if (is.null(report)) return(invisible(NULL))
  call <- rlang::caller_env()
  if (!is.character(report) || length(report) != 1L || is.na(report) ||
      !tolower(tools::file_ext(report)) %in% c("html", "htm")) {
    cli::cli_abort("{.arg report} must be the path of an {.file .html} file.", call = call)
  }
  if (!dir.exists(dirname(report))) {
    cli::cli_abort("The folder for {.arg report} does not exist: {.path {dirname(report)}}",
                   call = call)
  }
  same <- normalizePath(report, mustWork = FALSE) %in%
    normalizePath(as.character(scripts), mustWork = FALSE)
  if (any(same)) {
    cli::cli_abort("{.arg report} must not be one of the scripts.", call = call)
  }
  invisible(NULL)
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
  # Data frames that already exist are inputs to explain only if used.
  for (nm in .pl_env_names(env)) {
    val <- get0(nm, envir = env, inherits = FALSE)
    if (is.data.frame(val)) s$seen[[nm]] <- rlang::obj_address(val)
  }
  .pl$session <- s
  tryCatch(.pl_install_shims(), error = function(e) {
    .pl$session <- NULL
    .pl_remove_shims()
    cli::cli_abort("Could not start the pipeline audit.", parent = e)
  })
  s
}

# Close the session and build the result. Safe to call more than once.
.pl_finish <- function(s) {
  if (!identical(.pl$session, s)) return(.pl$last)
  if (isTRUE(s$callback)) {
    try(removeTaskCallback("tidyaudit-pipeline"), silent = TRUE)
  }
  while (length(s$stmt_stack)) .pl_stmt_end(s)
  while (!is.null(s$script)) .pl_script_end(s)
  .pl$session <- NULL
  .pl_remove_shims()
  result <- tryCatch(.pl_result(s), error = function(e) {
    cli::cli_warn("Could not assemble the pipeline audit: {conditionMessage(e)}")
    NULL
  })
  .pl$last <- result
  result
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

.pl_script_begin <- function(s, path, n_stmts) {
  id <- paste0("p", length(s$scripts) + 1L)
  s$scripts[[id]] <- list(
    id = id, path = path, name = basename(path), n_stmts = n_stmts,
    t0 = .pl_now(), duration = NA_real_, parent = s$script, status = "ok"
  )
  s$script <- id
  invisible(id)
}

.pl_script_end <- function(s, id = s$script) {
  if (is.null(id) || is.null(s$scripts[[id]])) return(invisible(NULL))
  sc <- s$scripts[[id]]
  if (is.na(sc$duration)) sc$duration <- .pl_now() - sc$t0
  s$scripts[[id]] <- sc
  s$script <- sc$parent
  invisible(NULL)
}

.pl_run_script <- function(s, file, env, echo = FALSE, chdir = FALSE) {
  exprs <- parse(file, keep.source = TRUE)
  # Source text is read up front: the file may move out of reach once the
  # script changes the working directory.
  src <- .pl_srcref_text(attr(exprs, "srcref"), length(exprs), exprs)
  id <- .pl_script_begin(s, file, length(exprs))
  if (isTRUE(chdir)) {
    old <- setwd(dirname(file))
    on.exit(setwd(old), add = TRUE)
  }
  for (i in seq_along(exprs)) {
    out <- .pl_eval_stmt(s, exprs[[i]], env, code = src$code[[i]],
                         line1 = src$line1[[i]], line2 = src$line2[[i]],
                         echo = echo, calls = src$calls[[i]])
    if (isTRUE(echo) && isTRUE(out$visible)) print(out$value)
  }
  .pl_script_end(s, id)
  invisible(NULL)
}

# A braced block passed to audit_pipeline(), audited statement by statement.
.pl_run_block <- function(s, code, env, echo = FALSE) {
  stmts <- as.list(code)[-1L]
  refs <- attr(code, "srcref")
  refs <- if (length(refs) == length(stmts) + 1L) refs[-1L] else NULL
  file <- tryCatch(attr(refs[[1L]], "srcfile")$filename, error = function(e) NULL)
  src <- .pl_srcref_text(refs, length(stmts), code)
  label <- if (is.character(file) && length(file) == 1L && nzchar(file)) file else "<code block>"
  id <- .pl_script_begin(s, label, length(stmts))
  for (i in seq_along(stmts)) {
    out <- .pl_eval_stmt(s, stmts[[i]], env, code = src$code[[i]],
                         line1 = src$line1[[i]], line2 = src$line2[[i]],
                         echo = echo, calls = src$calls[[i]])
    if (isTRUE(echo) && isTRUE(out$visible)) print(out$value)
  }
  .pl_script_end(s, id)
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
  update <- function(field, value, append = TRUE) {
    if (!identical(.pl$session, s)) return(invisible(NULL))
    stmt <- s$stmts[[sid]]
    stmt[[field]] <- if (append) c(stmt[[field]], value) else value
    s$stmts[[sid]] <- stmt
    invisible(NULL)
  }
  # The handlers only take notes. Whether the statement really failed is
  # decided by whether control comes back here: an error that user code
  # catches further in never unwinds this frame.
  completed <- FALSE
  on.exit(if (!completed) .pl_stmt_unwound(s, sid), add = TRUE)
  out <- withCallingHandlers(
    withVisible(eval(expr, env)),
    warning = function(w) {
      update("warnings", conditionMessage(w))
      n <- length(s$stack)
      if (n && identical(.pl$session, s)) {
        s$stack[[n]]$warnings <- c(s$stack[[n]]$warnings, conditionMessage(w))
      }
    },
    message = function(m) update("messages", trimws(conditionMessage(m))),
    error = function(e) update("error", conditionMessage(e), append = FALSE),
    interrupt = function(i) update("error", "Interrupted.", append = FALSE)
  )
  completed <- TRUE
  # An error that was signalled but handled inside the statement is not a
  # failure of the statement.
  update("error", NULL, append = FALSE)
  if (identical(.pl$session, s) && identical(s$stmt, sid)) .pl_stmt_end(s)
  out
}

# Control left a statement without finishing it. Close what is open, so the
# audit describes the pipeline up to the point of failure.
.pl_stmt_unwound <- function(s, sid) {
  if (!identical(.pl$session, s) || isTRUE(s$failed)) return(invisible(NULL))
  s$failed <- TRUE
  tryCatch({
    stmt <- s$stmts[[sid]]
    if (is.null(stmt$error)) stmt$error <- "Stopped before completing."
    s$stmts[[sid]] <- stmt
    if (!is.null(stmt$script) && !is.null(s$scripts[[stmt$script]])) {
      s$scripts[[stmt$script]]$status <- "failed"
    }
    while (length(s$stmt_stack)) .pl_stmt_end(s)
    # A tagged script has no caller of ours to finish the audit.
    if (identical(s$mode, "tags")) {
      .pl_deliver(.pl_finish(s), s$report, s$open, s$quiet)
    }
  }, error = function(e) NULL)
  invisible(NULL)
}

# Replacement for source() inside an audited run, so that a master script that
# sources the steps of a pipeline is audited statement by statement too.
.pl_source <- function(file, local = FALSE, echo = FALSE, chdir = FALSE, ...) {
  s <- .pl$session
  envir <- if (is.environment(local)) local
           else if (isTRUE(local)) parent.frame()
           else if (!is.null(s) && identical(s$mode, "pipeline")) s$env
           else globalenv()
  plain <- is.null(s) || s$paused || !is.character(file) || length(file) != 1L ||
    is.na(file) || !file.exists(file) || length(list(...)) > 0L
  if (plain) {
    return(base::source(file, local = envir, echo = echo, chdir = chdir, ...))
  }
  .pl_run_script(s, file, envir, echo = echo, chdir = chdir)
  invisible(NULL)
}


# -- audit_on(): source() and Rscript -----------------------------------------

# Frame of the innermost running source() call, or NULL.
.pl_source_frame <- function() {
  n <- sys.nframe()
  for (k in rev(seq_len(n))) {
    if (identical(sys.function(k), base::source)) return(sys.frame(k))
  }
  NULL
}

.pl_source_file <- function(frame) {
  file <- get0("ofile", envir = frame, inherits = FALSE)
  if (is.character(file) && length(file) == 1L) file else NULL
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
.pl_takeover <- function(s, frame, file) {
  exprs <- get0("exprs", envir = frame, inherits = FALSE)
  i <- get0("i", envir = frame, inherits = FALSE)
  if (!is.expression(exprs) || !is.numeric(i) || length(i) != 1L) return(FALSE)
  n <- length(exprs)

  srcrefs <- attr(exprs, "srcref")
  parsed <- exprs
  if (is.null(srcrefs) && !is.null(file) && file.exists(file)) {
    again <- tryCatch(parse(file, keep.source = TRUE), error = function(e) NULL)
    if (length(again) == n) {
      parsed <- again
      srcrefs <- attr(again, "srcref")
      # Lets source(echo = TRUE) print the script's own lines rather than the
      # calls that now stand in for them.
      assign("srcrefs", srcrefs, envir = frame)
    }
  }
  id <- paste0("t", format(as.numeric(Sys.time()) * 1000, scientific = FALSE))
  .pl$tags[[id]] <- list(orig = as.list(exprs),
                         src = .pl_srcref_text(srcrefs, n, parsed), n = n)
  s$tag_id <- id
  .pl_script_begin(s, file %||% "<source>", n_stmts = n)

  runner <- call(":::", quote(tidyaudit), quote(.pl_tag_stmt))
  for (j in seq_len(n)) {
    if (j > i) exprs[[j]] <- as.call(list(runner, j, id))
  }
  assign("exprs", exprs, envir = frame)
  TRUE
}

# One statement of a tagged script, called by source() in place of the
# statement itself.
.pl_tag_stmt <- function(j, id) {
  tag <- .pl$tags[[id]]
  env <- parent.frame()
  expr <- tag$orig[[j]]
  last <- j >= tag$n
  if (last) rm(list = id, envir = .pl$tags)
  s <- .pl$session
  if (is.null(s) || !identical(s$tag_id, id)) {
    # The audit already ended; the rest of the script runs normally.
    return(eval(expr, env))
  }
  out <- .pl_eval_stmt(s, expr, env, code = tag$src$code[[j]],
                       line1 = tag$src$line1[[j]], line2 = tag$src$line2[[j]],
                       calls = tag$src$calls[[j]])
  if (last && identical(.pl$session, s)) {
    .pl_deliver(.pl_finish(s), s$report, s$open, s$quiet)
  }
  if (out$visible) out$value else invisible(out$value)
}

# Console and Rscript: R reports each completed top-level statement.
.pl_task_callback <- function(expr, value, ok, visible) {
  s <- .pl$session
  if (is.null(s) || !isTRUE(s$callback)) return(FALSE)
  tryCatch({
    sid <- s$stmt
    if (!is.null(sid)) {
      .pl_stmt_end(s, expr)
      stmt <- s$stmts[[sid]]
      # Statements that touched no data frame are not worth listing, unless
      # the checks on code need them (a seed being set, for one).
      if (!length(stmt$nodes) && !length(stmt$assigned) &&
          !.pl_code_matters(stmt$code)) {
        rm(list = sid, envir = s$stmts)
      }
    }
    .pl_stmt_begin(s)
  }, error = function(e) NULL)
  TRUE
}
