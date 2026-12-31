# Pipeline audit: the result object, its console summary and the HTML report.
#
# The tracer's working state is full of environments and object addresses.
# .pl_result() turns it into plain lists that can be printed, saved,
# serialised to JSON and rendered without the session that made them.

.pl_result <- function(s) {
  began <- .pl_now()
  # What the readers of files read lazily have met by the end of the run; see
  # .pl_met_problems(). What they left to be asked through is let go of then.
  for (id in names(s$probs)) tryCatch(.pl_met_problems(s, id), error = function(e) NULL)
  s$probs <- list()
  node_ids <- Filter(function(id) !is.null(s$nodes[[id]]),
                     .pl_node_id(seq_len(s$node_seq)))
  nodes <- lapply(node_ids, function(id) {
    n <- s$nodes[[id]]
    # Addresses mean nothing once the session is over.
    n$addr <- NULL
    n$col_addr <- NULL
    n$col_guard <- NULL
    n$seq <- NULL
    n
  })
  names(nodes) <- node_ids

  stmt_ids <- Filter(function(id) !is.null(s$stmts[[id]]),
                     paste0("s", seq_len(s$stmt_seq)))
  stmts <- lapply(stmt_ids, function(id) {
    st <- s$stmts[[id]]
    st$expr <- NULL
    st$bound_before <- NULL
    st$lost_before <- NULL
    st$seq0 <- NULL
    st$t0 <- NULL
    st$error_at <- NULL
    st$literals <- NULL
    # A statement keeps only the nodes that survived.
    st$nodes <- intersect(st$nodes, node_ids)
    st
  })
  names(stmts) <- stmt_ids

  used <- unique(unlist(lapply(nodes, `[[`, "cols"), use.names = FALSE))
  columns <- if (length(used)) {
    mget(used, envir = s$colprof, ifnotfound = list(NULL))
  } else {
    list()
  }
  late <- unlist(mget(as.character(intersect(used, ls(s$late))), envir = s$late))

  files <- s$files
  names(files) <- vapply(files, `[[`, character(1L), "id")
  scripts <- lapply(s$scripts, function(sc) {
    sc$t0 <- NULL
    sc
  })

  result <- list(
    name = s$name,
    mode = s$mode,
    created = s$started,
    duration = .pl_now() - s$t0,
    overhead = s$overhead,
    scripts = scripts,
    statements = stmts,
    nodes = nodes,
    columns = columns,
    # A column that was not in memory when it was first looked at, and was
    # examined since, has two profiles: the id of the first, to that of the
    # one that says what is in it.
    late = late,
    # The files whose read stopped before there was a table.
    stopped = s$stopped,
    dir = s$dir,
    files = files,
    io = s$io,
    notes = s$notes,
    values = isTRUE(s$opts$values),
    keys = s$opts$keys,
    failed = isTRUE(s$failed),
    # The script ended the session with a status the audit could not read.
    exit_unread = isTRUE(s$exit_unread),
    error = NULL,
    foreign = s$foreign,
    foreign_n = s$foreign_n,
    displaced = s$displaced,
    unreadable = s$unreadable
  )
  # Each stage is guarded on its own: a rule that fails must not cost the
  # user the rest of the audit. What a stage warns about is no more the
  # script's than what the audit warned about while the script ran, and is
  # kept with the notes in the same way; see .pl_own_code().
  guard <- function(what, expr, otherwise = NULL) {
    withCallingHandlers(
      tryCatch(expr, error = function(e) {
        result$notes <<- c(result$notes, .pl_note_text(s, paste0(what, " failed"), e))
        otherwise
      }),
      warning = function(w) {
        note <- .pl_note_text(s, paste0(what, " gave a warning"), w)
        if (!note %in% result$notes && length(result$notes) < 50L) {
          result$notes <<- c(result$notes, note)
        }
        tryInvokeRestart("muffleWarning")
      }
    )
  }
  if (isTRUE(s$failed)) result$error <- guard("locating the error", .pl_stopped_at(result, s$fault))
  if (!is.null(s$baseline)) {
    result$drift <- guard("comparison with the earlier run", .pl_drift(result, s$baseline))
  }
  result$flags <- guard("flag rules", .pl_flags(result), list())
  # The checks that were not made, which is what the rules are silent about.
  result$unchecked <- guard("the record of what was not examined", .pl_unchecked(result), list())
  if (!is.null(result$drift)) {
    marked <- guard("comparison of flags", .pl_mark_new(result, s$baseline))
    if (!is.null(marked)) {
      result$flags <- marked$flags
      result$drift$resolved <- marked$resolved
      result$drift$unconfirmed <- marked$unconfirmed
    }
    result$drift$flags <- NULL
  }
  result$outputs <- guard("output summary", .pl_outputs(result), list())
  result$examined <- guard("area summary", .pl_examined(result), list())
  result$unexamined <- guard("area summary", .pl_unexamined_areas(result), list())
  result$coverage <- guard("coverage summary", .pl_coverage(result), list())
  # Putting the result together is part of the run, and of what the audit
  # cost: on a long pipeline it is most of it.
  built <- .pl_now() - began
  result$duration <- result$duration + built
  result$overhead <- result$overhead + built
  structure(result, class = "pipeline_audit")
}

# Where a failed run stopped and what stopped it: the innermost statement the
# error was seen in, or the script when no statement of it ever ran. `status`
# is set when it was not an error but the script ending the session itself.
.pl_stopped_at <- function(x, fault) {
  message <- fault$message %||% "Stopped before completing."
  where <- ""
  if (!is.null(fault$stmt)) {
    where <- .pl_stmt_where(x, x$statements[[fault$stmt]])
  } else if (!is.null(fault$script)) {
    where <- x$scripts[[fault$script]]$name %||% ""
    if (startsWith(where, "<")) where <- ""
  }
  list(where = where, message = message, stmt = fault$stmt, script = fault$script,
       status = fault$status)
}

# Human name of a node: the variable it is bound to, or its place in a chain.
.pl_node_title <- function(x, id) {
  n <- x$nodes[[id]]
  if (is.null(n)) return(id)
  if (!is.null(n$name)) {
    return(if (isTRUE(n$version > 1L)) paste0(n$name, " (v", n$version, ")") else n$name)
  }
  # Walk down to the table this intermediate step ends up in.
  owner <- .pl_owner_table(x, id)
  if (!is.null(owner)) paste0(n$op, " \u2192 ", owner) else n$op
}

# The named table an intermediate step flows into, if there is exactly one path.
.pl_owner_table <- function(x, id) {
  kids <- x$children %||% .pl_children(x)
  seen <- character()
  repeat {
    next_ids <- kids[[id]]
    next_ids <- next_ids[vapply(next_ids, function(k) {
      kid <- x$nodes[[k]]
      !is.null(kid) && length(kid$parents) > 0L && identical(kid$parents[[1L]], id)
    }, logical(1L))]
    if (length(next_ids) != 1L || next_ids %in% seen) return(NULL)
    id <- next_ids[[1L]]
    seen <- c(seen, id)
    n <- x$nodes[[id]]
    if (!is.null(n$name)) return(n$name)
  }
}

.pl_children <- function(x) {
  kids <- list()
  for (n in x$nodes) {
    for (p in n$parents) kids[[p]] <- c(kids[[p]], n$id)
  }
  kids
}

# Script and line of a step: the verb's own line when it could be placed,
# otherwise the first line of its statement.
.pl_where <- function(x, node) {
  st <- x$statements[[node$stmt %||% ""]]
  if (is.null(st)) return("")
  sc <- x$scripts[[st$script %||% ""]]
  .pl_place(if (is.null(sc)) "" else sc$name, node$line %||% st$line1)
}

# "script.R:12". Code typed at the console has neither a file nor a line, and
# is better left unlabelled than called "<session>" on every row.
.pl_place <- function(file, line) {
  if (!is.null(line) && !is.na(line)) return(paste0(file, ":", line))
  if (startsWith(file, "<")) "" else file
}

#' @rdname audit_pipeline
#' @param x A `pipeline_audit` object.
#' @param n Maximum number of findings to list.
#' @export
print.pipeline_audit <- function(x, n = 12L, ...) {
  visible <- Filter(function(nd) is.null(nd$nested_in), x$nodes)
  tables <- Filter(function(nd) !is.null(nd$name), visible)
  n_read <- sum(vapply(x$io, function(io) identical(io$type, "read"), logical(1L)))
  n_write <- sum(vapply(x$io, function(io) identical(io$type, "write"), logical(1L)))

  cli::cli_h1("Pipeline audit: {.val {x$name}}")
  n_of <- function(n, what) paste0(.pl_n(n), " ", what, .pl_s(n))
  parts <- c(
    if (length(x$scripts) > 1L) n_of(length(x$scripts), "script"),
    n_of(length(x$statements), "statement"),
    n_of(length(tables), "table"),
    n_of(length(visible), "step"),
    if (n_read) paste(n_of(n_read, "file"), "read"),
    if (n_write) paste(if (n_read) .pl_n(n_write) else n_of(n_write, "file"), "written")
  )
  cli::cli_text(paste(parts, collapse = " \u00b7 "))
  ran <- .pl_fmt_secs(x$duration)
  cost <- .pl_fmt_secs(x$overhead)
  cli::cli_text("Ran in {ran} (audit overhead {cost})")
  if (isTRUE(x$failed)) {
    where <- x$error$where %||% ""
    why <- x$error$message %||% "Stopped before completing."
    if (nzchar(where)) {
      cli::cli_alert_danger("Stopped at {where}: {why}")
    } else {
      cli::cli_alert_danger("Stopped: {why}")
    }
  }

  flags <- x$flags
  # Checks that were not made (.pl_unchecked()): finding nothing is then no
  # verdict on the pipeline, and gets no tick.
  n_left <- length(x$unchecked)
  cli::cli_text("")
  if (!length(flags) && n_left) {
    cli::cli_alert_info("No findings in what was examined.")
  } else if (!length(flags)) {
    cli::cli_alert_success("No findings.")
  } else {
    sev <- vapply(flags, `[[`, character(1L), "severity")
    counts <- c(high = sum(sev == "high"), medium = sum(sev == "medium"),
                info = sum(sev == "info"))
    cli::cli_text(
      "{.strong Findings:} {.red {counts[['high']]} high} \u00b7 ",
      "{.yellow {counts[['medium']]} medium} \u00b7 {counts[['info']]} info"
    )
    shown <- utils::head(flags, n)
    for (f in shown) {
      mark <- switch(f$severity, high = cli::col_red(cli::symbol$cross),
                     medium = cli::col_yellow("!"), cli::col_blue(cli::symbol$info))
      where <- if (nzchar(f$where %||% "")) paste0(f$where, "  ") else ""
      cli::cli_text("{mark} {.emph {where}}{f$title}")
    }
    if (length(flags) > length(shown)) {
      cli::cli_text("{.emph \u2026 and {length(flags) - length(shown)} more in the report.}")
    }
  }
  gaps <- Filter(function(g) !g$kind %in% c("keys", "baseline"), x$coverage)
  if (length(gaps)) {
    cli::cli_text("")
    cli::cli_alert_warning(
      "Not everything could be checked ({length(gaps)} gap{?s} in coverage): see the report."
    )
  }
  if (n_left) {
    cli::cli_alert_warning(paste(
      "{n_left} check{?s} {?was/were} not made, because the data {?it is/they are} about",
      "was not in memory when the audit looked: see {.code $unchecked}."
    ))
  }
  if (!is.null(x$report)) {
    cli::cli_text("")
    cli::cli_alert_info("Report: {.file {x$report}}")
  }
  if (length(x$notes)) {
    cli::cli_text("")
    cli::cli_alert_warning(
      "{length(x$notes)} internal note{?s}; see {.code $notes}."
    )
  }
  invisible(x)
}

.pl_fmt_secs <- function(x) {
  if (is.null(x) || is.na(x)) return("?")
  if (x < 1) sprintf("%.0f ms", x * 1000)
  else if (x < 120) sprintf("%.1f s", x)
  else sprintf("%.1f min", x / 60)
}


# -- HTML report --------------------------------------------------------------

# The audit as the plain structure embedded in the report.
.pl_report_data <- function(x) {
  stamp <- function(t) format(t, "%Y-%m-%d %H:%M:%S")
  list(
    # First, where .pl_replaceable() looks for it.
    generator = "tidyaudit",
    meta = list(
      name = x$name, mode = x$mode, created = stamp(x$created),
      duration = x$duration, overhead = x$overhead, failed = isTRUE(x$failed),
      error = x$error, values = isTRUE(x$values),
      version = as.character(utils::packageVersion("tidyaudit")),
      r = R.version.string
    ),
    # Where each script is on this machine stays out of the report.
    scripts = lapply(unname(x$scripts), function(sc) sc[setdiff(names(sc), "full")]),
    statements = unname(x$statements),
    # How the file was that was read is for comparing runs, not for the page.
    nodes = lapply(unname(x$nodes), function(n) n[setdiff(names(n), "file_state")]),
    columns = x$columns,
    files = unname(x$files),
    io = x$io,
    # Where a problem was met again, and at which statement, is for comparing
    # runs, not for the page.
    flags = lapply(unname(x$flags), function(f) f[setdiff(names(f), c("also_at", "stmt"))]),
    areas = lapply(.pl_areas, function(a) {
      a$examined <- x$examined[[a$id]]
      # What the area did not look at: said next to its verdict.
      a$unexamined <- x$unexamined[[a$id]]
      a
    }),
    unchecked = x$unchecked,
    coverage = x$coverage,
    outputs = x$outputs,
    drift = x$drift,
    keys = x$keys,
    notes = x$notes
  )
}

.pl_export <- function(x, file = NULL, open = FALSE) {
  rlang::check_installed("jsonlite", reason = "to write the audit report")
  if (!is.null(file) &&
      (!is.character(file) || length(file) != 1L || is.na(file))) {
    cli::cli_abort("{.arg file} must be a single file path or {.val NULL}.")
  }
  template <- system.file("templates", "pipeline_report.html", package = "tidyaudit")
  if (!nzchar(template)) {
    cli::cli_abort("Report template not found. Is the package installed correctly?")
  }
  json <- jsonlite::toJSON(.pl_report_data(x), auto_unbox = TRUE, null = "null",
                           na = "null", digits = NA, force = TRUE)
  # Data values may contain a closing script tag in any letter case.
  # Whatever text of the run was not valid and got this far must not cost the
  # report: it is written as text, and searched as text right here.
  json <- .pl_valid_text(json)
  json <- gsub("<", "\\u003c", json, fixed = TRUE)
  html <- paste(readLines(template, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  html <- sub("/*__PIPELINE_DATA__*/null", json, html, fixed = TRUE)
  html <- sub("__PIPELINE_TITLE__", .pl_html_escape(x$name), html, fixed = TRUE)

  if (is.null(file)) file <- tempfile("pipeline-audit-", fileext = ".html")
  # The path was checked against the scripts before anything ran. Since then
  # the pipeline has sourced other scripts, read and written files, and may
  # have made links of its own; and audit_export() takes any path at all.
  if (.pl_is_one_of(file, .pl_protected(x))) {
    cli::cli_abort(c(
      "{.path {file}} is one of the scripts or files of this pipeline.",
      "x" = "The report would replace it."
    ))
  }
  # The audit knows the scripts it ran and the files it saw read and written.
  # It does not know what a package ran or read on the pipeline's behalf, so
  # that list is never the whole of what must be kept.
  if (!.pl_replaceable(file)) {
    cli::cli_abort(c(
      "{.path {file}} exists and is not an audit report.",
      "x" = "The report would replace it.",
      "i" = "Remove the file, or give the report another name."
    ))
  }
  # Written as it is, in UTF-8. A connection with an encoding of its own would
  # convert it once more in a session that is not in UTF-8, such as one that
  # cron starts, and the page would be cut off or garbled.
  con <- file(file, open = "w")
  on.exit(close(con), add = TRUE)
  writeLines(enc2utf8(html), con = con, useBytes = TRUE)
  if (isTRUE(open) && interactive()) utils::browseURL(file)
  invisible(normalizePath(file, winslash = "/", mustWork = FALSE))
}

# TRUE when writing a report to `path` destroys nothing: there is no file
# there, or an empty one, or a report written by an earlier audit. Anything
# else is somebody's file, under whatever name the path leads to it.
.pl_replaceable <- function(path) {
  if (!file.exists(path)) return(TRUE)
  # A link is asked about the file behind it. On Windows the link itself
  # reports no size, and would pass for an empty file.
  real <- normalizePath(path, winslash = "/", mustWork = FALSE)
  info <- file.info(real, extra_cols = FALSE)
  if (isTRUE(info$isdir)) return(FALSE)
  # No size means an empty file, or something that is not a file (a pipe, a
  # device) and must not be opened to find out. Windows has no such thing
  # behind a path, and is where a size of none is not to be taken at its
  # word: there the content decides.
  sized <- isTRUE(info$size > 0)
  if (!sized && !identical(.Platform$OS.type, "windows")) return(TRUE)
  head <- tryCatch(readBin(path, "raw", n = 262144L), error = function(e) NULL)
  if (is.null(head)) return(FALSE)
  if (!length(head)) return(TRUE)
  all(vapply(.pl_report_marks, function(mark) {
    length(grepRaw(mark, head, fixed = TRUE)) > 0L
  }, logical(1L)))
}

# What a report is known by: the line that names what wrote it, and its data,
# which opens with the same name. Any page may have a part called
# "pipeline-data", and a page about audits may say so; neither is a report.
.pl_report_marks <- c(
  "<meta name=\"generator\" content=\"tidyaudit pipeline audit\">",
  "<script type=\"application/json\" id=\"pipeline-data\">{\"generator\":\"tidyaudit\","
)

.pl_html_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}
