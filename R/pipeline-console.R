# Pipeline audit: console messages.
#
# PROTOTYPE. The record that feeds the report can also speak while the code
# runs. After each top-level statement, every join and every filter gets one
# line, and any other step stays silent unless it raised a finding of high or
# medium severity. The findings come from the same rules the report uses
# (pipeline-flags.R), run over the steps of the statement that just ended, so
# the console and the report cannot disagree.

# Findings that a join or filter line already states. They set the mark of
# that line instead of being printed again.
.pl_say_covered <- c("join_row_growth", "join_many_to_many", "join_unmatched",
                     "join_rows_lost", "join_no_match", "join_cartesian",
                     "filter_most", "filter_none", "filter_na", "empty_result")

# Lines printed for one statement before the rest is left to the report.
.pl_say_max <- 8L

.pl_say_rank <- c(high = 1, medium = 2, info = 3)

# TRUE or FALSE for a `messages` argument. `NULL` means: speak when statements
# are typed at the console, stay quiet when a script is run.
.pl_messages <- function(messages, console = FALSE, call = rlang::caller_env()) {
  if (is.null(messages)) return(isTRUE(console))
  if (!isTRUE(messages) && !isFALSE(messages)) {
    cli::cli_abort("{.arg messages} must be {.val TRUE}, {.val FALSE} or {.val NULL}.",
                   call = call)
  }
  messages
}

# A view of the running session with the shape the rules expect from a
# finished audit. Nodes, column profiles and statements stay in their
# environments: the rules only ever look them up by id.
.pl_live <- function(s) {
  files <- s$files
  if (length(files)) names(files) <- vapply(files, `[[`, character(1L), "id")
  x <- list(nodes = s$nodes, columns = s$colprof, statements = s$stmts,
            scripts = s$scripts, files = files, io = s$io,
            children = s$children)
  x$via_file <- .pl_via_file(x)
  # Good for one statement: the next one may find the tables changed.
  x$lineage <- .pl_lineage()
  x
}

# Say what statement `sid` did.
.pl_say <- function(s, sid) {
  stmt <- s$stmts[[sid]]
  if (is.null(stmt)) return(invisible(NULL))
  x <- .pl_live(s)

  found <- list()
  add <- function(node, severity, code, area, title, detail = NULL,
                  columns = NULL, where = NULL) {
    # A finding quotes names and values of the data, which are written out
    # here if they are not valid text; see .pl_valid_text().
    found[[length(found) + 1L]] <<- list(
      node = if (is.null(node)) "" else node$id,
      severity = severity, code = code, title = .pl_valid_text(title)
    )
    invisible(NULL)
  }
  state <- s$say
  # Tables of earlier statements of which something was learned in this one: a
  # column that was still on file when they were recorded is in memory now
  # (see .pl_revisit()). What is found of such a column is said here, of the
  # earliest table first, as it would have been said then.
  late <- s$caught_up
  s$caught_up <- list()
  late <- late[setdiff(names(late), stmt$nodes)]
  late <- late[order(as.integer(sub("^n", "", names(late))))]
  for (id in names(late)) {
    node <- s$nodes[[id]]
    if (is.null(node) || !is.null(node$nested_in) || isTRUE(node$abandoned)) next
    learned <- .pl_valid_text(late[[id]])
    state$seen <- .pl_rules_columns(x, node, function(node, severity, code, area, title,
                                                      detail = NULL, columns = NULL,
                                                      where = NULL) {
      if (any(columns %in% learned)) add(node, severity, code, area, title, detail, columns, where)
      invisible(NULL)
    }, state$seen)
  }
  for (id in stmt$nodes) {
    state$seen <- .pl_rules_node(x, s$nodes[[id]], add, state$seen)
  }
  for (io in s$io) {
    if (identical(io$stmt, sid)) {
      state$written <- .pl_rule_write(x, io, add, state$written)
    }
  }
  state$code <- .pl_rule_code(stmt, state$code, add, "")

  # In a script every line says where it comes from. At the console the
  # statement is right above, and there is no line number to give.
  located <- !is.null(stmt$line1) && !is.na(stmt$line1)
  lines <- list()
  put <- function(severity, text, node = NULL, base = FALSE) {
    where <- if (!located) "" else if (is.null(node)) .pl_stmt_where(x, stmt)
             else .pl_where(x, node)
    lines[[length(lines) + 1L]] <<- list(severity = severity, text = text,
                                         where = where, base = base)
    invisible(NULL)
  }

  node_of <- vapply(found, `[[`, character(1L), "node")
  used <- logical(length(found))
  for (id in stmt$nodes) {
    node <- s$nodes[[id]]
    if (is.null(node) || !is.null(node$nested_in) || isTRUE(node$abandoned)) next
    mine <- which(node_of == id)
    base <- switch(node$class,
                   join = .pl_say_join(s, node),
                   filter = .pl_say_filter(node),
                   NULL)
    if (!is.null(base)) {
      severity <- "info"
      for (k in mine) {
        f <- found[[k]]
        if (!f$code %in% .pl_say_covered) next
        used[[k]] <- TRUE
        if (.pl_say_rank[[f$severity]] < .pl_say_rank[[severity]]) severity <- f$severity
      }
      put(severity, base, node, base = TRUE)
    }
    for (k in mine) {
      if (used[[k]]) next
      used[[k]] <- TRUE
      f <- found[[k]]
      if (!identical(f$severity, "info")) put(f$severity, .pl_say_prefix(node, f$title), node)
    }
  }
  # Findings about the statement itself, or about a table from an earlier one
  # (a file written twice, a draw without a seed).
  for (k in which(!used)) {
    f <- found[[k]]
    if (identical(f$severity, "info")) next
    if (f$node %in% names(late)) {
      put(f$severity, .pl_say_prefix(s$nodes[[f$node]], f$title), s$nodes[[f$node]])
    } else {
      put(f$severity, f$title)
    }
  }

  # What this statement did that the audit could not follow.
  if (isTRUE(stmt$overflow) && length(stmt$op_counts)) {
    counts <- unlist(stmt$op_counts)
    counts <- utils::head(counts[order(-counts)], 4L)
    put("info", sprintf(
      "Too many calls in one statement to check each one (%s). The result is still recorded.",
      paste(sprintf("%s %s", .pl_n(counts), names(counts)), collapse = ", ")
    ))
  }
  if (!isTRUE(state$foreign_told) && s$foreign_n > 0L) {
    state$foreign_told <- TRUE
    e <- s$foreign[[1L]]
    put("info", sprintf(
      "%s() worked on a table that is not a data frame (%s). Such tables are examined once they are collected into memory.",
      e$op, e$class
    ))
  }
  for (e in s$displaced) {
    if (!identical(e$stmt, sid)) next
    put("info", sprintf(
      "Something attached an environment in front of the audit's. Calls to %s made after that in this statement may be missing.",
      paste(utils::head(e$masked, 4L), collapse = ", ")
    ))
  }
  s$say <- state

  if (!length(lines)) return(invisible(NULL))
  more <- 0L
  if (length(lines) > .pl_say_max) {
    # Keep the most serious lines, in the order they happened.
    rank <- vapply(lines, function(l) {
      .pl_say_rank[[l$severity]] - if (isTRUE(l$base)) 0.5 else 0
    }, numeric(1L))
    keep <- sort(order(rank, seq_along(lines))[seq_len(.pl_say_max)])
    more <- length(lines) - length(keep)
    lines <- lines[keep]
  }
  for (l in lines) .pl_say_line(l$severity, l$where, l$text)
  if (more > 0L) {
    note <- sprintf("... and %d more for this statement in the report.", more)
    cli::cli_bullets(c(" " = "{.emph {note}}"))
  }
  invisible(NULL)
}

# One line, marked the way the summary marks a finding of that severity.
.pl_say_line <- function(severity, where, text) {
  # The line of a join or a filter names columns too.
  text <- .pl_valid_text(text)
  where <- .pl_valid_text(where)
  bullet <- switch(severity, high = "x", medium = "!", "i")
  where <- if (nzchar(where)) paste0(where, "  ") else ""
  cli::cli_bullets(stats::setNames("{.emph {where}}{text}", bullet))
  invisible(NULL)
}

# A finding that does not say which table it is about gets the table's name
# in front. Findings about a verb already start with the verb.
.pl_say_prefix <- function(node, title) {
  label <- node$name %||% node$op
  anchored <- startsWith(title, node$op) ||
    grepl(paste0("`", label, "`"), title, fixed = TRUE) ||
    grepl(paste0("`", label, " (v"), title, fixed = TRUE)
  if (anchored) title else paste0(label, ": ", title)
}

# How a table is referred to in a line: by the variable that holds it.
.pl_say_table <- function(s, id, fallback) {
  node <- if (is.null(id) || is.na(id)) NULL else s$nodes[[id]]
  if (is.null(node) || is.null(node$name)) fallback else paste0("`", node$name, "`")
}

# The one line every join gets. "Rows in" are those of the left table, the
# one a pipe carries into the join.
.pl_say_join <- function(s, node) {
  d <- node$diag
  if (is.null(d) || is.null(d$n_x) || is.null(d$n_out)) return(NULL)
  type <- d$type
  if (identical(type, "cross_join")) {
    return(sprintf("cross_join: %s x %s = %s rows.", .pl_n(d$n_x), .pl_n(d$n_y),
                   .pl_n(d$n_out)))
  }
  left  <- .pl_say_table(s, node$parents[1L], "the left table")
  right <- .pl_say_table(s, node$parents[2L], "the right table")
  filtering <- type %in% c("semi_join", "anti_join")
  head <- if (filtering) {
    sprintf("%s: kept %s of %s rows", type, .pl_n(d$n_out), .pl_n(d$n_x))
  } else {
    sprintf("%s: %s rows in, %s out", type, .pl_n(d$n_x), .pl_n(d$n_out))
  }
  if (is.null(d$relation)) {
    why <- d$why %||% if (!is.null(d$note)) "the join condition is not a plain equality"
    return(paste0(head, ". Matches were not checked", if (!is.null(why)) paste0(": ", why), "."))
  }
  if (identical(d$relation, "no matches")) return(paste0(head, ". No key matched."))
  if (filtering) {
    return(sprintf("%s, those %s a match in %s.", head,
                   if (identical(type, "semi_join")) "with" else "without", right))
  }

  parts <- character()
  extra <- d$extra %||% 0
  if (extra > 0) {
    added <- sprintf("%s row%s added because", .pl_n(extra), .pl_s(extra))
    parts <- c(parts, if (identical(d$relation, "many-to-many")) {
      paste(added, "key values repeat in both tables")
    } else if (grepl("right", type)) {
      sprintf("%s %s repeats %s key value%s", added, left, .pl_n(d$n_dup_keys_x),
              .pl_s(d$n_dup_keys_x))
    } else {
      sprintf("%s %s repeats %s key value%s", added, right, .pl_n(d$n_dup_keys_y),
              .pl_s(d$n_dup_keys_y))
    })
  }
  only_x <- d$n_only_x %||% 0
  if (only_x > 0) {
    kept <- grepl("left_join|full_join|nest_join|merge \\((left|full)\\)", type)
    parts <- c(parts, sprintf(
      "%s row%s (%s) found no match in %s%s", .pl_n(only_x), .pl_s(only_x),
      .pl_pct(only_x / max(d$n_x, 1)), right,
      if (kept) "" else if (only_x == 1) " and was dropped" else " and were dropped"
    ))
  }
  only_y <- d$n_only_y %||% 0
  if (only_y > 0 && grepl("right_join|full_join|merge \\((right|full)\\)", type)) {
    parts <- c(parts, sprintf("%s row%s of %s found no match in %s", .pl_n(only_y),
                              .pl_s(only_y), right, left))
  }
  if (!length(parts)) return(paste0(head, ". Every row matched once."))
  paste0(head, ". ", paste(parts, collapse = "; "), ".")
}

# The one line every filter gets.
.pl_say_filter <- function(node) {
  d <- node$diag
  if (is.null(d) || is.null(d$n_in) || is.null(d$n_out)) return(NULL)
  op <- node$op
  if (d$n_in == 0) return(sprintf("%s: the input has no rows.", op))
  if (d$dropped <= 0) return(sprintf("%s: kept all %s rows.", op, .pl_n(d$n_in)))
  if (d$n_out == 0) return(sprintf("%s: dropped all %s rows.", op, .pl_n(d$n_in)))
  na <- ""
  if (isTRUE(d$na_dropped > 0)) {
    cols <- vapply(d$na_columns, `[[`, character(1L), "column")
    na <- sprintf(
      ", %s because the condition was NA%s", .pl_n(d$na_dropped),
      if (length(cols)) paste0(" (missing values in ", .pl_cols_text(cols, 3L), ")") else ""
    )
  }
  sprintf("%s: dropped %s of %s rows (%s)%s.", op, .pl_n(d$dropped), .pl_n(d$n_in),
          .pl_pct(d$dropped / d$n_in), na)
}
