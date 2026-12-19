# Pipeline audit: what changed since an earlier run.
#
# PROTOTYPE. A refreshed input is the most common source of surprises, and the
# hardest to see from inside one run. Given the audit of an earlier run, each
# named table is compared with the table of the same name there: its schema,
# its size, its categories and its missing values.
#
# Tables are matched by name at two points, when the name is first bound and
# when it is last bound, so adding a verb in the middle of a script does not
# shift every later comparison. A change is reported where it first appears
# and not again at every table downstream of it.

.pl_read_baseline <- function(baseline, call = rlang::caller_env()) {
  if (is.null(baseline)) return(NULL)
  if (is.character(baseline) && length(baseline) == 1L && !is.na(baseline)) {
    if (!file.exists(baseline)) {
      cli::cli_abort("Baseline file not found: {.path {baseline}}", call = call)
    }
    baseline <- readRDS(baseline)
  }
  if (!inherits(baseline, "pipeline_audit")) {
    cli::cli_abort(c(
      "{.arg baseline} must be an earlier pipeline audit.",
      "i" = "Pass the object returned by {.fn audit_pipeline}, or the path of one saved with {.fn saveRDS}."
    ), call = call)
  }
  baseline
}

# First and last node bound to each table name, in execution order.
.pl_named_states <- function(x) {
  out <- list()
  for (node in x$nodes) {
    if (is.null(node$name) || !is.null(node$nested_in)) next
    entry <- out[[node$name]] %||% list(first = node$id)
    entry$last <- node$id
    out[[node$name]] <- entry
  }
  out
}

.pl_drift <- function(x, baseline) {
  x$via_file <- .pl_via_file(x)
  # Every column the two runs share is looked up in both.
  x$columns <- .pl_keyed(x$columns)
  baseline$columns <- .pl_keyed(baseline$columns)
  now <- .pl_named_states(x)
  then <- .pl_named_states(baseline)

  flags <- list()
  seen <- list()
  add <- function(node, severity, code, title, detail = NULL, columns = NULL) {
    flags[[length(flags) + 1L]] <<- list(
      node = node$id, table = .pl_node_title(x, node$id), severity = severity,
      code = code, area = "drift", title = title, detail = detail,
      columns = columns, where = .pl_where(x, node)
    )
    invisible(NULL)
  }
  # TRUE unless a table upstream of `node` already reported this change.
  first_time <- function(node, key) {
    prior <- seen[[key]]
    if (length(prior) && any(prior %in% .pl_ancestors(x, node$id))) return(FALSE)
    seen[[key]] <<- c(prior, node$id)
    TRUE
  }

  tables <- list()
  for (name in names(now)) {
    if (is.null(then[[name]])) {
      tables[[length(tables) + 1L]] <- list(name = name, status = "new")
      next
    }
    points <- unique(c("first", "last"))
    if (identical(now[[name]]$first, now[[name]]$last) &&
        identical(then[[name]]$first, then[[name]]$last)) points <- "first"
    for (point in points) {
      new <- x$nodes[[now[[name]][[point]]]]
      old <- baseline$nodes[[then[[name]][[point]]]]
      cmp <- .pl_compare_states(x, baseline, new, old)
      cmp$name <- name
      cmp$point <- if (length(points) > 1L) point else "only"
      cmp$node <- new$id
      tables[[length(tables) + 1L]] <- cmp
      .pl_drift_flags(new, cmp, add, first_time)
    }
  }
  gone <- setdiff(names(then), names(now))
  for (name in gone) tables[[length(tables) + 1L]] <- list(name = name, status = "gone")

  list(
    against = sprintf("%s (%s)", baseline$name, format(baseline$created, "%Y-%m-%d %H:%M")),
    tables = tables,
    gone = gone,
    flags = flags
  )
}

.pl_compare_states <- function(x, baseline, new, old) {
  common <- intersect(old$col_names, new$col_names)
  added <- setdiff(new$col_names, old$col_names)
  removed <- setdiff(old$col_names, new$col_names)
  prof <- function(audit, node, col) audit$columns[[node$cols[[match(col, node$col_names)]]]]

  retyped <- list()
  categories <- list()
  missing <- list()
  shifted <- list()
  unchecked <- list()
  # Nothing is known of the values of a column that was not read (a lazy
  # reader still had it on file), or whose profile could not be taken.
  unknown <- function(p) is.null(p) || isTRUE(p$kind %in% c("unread", "other"))
  counted <- function(p) !is.null(p$n_na) && !is.na(p$n_na)
  for (col in common) {
    a <- prof(baseline, old, col)
    b <- prof(x, new, col)
    if (!identical(a$type, b$type)) {
      retyped[[length(retyped) + 1L]] <- list(column = col, from = a$type, to = b$type)
      next
    }
    # What could not be compared for this column is not the same as what was
    # compared and found the same, and is kept apart from it: its missing
    # rate when a count is not known on either side, and its categories when
    # it is text whose values are not known on either side.
    no_rate <- !counted(a) || !counted(b)
    no_values <- (unknown(a) || unknown(b)) && isTRUE(b$type %in% c("character", "factor"))
    if (no_rate || no_values) {
      unread_a <- identical(a$kind, "unread")
      unread_b <- identical(b$kind, "unread")
      unchecked[[length(unchecked) + 1L]] <- list(
        column = col,
        what = c(if (no_values) "categories", if (no_rate) "missing"),
        why = if (unread_a && unread_b) {
          "not read in either run"
        } else if (unread_b) {
          "not read in this run"
        } else if (unread_a) {
          "not read in the earlier run"
        } else {
          "could not be examined"
        }
      )
    }
    if (!is.null(a$levels) && !is.null(b$levels)) {
      appeared <- setdiff(b$levels, a$levels)
      vanished <- setdiff(a$levels, b$levels)
      if (length(appeared) || length(vanished)) {
        categories[[length(categories) + 1L]] <- list(
          column = col, appeared = utils::head(appeared, 6L),
          vanished = utils::head(vanished, 6L),
          n_appeared = length(appeared), n_vanished = length(vanished)
        )
      }
    }
    share_a <- if (isTRUE(old$nrow > 0)) (a$n_na %||% NA) / old$nrow else 0
    share_b <- if (isTRUE(new$nrow > 0)) (b$n_na %||% NA) / new$nrow else 0
    # Without a count on both sides there is no rate to compare (`unchecked`).
    if (!no_rate && isTRUE(abs(share_b - share_a) >= 0.05)) {
      missing[[length(missing) + 1L]] <- list(column = col, from = share_a, to = share_b)
    }
    # Identifiers grow with the table; a moving mean says nothing about them.
    counter <- isTRUE(a$unique) || isTRUE(b$unique) ||
      grepl(.pl_id_like, tolower(.pl_valid_text(col)), perl = TRUE)
    if (!counter && identical(a$kind, "num") && isTRUE(is.finite(a$mean)) &&
        isTRUE(is.finite(b$mean)) && a$mean != 0) {
      rel <- (b$mean - a$mean) / abs(a$mean)
      if (abs(rel) >= 0.25) {
        shifted[[length(shifted) + 1L]] <- list(column = col, from = a$mean,
                                                to = b$mean, rel = rel)
      }
    }
  }
  list(
    status = "compared",
    rows = c(old$nrow, new$nrow),
    added = added, removed = removed, retyped = retyped,
    reordered = !length(added) && !length(removed) &&
      !identical(old$col_names, new$col_names),
    categories = categories, missing = missing, shifted = shifted,
    # Columns the two runs share, and those of them that could not be
    # compared, each with what was not and why.
    n_common = length(common), unchecked = unchecked
  )
}

.pl_drift_flags <- function(node, cmp, add, first_time) {
  what <- sprintf("`%s`", node$name)
  if (length(cmp$removed) || length(cmp$retyped)) {
    cols <- c(cmp$removed, vapply(cmp$retyped, `[[`, character(1L), "column"))
    if (first_time(node, paste("schema", paste(sort(cols), collapse = ",")))) {
      parts <- c(
        if (length(cmp$removed)) paste0("no longer has ", .pl_cols_text(cmp$removed)),
        if (length(cmp$retyped)) paste0("changed type: ", paste(vapply(cmp$retyped, function(r) {
          sprintf("`%s` %s to %s", r$column, r$from, r$to)
        }, character(1L)), collapse = ", "))
      )
      add(node, "high", "schema_changed", sprintf("%s %s", what, paste(parts, collapse = "; ")),
          "Compared with the earlier run. Code written for the old columns may now fail, or quietly do something else.",
          columns = cols)
    }
  }
  if (length(cmp$added) &&
      first_time(node, paste("added", paste(sort(cmp$added), collapse = ",")))) {
    add(node, "medium", "columns_added",
        sprintf("%s has new column%s since the earlier run: %s", what,
                .pl_s(length(cmp$added)), .pl_cols_text(cmp$added)),
        NULL, columns = cmp$added)
  }
  if (isTRUE(cmp$reordered) && first_time(node, "reordered")) {
    add(node, "info", "columns_reordered",
        sprintf("%s has the same columns as before, in a different order", what),
        "Harmless unless something selects columns by position.")
  }
  old <- cmp$rows[[1L]]
  new <- cmp$rows[[2L]]
  if (isTRUE(old > 0) && abs(new - old) >= 0.2 * old && first_time(node, "rows")) {
    add(node, "medium", "row_count_changed",
        sprintf("%s went from %s to %s rows since the earlier run (%s%s)", what,
                .pl_n(old), .pl_n(new), if (new > old) "+" else "", .pl_pct((new - old) / old)),
        "A change this large is worth confirming with whoever supplies the data.")
  }
  for (ct in cmp$categories) {
    if (ct$n_appeared && first_time(node, paste("new_cat", ct$column))) {
      add(node, "medium", "new_categories",
          sprintf("`%s` has %s value%s not seen in the earlier run: %s", ct$column,
                  .pl_n(ct$n_appeared), .pl_s(ct$n_appeared),
                  .pl_quote_vals(ct$appeared)),
          "Recodes, lookups and case_when() branches written for the old values will not cover them.",
          columns = ct$column)
    }
    if (ct$n_vanished && first_time(node, paste("gone_cat", ct$column))) {
      add(node, "info", "categories_gone",
          sprintf("`%s` no longer contains %s", ct$column, .pl_quote_vals(ct$vanished)),
          NULL, columns = ct$column)
    }
  }
  for (m in cmp$missing) {
    if (first_time(node, paste("missing", m$column))) {
      add(node, if (m$to > m$from) "medium" else "info", "missing_rate_changed",
          sprintf("`%s` went from %s to %s missing since the earlier run", m$column,
                  .pl_pct(m$from), .pl_pct(m$to)),
          NULL, columns = m$column)
    }
  }
  for (sh in cmp$shifted) {
    if (first_time(node, paste("mean", sh$column))) {
      add(node, "info", "values_shifted",
          sprintf("The mean of `%s` moved from %s to %s since the earlier run (%s%s)",
                  sh$column, .pl_num(sh$from), .pl_num(sh$to),
                  if (sh$rel > 0) "+" else "", .pl_pct(sh$rel)),
          NULL, columns = sh$column)
    }
  }
  invisible(NULL)
}

# Which flags are new since the earlier run, and which are gone. A flag is the
# same flag when it has the same code, table name and columns.
.pl_flag_key <- function(f) {
  table <- sub(" \\(v[0-9]+\\)$", "", f$table %||% "")
  paste(f$code, table, paste(sort(unlist(f$columns)), collapse = ","), sep = "|")
}

#
# A flag that one run has and the other lacks is new, or gone, only if the run
# that lacks it looked: a run that left a column unread (see .pl_lazy()) says
# nothing of it either way. Such a flag is kept apart: `unchecked` on a flag of
# this run that the earlier one could not have raised, and `unconfirmed` for
# those of the earlier run that this one could not have.
.pl_mark_new <- function(x, baseline) {
  flags <- x$flags
  old <- vapply(baseline$flags, .pl_flag_key, character(1L))
  keys <- vapply(flags, .pl_flag_key, character(1L))
  looked_then <- .pl_looked_at(baseline)
  for (i in seq_along(flags)) {
    fresh <- !identical(flags[[i]]$area, "drift") && !(keys[[i]] %in% old)
    if (fresh && !looked_then(flags[[i]])) {
      fresh <- FALSE
      flags[[i]]$unchecked <- TRUE
    }
    flags[[i]]$new <- fresh
  }
  gone <- baseline$flags[!(old %in% keys)]
  gone <- Filter(function(f) !identical(f$area, "drift") && !identical(f$severity, "info"), gone)
  looked_now <- .pl_looked_at(x)
  looked <- vapply(gone, looked_now, logical(1L))
  brief <- function(fs) lapply(fs, function(f) f[c("severity", "title", "where", "table")])
  list(flags = flags, resolved = brief(gone[looked]), unconfirmed = brief(gone[!looked]))
}

# For an audit, a function that says of a flag whether that audit examined
# what the flag is about: FALSE when the table it names is there and the
# columns it names were left unread, or the check it comes from was not made
# for want of a column. TRUE for every flag when the audit left nothing
# unread, which is nearly always, and when the table is not there at all.
.pl_looked_at <- function(audit) {
  kinds <- vapply(audit$columns, function(p) p$kind %||% "other", character(1L))
  skipped <- function(n) {
    isTRUE(n$rows_unread) || length(n$unread_keys) > 0L || isTRUE(n$diag$on_file) ||
      isTRUE(n$diag$problems_so_far) ||
      any(vapply(n$diag$modified, function(m) isTRUE(m$not_compared), logical(1L)))
  }
  if (!any(kinds == "unread") && !any(vapply(audit$nodes, skipped, logical(1L)))) {
    return(function(f) TRUE)
  }
  audit$children <- .pl_children(audit)
  bare <- function(title) sub(" \\(v[0-9]+\\)$", "", title %||% "")
  titles <- vapply(names(audit$nodes), function(id) bare(.pl_node_title(audit, id)), character(1L))
  function(f) {
    for (n in audit$nodes[titles == bare(f$table)]) {
      unread <- kinds[n$cols] %in% "unread"
      cols <- unlist(f$columns)
      # Named as the flag names them: with what is not valid text spelled out.
      named <- .pl_valid_text(n$col_names %||% character(length(n$cols)))
      about <- if (length(cols)) named %in% cols else rep(TRUE, length(unread))
      if (any(unread & about)) return(FALSE)
      join <- identical(n$class, "join")
      missed <- switch(
        f$area %||% "",
        keys = isTRUE(n$rows_unread) || length(n$unread_keys) > 0L ||
          (!join && isTRUE(n$diag$on_file)),
        joins = join && isTRUE(n$diag$on_file),
        types = isTRUE(n$diag$problems_so_far) ||
          any(vapply(n$diag$modified, function(m) {
            isTRUE(m$not_compared) && (!length(cols) || m$column %in% cols)
          }, logical(1L))),
        FALSE
      )
      if (missed) return(FALSE)
    }
    TRUE
  }
}
