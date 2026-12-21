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

  # A run that met a table of which nothing could be read did not follow
  # every table (.pl_followable()): a table it does not have under a name may
  # be one it did not follow, and is then not known to be new, or gone.
  not_all <- "it did not follow every table, and this may be one of those it did not follow"
  adrift_now <- .pl_adrift(x)
  adrift_then <- .pl_adrift(baseline)
  tables <- list()
  for (name in names(now)) {
    if (is.null(then[[name]])) {
      tables[[length(tables) + 1L]] <- if (adrift_then) {
        list(name = name, status = "unexamined", why = paste("in the earlier run:", not_all))
      } else {
        list(name = name, status = "new")
      }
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
  # A name that now holds a table of which nothing could be read is not the
  # name of a table that is gone: the table is there, and was not compared.
  away <- unlist(lapply(x$unreadable, function(e) e$name))
  gone <- setdiff(names(then), names(now))
  for (name in gone) {
    tables[[length(tables) + 1L]] <- if (name %in% away) {
      list(name = name, status = "unexamined",
           why = "in this run its names or other attributes were not in memory when the audit looked")
    } else if (adrift_now) {
      list(name = name, status = "unexamined", why = paste("in this run:", not_all))
    } else {
      list(name = name, status = "gone")
    }
  }
  if (adrift_now) gone <- character()

  list(
    against = sprintf("%s (%s)", baseline$name, format(baseline$created, "%Y-%m-%d %H:%M")),
    tables = tables,
    gone = gone,
    flags = flags
  )
}

# TRUE for a run that may not have followed every table: it met one of which
# nothing could be read, or a step that was given something that was not in
# memory, which may have been one of its tables.
.pl_adrift <- function(x) {
  length(x$unreadable) > 0L ||
    any(vapply(x$nodes, function(n) length(n$away) > 0L, logical(1L)))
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
  for (col in common) {
    a <- prof(baseline, old, col)
    b <- prof(x, new, col)
    # The type of a column is known whether or not it was read.
    changed <- !identical(a$type, b$type)
    if (changed) {
      retyped[[length(retyped) + 1L]] <- list(column = col, from = a$type, to = b$type)
    }
    # A column that was not examined in one of the two runs has no missing
    # rate, no categories and no mean to compare (pipeline-gate.R). It is not
    # the same as before: it was not compared, whether or not its type is.
    then <- .pl_is_unexamined(a)
    now <- .pl_is_unexamined(b)
    if (!then && !now && changed) next
    if (then || now) {
      unchecked[[length(unchecked) + 1L]] <- list(
        column = col,
        why = if (then && now) {
          "not examined in either run"
        } else if (now) {
          "not examined in this run"
        } else {
          "not examined in the earlier run"
        }
      )
      next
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
    share_a <- if (isTRUE(old$nrow > 0)) (a$n_na %||% 0) / old$nrow else 0
    share_b <- if (isTRUE(new$nrow > 0)) (b$n_na %||% 0) / new$nrow else 0
    # A column whose profile could not be taken may have no count to compare.
    if (isTRUE(abs(share_b - share_a) >= 0.05)) {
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
    # The columns the two runs share, and those of them that were not
    # compared, each with why.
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
# A flag one run has and the other lacks is new, or gone, only if the run
# that lacks it looked. Each run keeps a record of the checks it did not make
# because what they are about was not in memory (see .pl_unchecked()). A flag
# of this run whose check the earlier run did not make was "not checked
# before", and is not called new. A flag of the earlier run whose check this
# run did not make "could not be looked for" (`unconfirmed`), and is not
# counted among those that no longer appear (`resolved`).
.pl_mark_new <- function(x, baseline) {
  flags <- x$flags
  then <- baseline$flags
  old <- vapply(then, .pl_flag_key, character(1L))
  keys <- vapply(flags, .pl_flag_key, character(1L))
  bare <- function(f) sub(" \\(v[0-9]+\\)$", "", f$table %||% "")
  # The records of each run, by the table they are about: a record says
  # nothing of a finding about another table (.pl_covers()).
  by_table <- function(records) {
    if (!length(records)) return(list())
    split(records, vapply(records, bare, character(1L)))
  }
  not_now <- by_table(x$unchecked)
  not_then <- by_table(baseline$unchecked)
  no_path <- function(records) any(vapply(records, function(u) isTRUE(u$paths), logical(1L)))
  attr(not_now, "paths") <- no_path(x$unchecked)
  attr(not_then, "paths") <- no_path(baseline$unchecked)
  covered <- function(f, records) {
    # What is said of the files of a run rests on their paths.
    if (identical(f$basis, "paths")) return(isTRUE(attr(records, "paths")))
    table <- bare(f)
    if (!nzchar(table)) return(FALSE)
    any(vapply(records[[table]], .pl_covers, logical(1L), f = f))
  }
  counts <- function(f) !identical(f$area, "drift")
  # A finding that both runs have under one key is the same finding.
  here <- !(keys %in% old) & vapply(flags, counts, logical(1L))
  there <- !(old %in% keys) & vapply(then, counts, logical(1L))

  # So is one that the two runs have under different keys only because one of
  # them could not examine what the other could. The columns a finding names
  # are part of its key, and a run that could not say which columns it is
  # about names others, or none. And a finding about a column is raised at
  # the first table where the column was examined, which is further down the
  # pipeline in a run that read lazily. Two such findings are paired off, and
  # are neither new nor gone, when they have the same code and
  #   - the same table, or the same columns at different tables, and
  #   - the run in which the finding is not at that place, or not under that
  #     key, did not make the check there.
  cols <- function(f) paste(sort(unlist(f$columns)), collapse = ",")
  # Two tables of this run of which one is upstream of the other: where the
  # finding was raised in the two runs, when it is the same finding.
  x$via_file <- .pl_via_file(x)
  titles <- vapply(x$nodes, function(n) {
    sub(" \\(v[0-9]+\\)$", "", .pl_node_title(x, n$id) %||% "")
  }, character(1L))
  ids <- vapply(x$nodes, function(n) n$id, character(1L))
  above <- new.env(parent = emptyenv())
  upstream <- function(id) {
    if (is.null(above[[id]])) above[[id]] <- c(id, .pl_ancestors(x, id))
    above[[id]]
  }
  in_line <- function(f, g) {
    if (is.null(f$node)) return(FALSE)
    for (other in ids[titles == bare(g)]) {
      if (other %in% upstream(f$node) || f$node %in% upstream(other)) return(TRUE)
    }
    FALSE
  }
  paired <- logical(length(flags))
  met <- logical(length(then))
  for (i in which(here)) {
    f <- flags[[i]]
    for (j in which(there)) {
      g <- then[[j]]
      if (!identical(f$code, g$code)) next
      same_table <- identical(bare(f), bare(g))
      moved <- !same_table && nzchar(cols(f)) && identical(cols(f), cols(g)) && in_line(f, g)
      if (!same_table && !moved) next
      unseen <- covered(g, not_now) || covered(f, not_then) ||
        (same_table && (covered(f, not_now) || covered(g, not_then)))
      if (!unseen) next
      # One finding can stand for several: a column that was examined at one
      # table in one run is examined at each table that first holds it in
      # the other.
      paired[[i]] <- TRUE
      met[[j]] <- TRUE
    }
  }
  there <- there & !met

  # Of a table the earlier run does not have, a finding is new only if that
  # run followed every table.
  tables_then <- unique(vapply(baseline$nodes, function(n) {
    sub(" \\(v[0-9]+\\)$", "", .pl_node_title(baseline, n$id) %||% "")
  }, character(1L)))
  adrift_then <- .pl_adrift(baseline)
  for (i in seq_along(flags)) {
    fresh <- here[[i]] && !paired[[i]]
    unfollowed <- adrift_then && nzchar(bare(flags[[i]])) && !(bare(flags[[i]]) %in% tables_then)
    if (fresh && (covered(flags[[i]], not_then) || unfollowed)) {
      # The earlier run did not make this check.
      fresh <- FALSE
      flags[[i]]$not_checked_before <- TRUE
    } else if (fresh && covered(flags[[i]], not_now)) {
      # This run did not examine all of what the finding is about, and may be
      # saying less of it than the earlier run said, under another code. It
      # is not known to be new.
      fresh <- FALSE
    }
    flags[[i]]$new <- fresh
  }
  gone <- then[there]
  gone <- Filter(function(f) !identical(f$severity, "info"), gone)
  # A finding the earlier run raised about something it had not examined in
  # full says less than it would have (a row dropped "by position", whether
  # or not it differs from the one kept). That this run, which looked, does
  # not raise it is no finding that went away, and is not listed as one.
  gone <- Filter(function(f) !covered(f, not_then), gone)
  # Of a table this run does not have, an earlier finding could be looked
  # for only if every table of this run was followed.
  tables <- unique(titles)
  adrift <- .pl_adrift(x)
  looked <- !vapply(gone, function(f) {
    covered(f, not_now) || (adrift && nzchar(bare(f)) && !(bare(f) %in% tables))
  }, logical(1L))
  brief <- function(fs) lapply(fs, function(f) f[c("severity", "title", "where", "table")])
  list(flags = flags, resolved = brief(gone[looked]), unconfirmed = brief(gone[!looked]))
}
