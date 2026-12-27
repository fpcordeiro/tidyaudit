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
#
# The findings of the two runs are compared step by step: see .pl_mark_new().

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
  length(x$unreadable) > 0L || any(vapply(x$nodes, .pl_all_unsaid, logical(1L)))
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


# ---- The findings of two runs -----------------------------------------------
#
# A finding that one run has and the other lacks is new, or gone, only if the
# other run made the same check at the same step. So the other run is asked
# about that step, and what it says decides:
#
#   it had the problem there too   the finding is neither new nor gone
#   it looked, and found nothing   it is new, or gone
#   it did not look                it was not checked before, or could not be
#                                  looked for now
#   it has no such step, or made   it is new, or gone, unless the problem may
#   another table there            have come in further up, at a step where
#                                  the other run had it, or did not look

# The name of a table without its version.
.pl_unversioned <- function(title) sub(" \\(v[0-9]+\\)$", "", title %||% "")

# A name for an environment to keep something under. R allows one 10,000
# bytes, and a finding can be about a thousand columns.
.pl_env_key <- function(...) {
  key <- paste(..., sep = "\r")
  long <- nchar(key, "bytes") > 1000L
  if (any(long)) {
    key[long] <- vapply(enc2utf8(key[long]), rlang::hash, character(1L), USE.NAMES = FALSE)
  }
  key
}

# The step of the earlier run that each step of this one stands for, or NA.
#
# A step is known by the table it makes, its verb and its call. Of several that
# are alike, as in a loop, the file the data comes from says which is which,
# and then their order. A script is edited between two runs, and a step is
# known all the same when one of these is no longer what it was:
#
#   its call    by the table it makes and its verb, or by its verb and the file;
#   its table   by what it does to a table that is known, or else to the data
#               of the same file. So is one that made no table of its own in
#               one of the runs: `replace_na()` hands its input on when there
#               is nothing to replace;
#   its verb    by the file it reads, by what it is told to do to the data of
#               the same file, or by the table it makes or leads to: vroom()
#               for read.csv(), anti_join() for semi_join(), select() for
#               rename().
#
# What agrees on more is paired first. So a step added in the middle of a
# script leaves the others where they were.
#
# A call can hold a value that is not shown (.pl_placeholder()), where that of
# the other run shows one. The two are taken for the same after the ones that
# are the same as they stand.
.pl_line_up <- function(now, then) {
  a <- now$steps
  b <- then$steps
  to <- rep(NA_integer_, length(a$id))
  # Pairs the steps that are still free and agree on all of `by`, in order. What
  # they agree on as to `needs` has to be something.
  pair <- function(by, from = TRUE, into = TRUE, needs = NULL) {
    if (!is.null(needs)) {
      from <- nzchar(a[[needs]])
      into <- nzchar(b[[needs]])
    }
    kth <- function(x, i) {
      key <- do.call(paste, c(lapply(x[by], `[`, i), sep = "\r"))
      paste(key, stats::ave(i, key, FUN = seq_along), sep = "\r")
    }
    left <- which(is.na(to) & from)
    free <- setdiff(which(rep_len(into, length(b$id))), to)
    if (length(left) && length(free)) to[left] <<- free[match(kth(a, left), kth(b, free))]
  }
  # Pairs the steps that do the same to a table that was paired. A step comes
  # after the one that made its table, so one pass follows it all the way.
  done <- paste(b$up, b$op, b$does, sep = "\r")
  follow <- function() {
    for (i in which(is.na(to) & !is.na(a$up))) {
      if (is.na(to[[a$up[[i]]]])) next
      same <- which(done == paste(to[[a$up[[i]]]], a$op[[i]], a$does[[i]], sep = "\r"))
      to[[i]] <<- setdiff(same, to)[1L]
    }
  }
  by_call <- function() {
    for (file in list("file", NULL)) {
      pair(c("title", "op", "call", file))
      pair(c("op", "call", file), from = !a$named)
      pair(c("op", "call", file), into = !b$named)
    }
  }
  by_call()
  if (any(.pl_hides(c(a$call, b$call)))) {
    for (what in c("call", "does")) {
      text <- c(a[[what]], b[[what]])
      shape <- .pl_shape(text)
      open <- shape %in% shape[.pl_hides(text)]
      text[open] <- shape[open]
      a[[what]] <- utils::head(text, length(a$id))
      b[[what]] <- utils::tail(text, length(b$id))
    }
    done <- paste(b$up, b$op, b$does, sep = "\r")
    by_call()
  }
  follow()
  then_on <- function(...) {
    pair(...)
    follow()
  }
  then_on("file", from = a$reads, into = b$reads)
  then_on(c("title", "op", "does", "file"), needs = "does")
  then_on(c("title", "op", "file"))
  then_on(c("does", "file"), needs = "does")
  then_on(c("title", "op"))
  then_on(c("op", "file"), needs = "file")
  then_on(c("table", "file"), needs = "file")
  then_on("table", needs = "table")
  stats::setNames(b$id[to], a$id)
}

# TRUE for the text of a call that holds a value which is not shown.
.pl_hides <- function(text) grepl("<value>", text, fixed = TRUE)

# The text of a call as it is when none of the values in it are shown.
.pl_shape <- function(text) {
  hide <- function(e) {
    if (identical(e, as.name("<value>"))) return("<value>")
    for (i in if (is.call(e)) seq_along(e)[-1L]) {
      if (!rlang::is_missing(e[[i]])) e[[i]] <- hide(e[[i]])
    }
    # Of a vector or a list of values all of it is one.
    if (.pl_is_literal(e)) "<value>" else e
  }
  # What is done in a loop is there many times over.
  one <- unique(text)
  shape <- vapply(one, function(t) {
    tryCatch({
      # What a verb is told has no verb.
      e <- str2lang(if (startsWith(t, "(")) paste0("f", t) else t)
      paste(deparse(hide(e), width.cutoff = 500L), collapse = " ")
    }, error = function(e) t)
  }, character(1L), USE.NAMES = FALSE)
  shape[match(text, one)]
}

# TRUE when two calls are the same by their text. NA when that cannot be told,
# because one of them holds a value that is not shown and they differ in no more
# than the values, or in a part that was cut off.
.pl_same_text <- function(a, b) {
  if (is.na(a) || is.na(b)) return(FALSE)
  if (a == b) return(TRUE)
  if (!any(.pl_hides(c(a, b)))) return(FALSE)
  if (.pl_shape(a) == .pl_shape(b) || any(endsWith(c(a, b), "\u2026"))) NA else FALSE
}

# TRUE when two files are the same by what they are called. NA when that cannot
# be told, because the path of one of them was not read.
.pl_one_file <- function(a, b) if ("<unread>" %in% c(a, b)) NA else a == b

# What the files of two runs are called when the two are compared: a file that
# both of them have has one name in both. It is the file in the same place, or
# else in the same place as seen from where the run began, for a project can be
# moved, or else the one the script gives by the same path. A temporary file is
# known by its path from the session's own directory for them.
#
# A name in angle brackets does not say which file it is: that of a connection,
# of data in the script itself, of a temporary file that R made up a name for,
# or of one whose path was not read.
.pl_called_files <- function(now, then) {
  runs <- lapply(list(now = now, then = then), function(x) {
    files <- c(x$files, x$stopped)
    text <- function(field) {
      vapply(files, function(f) f[[field]] %||% "", character(1L), USE.NAMES = FALSE)
    }
    at <- text("key")
    at[!text("kind") %in% c("file", "url")] <- NA
    called <- replace(text("display"), text("kind") == "unread", "<unread>")
    session <- "^.*/Rtmp[[:alnum:]]{6}/"
    temp <- grep(session, at)
    called[temp] <- gsub("[0-9a-f]{9,}", "*", sub(session, "", at[temp]))
    made_up <- temp[grepl("[*][^/]*$", called[temp])]
    called[made_up] <- paste0("<", called[made_up], ">")
    if (length(x$dir)) {
      from <- paste0(x$dir, "/")
      near <- which(startsWith(at, from))
      called[near] <- substring(at[near], nchar(from) + 1L)
    }
    # One whose read stopped has no number.
    list(at = at, called = stats::setNames(called, c(names(x$files), character(length(x$stopped)))))
  })
  both <- intersect(runs$now$at, runs$then$at)
  lapply(runs, function(run) {
    same <- !is.na(run$at) & run$at %in% both
    replace(run$called, same, run$at[same])
  })
}

# A run as it is asked about findings: its steps, the checks that were not made
# at each of them (`left`) or at none in particular (`lost`), the files that it
# began to read and has no table of (`cut_off`), and where it had a problem
# (`found`). `files` says what its files are called.
.pl_side <- function(x, flags, files) {
  # An audit saved before there were such records examined everything.
  x$unchecked <- x$unchecked %||% list()
  x$children <- .pl_children(x)
  x$via_file <- .pl_via_file(x)
  at <- vapply(x$unchecked, function(u) u$node %||% "", character(1L))
  side <- list(
    x = x, steps = .pl_steps(x, files),
    left = split(x$unchecked[nzchar(at)], at[nzchar(at)]),
    lost = x$unchecked[!nzchar(at)],
    # The findings about the files of the run that were not looked for in all of
    # them, a path of one of them not having been read.
    paths = unlist(lapply(x$unchecked, `[[`, "paths")),
    adrift = .pl_adrift(x), apart = new.env(hash = TRUE, parent = emptyenv())
  )
  stopped <- files[!nzchar(names(files))]
  side$cut_off <- stopped[startsWith(stopped, "<") | !stopped %in% side$steps$file]
  side$found <- .pl_found(side, flags)
  side
}

# Verbs that are one and the same: dplyr's words for two of base R's, and what
# the audit calls a step of base R that puts a table in the place of another.
.pl_one_verb <- c(transform = "mutate", subset = "filter", modify = "untracked")

# What the steps of a run are known by in another (.pl_line_up()).
.pl_steps <- function(x, files) {
  nodes <- unname(x$nodes)
  own <- vapply(nodes, function(n) is.null(n$nested_in), logical(1L))
  text <- function(f) {
    .pl_valid_text(vapply(nodes[own], function(n) f(n) %||% "", character(1L)))
  }
  op <- text(function(n) n$op)
  file <- .pl_origins(nodes, files)[own]
  title <- .pl_unversioned(text(function(n) .pl_node_title(x, n$id)))
  named <- vapply(nodes[own], function(n) !is.null(n$name), logical(1L))
  # What the verb of a step is told to do, whatever the table it is given is
  # called. Some calls are recorded by their verb alone, or not at all.
  does <- text(function(n) n$label)
  verb <- startsWith(does, paste0(op, "("))
  does[verb] <- substring(does[verb], nchar(op[verb]) + 1L)
  does[grepl("\\(\\)$|outside tracked functions$", does)] <- ""
  # Base R names the table it is given over and over: `d[order(d$v), ]`.
  id <- text(function(n) n$id)
  words <- gregexpr("(*UCP)[\\w.]+", does[!verb], perl = TRUE)
  regmatches(does[!verb], words) <- Map(function(w, n) {
    replace(w, w %in% title[match(n$parents, id)], "")
  }, regmatches(does[!verb], words), nodes[own][!verb])
  # The table a step makes, or the one that what it makes ends up in.
  table <- ifelse(named, title, substring(title, nchar(op) + 4L))
  one <- match(op, names(.pl_one_verb))
  op[!is.na(one)] <- .pl_one_verb[one[!is.na(one)]]
  list(
    id = id, op = op, call = text(function(n) n$call),
    title = title, named = named, file = file, does = does, table = table,
    reads = nzchar(file) & text(function(n) n$class) == "read",
    # The step that made the table it is given.
    up = match(text(function(n) if (length(n$parents)) n$parents[[1L]]), id)
  )
}

# The file the data of each step comes from, by its first line of descent, and
# "" for a step that goes back to none. A step comes after the ones it was made
# from, so one pass is enough.
.pl_origins <- function(nodes, files) {
  text <- function(f) vapply(nodes, function(n) f(n) %||% NA_character_, character(1L))
  out <- unname(files[match(text(function(n) n$file), names(files))])
  up <- match(text(function(n) if (length(n$parents)) n$parents[[1L]]), text(function(n) n$id))
  for (i in which(is.na(out) & !is.na(up))) out[[i]] <- out[[up[[i]]]]
  out[is.na(out)] <- ""
  out
}

.pl_flag_cols <- function(f) paste(sort(unlist(f$columns)), collapse = ",")

# The steps at which a run had each of the problems `flags` are about, for
# .pl_ask() to look up: where it raised the finding, where it met the problem
# again further down, and, further up, where it did not examine the column but
# has the same values in it. Kept with and without the columns, each with the
# columns of the finding.
.pl_found <- function(side, flags) {
  found <- unlist(lapply(unname(flags), function(f) {
    at <- unlist(c(f$node, f$also_at))
    keys <- if (length(at)) c(.pl_env_key(at, f$code), .pl_env_key(at, f$code, .pl_flag_cols(f)))
    id <- f$node
    cols <- unlist(f$columns)
    while (.pl_about_column(f) && .pl_keeps(side$x, id, f$columns) &&
           length(up <- .pl_unseen_above(side, f, id))) {
      id <- names(up)[[1L]]
      f$columns <- up[[1L]]
      keys <- c(keys, .pl_env_key(id, f$code, f$columns))
    }
    stats::setNames(rep(list(cols), length(keys)), keys)
  }), recursive = FALSE)
  list2env(as.list(found[!duplicated(names(found))]), hash = TRUE, parent = emptyenv())
}

# The columns that the check which raises finding `f` left out at step `id` of a
# run: none when it was made in full, and NA when it was not made, or not in a
# way that says which. Without a step it is asked of the run as a whole.
.pl_left_out <- function(side, f, id = NA_character_) {
  # What is said of the files of a run rests on the paths of all of them.
  if (f$code %in% side$paths) return(NA_character_)
  records <- c(if (length(id) && !is.na(id)) side$left[[id]], side$lost)
  unlist(lapply(Filter(function(u) .pl_covers(u, f), records), function(u) {
    if (identical(u$kind, "changes")) u$columns else NA_character_
  }))
}

# TRUE for a finding about the values in one column.
.pl_about_column <- function(f) {
  identical(.pl_basis(f), "column") && length(f$node) > 0L && length(f$columns) == 1L
}

# The tables step `id` was made from in which the column of finding `f` was not
# examined, each with what the column is called there. A problem in a column is
# raised where the column was first examined, so it may have come with these.
.pl_unseen_above <- function(side, f, id) {
  up <- unique(.pl_inputs(side$x, id))
  called <- vapply(up, .pl_called_above, character(1L), x = side$x, id = id, col = f$columns)
  unseen <- vapply(seq_along(up), function(i) {
    f$columns <- called[[i]]
    any(vapply(side$left[[up[[i]]]], .pl_covers, logical(1L), f = f))
  }, logical(1L))
  stats::setNames(called, up)[unseen]
}

# What the table of step `up` calls the column that the table of step `id`,
# made from it, calls `col`: the very same vector, whatever its name, or else
# the column of that name. NA when it has neither.
.pl_called_above <- function(x, up, id, col) {
  above <- x$nodes[[up]]
  below <- x$nodes[[id]]
  called <- .pl_valid_text(above$col_names)
  same <- below$cols[match(col, .pl_valid_text(below$col_names))]
  k <- NA_integer_
  if (length(same) && !is.na(same)) {
    k <- match(same, above$cols)
    # Examined at this step, it has another profile than the one above.
    if (is.na(k)) k <- match(same, x$late[above$cols])
  }
  called[if (is.na(k)) match(col, called) else k]
}

# What a finding that was raised without having examined all it is about is
# called in a run that did: whether `.keep_all` was set, and whether the rows
# that were dropped differ from the ones that were kept, decide between two of
# them, and a column that changed its type may have lost values. Of rows that
# were sorted first neither is asked.
.pl_also_called <- function(f, node) {
  if (isTRUE(node$diag$sorted)) return(NULL)
  switch(f$code, distinct = "distinct_arbitrary", distinct_arbitrary = "distinct",
         type_changed = c("coercion_na", "factor_codes"))
}

# What a run says of the problem of finding `f`, a finding of the other run, at
# step `id` of its own: that it was `there`, that it was `clear`, that it was
# `unasked` (the check was not made), or that there is `no step` to ask, which
# is also said of a step whose table does not have the column. `left` is what
# the other run left out where it raised the finding (.pl_left_out()).
.pl_ask <- function(side, f, id, left = NULL) {
  if (is.na(id)) return("no step")
  if (identical(.pl_basis(f), "column") &&
      !all(unlist(f$columns) %in% .pl_valid_text(side$x$nodes[[id]]$col_names))) {
    return("no step")
  }
  unseen <- .pl_left_out(side, f, id)
  either <- c(unseen, left)
  if (length(either) && !anyNA(either)) {
    # The columns in which missing values appeared at a step: it is another
    # finding when they are not the same among those that both runs looked at.
    both <- function(cols) setdiff(unlist(cols), either)
    if (!setequal(both(side$found[[.pl_env_key(id, f$code)]]), both(f$columns))) return("clear")
    return(if (any(unlist(f$columns) %in% unseen)) "unasked" else "there")
  }
  codes <- c(f$code, if (length(left)) .pl_also_called(f, side$x$nodes[[id]]))
  # What a step did is one finding, and the columns are a detail of it: it is
  # the same finding when one of the runs could not say all of them.
  loose <- length(either) > 0L && !isTRUE(.pl_check_of[[f$code]] %in% .pl_by_column)
  keys <- if (loose) .pl_env_key(id, codes) else .pl_env_key(id, codes, .pl_flag_cols(f))
  if (any(vapply(keys, exists, logical(1L), envir = side$found, inherits = FALSE))) return("there")
  if (length(unseen)) "unasked" else "clear"
}

# TRUE when step `id` of a run left the table it was given all its rows, and
# its column `col` the values it had. A step that sorts, or finds no row to
# leave out, makes other vectors of the same values.
.pl_keeps <- function(x, id, col) {
  node <- x$nodes[[id]]
  if (!length(node$parents)) return(FALSE)
  above <- x$nodes[[node$parents[[1L]]]]
  if (!isTRUE(node$nrow == above$nrow)) return(FALSE)
  if (is.null(col) || isTRUE(node$class %in% c("arrange", "filter", "distinct"))) return(TRUE)
  if (grepl("^[\\w.]+\\[order\\(", .pl_valid_text(node$call %||% ""), perl = TRUE)) return(TRUE)
  same <- node$cols[match(col, .pl_valid_text(node$col_names))]
  isTRUE(same %in% c(above$cols, x$late[above$cols]))
}

# The arguments that say which part of a file to read.
.pl_part_args <- c("sheet", "range", "skip", "n_max", "nrows", "col_select", "select", "drop",
                   "col_positions", "widths")

# TRUE when two tables that were made from no other one came from the same
# place. That is the same part of one file, such as a sheet of a workbook,
# whatever it was read with. Of anything else the call has to be the same, and
# more than its verb on record, as it is not for `data.frame()`. A variable says
# nothing: it can hold one thing today and another tomorrow. NA when it cannot
# be told, because one of the runs did not read the path, or which part it was.
.pl_same_source <- function(a, b) {
  told <- function(step) {
    if (grepl("\\(\\)$", step$call)) return(NA_character_)
    expr <- tryCatch(str2lang(gsub("[[:alnum:]._]+:{2,3}", "", step$call)), error = function(e) NULL)
    if (is.call(expr) && step$reads && (!startsWith(step$file, "<") || step$file == "<unread>")) {
      args <- as.list(expr)[-1L]
      given <- names(args) %||% character(length(args))
      plain <- !nzchar(given)
      # The path is the first argument without a name, or has one.
      if (!any(c("file", "path", "input") %in% given)) plain[which(plain)[1L]] <- FALSE
      expr <- as.call(c(quote(read), args[plain | given %in% .pl_part_args]))
    }
    if (!is.call(expr) || length(setdiff(all.vars(expr), "<value>"))) return(NA_character_)
    paste(deparse(expr), collapse = "")
  }
  ours <- told(a)
  .pl_same_text(ours, told(b)) && .pl_one_file(a$file, b$file) && (!.pl_hides(ours) || NA)
}

# TRUE when step `id` of the run `one` did not, and the step of the run `two`
# that stands for it, which `map` gives, does something else. NA when it cannot
# be told whether it does.
#
# Of a table that goes by one name in both runs it is enough that it was read
# from the same file. One by another name can be another table: it has to come
# from the same place, or to be made of a table by a call of which more than the
# verb is on record. Of two that have no name it cannot be told when no more is.
.pl_parts <- function(one, two, map, id, col) {
  a <- lapply(one$steps, `[`, match(id, one$steps$id))
  b <- lapply(two$steps, `[`, match(map[id], two$steps$id))
  one_name <- if (any(nzchar(c(a$table, b$table)))) isTRUE(a$table == b$table) else NA
  alike <- if (is.na(b$id)) {
    FALSE
  } else if (is.na(a$up) && isFALSE(one_name)) {
    .pl_same_source(a, b)
  } else if (a$reads) {
    .pl_one_file(a$file, b$file)
  } else {
    told <- !grepl("^$|\\(\\)$|outside tracked functions$", a$call)
    a$op == b$op && ((.pl_same_text(a$call, b$call) && (one_name || told)) ||
                       (nzchar(a$does) && .pl_same_text(a$does, b$does)))
  }
  !alike && !.pl_keeps(one$x, id, col)
}

# TRUE when the table of step `id` of the run `one` goes by the same name in the
# run `two`.
.pl_same_name <- function(one, two, map, id) {
  name <- one$steps$table[match(id, one$steps$id)]
  nzchar(name) && identical(name, two$steps$table[match(map[id], two$steps$id)])
}

# TRUE when a step on the way to the table of step `id` parts the two runs,
# down from the last table that goes by the same name in both, and NA when one
# may. Kept for every step on the way (`apart`): the findings of a run lie on a
# few such ways.
.pl_went_apart <- function(one, two, map, id, col) {
  met <- character()
  parts <- logical()
  out <- FALSE
  while (!any(parts %in% TRUE) && !is.na(id) && !.pl_same_name(one, two, map, id)) {
    key <- .pl_env_key(id, col)
    if (!is.null(one$apart[[key]])) {
      out <- one$apart[[key]]
      break
    }
    met <- c(met, key)
    parts <- c(parts, .pl_parts(one, two, map, id, col))
    up <- .pl_inputs(one$x, id)
    if (!is.null(col)) {
      called <- vapply(up, .pl_called_above, character(1L), x = one$x, id = id, col = col)
      up <- up[!is.na(called)]
      col <- called[!is.na(called)][1L]
    }
    id <- c(up, NA_character_)[1L]
  }
  for (i in rev(seq_along(met))) {
    out <- out || parts[[i]]
    assign(met[[i]], out, envir = one$apart)
  }
  out
}

# TRUE when what the run `other` says at a step is an answer for step `id` of
# the run `mine`, which that one stands for: it speaks of the same table. NA
# when it cannot be told whether it does. `map` gives the step of `other` for
# each of `mine`, and `back` the other way round.
#
# A table is known by its name. One by another name is the same table when it
# came about in the same way: `east` and `west` can be made of one table by the
# same steps but for the first. That nothing was `found` in a table says
# nothing when this very step may have taken it out, and `mine` does something
# else there.
.pl_same_table <- function(mine, other, map, back, id, col, said) {
  to <- unname(map[id])
  if (.pl_same_name(mine, other, map, id)) {
    return(said != "clear" || !.pl_parts(other, mine, back, to, col))
  }
  same <- !.pl_went_apart(other, mine, back, to, col) &&
    !(said == "there" && .pl_went_apart(mine, other, map, id, col))
  # Where that cannot be told, one problem in two tables of the same title is
  # one, as it is for .pl_flag_key().
  title <- function(side, id) side$steps$title[match(id, side$steps$id)]
  if (is.na(same) && said == "there" && title(mine, id) == title(other, to)) TRUE else same
}

# What the other run says of `f`, a finding of the run `mine` at a step it does
# not have. The problem may have come in further up, at a step `mine` did not
# look at, so the other run is asked there (`ask`), up every way to the first
# step it can speak for. Where the ways lead to different answers, as from two
# tables that were stacked, it is not known which one the problem came by.
.pl_answer_above <- function(f, mine, ask) {
  if (!.pl_about_column(f)) return("clear")
  ends <- character()
  met <- character()
  todo <- list(list(id = f$node, col = f$columns, said = "clear"))
  while (length(todo)) {
    at <- todo[[1L]]
    todo <- todo[-1L]
    f$columns <- at$col
    up <- .pl_unseen_above(mine, f, at$id)
    if (!length(up)) ends <- c(ends, at$said)
    for (id in names(up)) {
      here <- ask(id, up[[id]])
      # What is not known at a step on the way is not known at the end of it.
      said <- if (here %in% c("there", "unasked")) here else at$said
      if (here %in% c("there", "clear")) {
        ends <- c(ends, said)
      } else if (!paste(id, said) %in% met) {
        met <- c(met, paste(id, said))
        todo[[length(todo) + 1L]] <- list(id = id, col = up[[id]], said = said)
      }
    }
  }
  if (length(unique(ends)) == 1L) ends[[1L]] else "unasked"
}

# What the run `other` says of `f`, a finding of the run `mine`: `there`,
# `clear` or `unasked`.
.pl_answer <- function(f, mine, other, map, back) {
  # Asks at the step that stands for step `id`, where the column goes by the
  # name `col`. What is said of another table is no answer.
  ask <- function(id, col = f$columns, left = NULL) {
    f$columns <- col
    said <- .pl_ask(other, f, if (length(id)) unname(map[id]) else NA_character_, left)
    if (identical(said, "no step")) return(said)
    same <- .pl_same_table(mine, other, map, back, id, if (.pl_about_column(f)) col, said)
    # Of a table that may be the same one, a problem it has and one that was not
    # looked for are no more than not known to be new, or gone.
    if (isTRUE(same)) said else if (is.na(same) && said != "clear") "unasked" else "no step"
  }
  left <- .pl_left_out(mine, f, f$node)
  said <- ask(f$node, left = left)
  if (identical(said, "no step")) {
    said <- .pl_answer_above(f, mine, ask)
    # A finding about the run as a whole, or about a table it did not follow,
    # or one in the data of a file whose read stopped there, or in a table that
    # may be there by another name.
    file <- if (length(f$node)) mine$steps$file[match(f$node, mine$steps$id)]
    if (identical(said, "clear") &&
        (length(.pl_left_out(other, f)) || .pl_not_followed(f, mine, other) ||
           .pl_cut_off(other, file) || .pl_by_another_name(f, mine, other, left))) {
      said <- "unasked"
    }
  }
  if (identical(said, "clear") && .pl_of_unfollowed(f, mine, other, map, back)) said <- "unasked"
  said
}

# TRUE when the table that finding `f` of the run `mine` is about may be one of
# those that the run `other` did not follow. It is none of them when that run has
# one by its name.
.pl_not_followed <- function(f, mine, other) {
  at <- match(f$node %||% NA_character_, mine$steps$id)
  other$adrift && !is.na(at) &&
    !(nzchar(mine$steps$table[[at]]) && mine$steps$title[[at]] %in% other$steps$title)
}

# TRUE when finding `f` of the run `mine` rests on what its table was made of,
# and one of the runs made it of a table that the other did not follow
# (.pl_followable()). In that one it comes from another table, or from nowhere.
# What is said of a table that enters the pipeline is then said of it in that
# run alone, and what is said of a table next to the one it was made of is not
# said in both, or not of the same two.
.pl_of_unfollowed <- function(f, mine, other, map, back) {
  if (!f$code %in% c(.pl_from_input, .pl_of_entry)) return(FALSE)
  id <- f$node %||% NA_character_
  to <- unname(map[id])
  up <- function(side, id) side$steps$id[side$steps$up[match(id, side$steps$id)]]
  # The tables among what a step was given may not have been told at all.
  untold <- function(side, id) !is.na(id) && .pl_all_unsaid(side$x$nodes[[id]])
  lost <- function(one, two, map, id, to) {
    from <- up(one, id)
    two$adrift && !is.na(from) &&
      (is.na(map[from]) || (untold(two, to) && !identical(unname(map[from]), up(two, to))))
  }
  lost(mine, other, map, id, to) || lost(other, mine, back, to, id)
}

# TRUE when finding `f` of the run `mine` may be about a table that the run
# `other` has by another name, and has the problem in, or did not look at.
#
# A table goes by its name. One whose name the other run does not have can be
# any of those whose names this run does not have, and the file it comes from
# says which. When the path of one of the two was not read, that is not known.
.pl_by_another_name <- function(f, mine, other, left) {
  a <- lapply(mine$steps, `[`, match(f$node %||% NA, mine$steps$id))
  b <- other$steps
  if (is.na(a$id) || !nzchar(a$file) || (nzchar(a$table) && a$table %in% b$table)) return(FALSE)
  may <- nzchar(b$file) & (a$file == "<unread>" | b$file == "<unread>") &
    !(nzchar(b$table) & b$table %in% mine$steps$table) &
    (b$op == a$op | (b$reads & a$reads))
  any(vapply(b$id[may], function(id) .pl_ask(other, f, id, left), character(1L)) %in%
        c("there", "unasked"))
}

# TRUE when the read of `file`, or of one that may be it, stopped in a run.
.pl_cut_off <- function(side, file) {
  length(file) > 0L && !is.na(file) && nzchar(file) &&
    !all(vapply(side$cut_off, .pl_one_file, logical(1L), file) %in% FALSE)
}

# For each step of the two runs, the file its data comes from when it is a step
# of a loop over files, and "" when it is not. In such a loop one name stands
# for another table in every turn, and does not say which of them a finding is
# about. When the path of one of them was not read, in either run, the turns are
# told apart by their order.
.pl_turns <- function(now, then) {
  sides <- list(now = now$steps, then = then$steps)
  does <- lapply(sides, function(at) paste(at$op, at$call, sep = "\r"))
  unread <- unlist(Map(function(at, what) what[at$file == "<unread>"], sides, does))
  sides <- Map(function(at, what) {
    turn <- stats::ave(seq_along(what), what, FUN = seq_along)
    at$file <- ifelse(what %in% unread, paste("<unread>", turn), at$file)
    at
  }, sides, does)
  # What is done more than once in one run, to the data of more than one file.
  looped <- unlist(Map(function(at, what) {
    what[duplicated(what) & !duplicated(paste(what, at$file, sep = "\r"))]
  }, sides, does))
  Map(function(at, what) {
    stats::setNames(ifelse(what %in% looped, at$file, ""), at$id)
  }, sides, does)
}

# Two findings with the same key are one finding: the same code, table name and
# columns, and in a loop over files the same file.
.pl_flag_key <- function(f, turns) {
  turn <- if (is.null(f$node) || is.na(turns[f$node])) "" else turns[[f$node]]
  paste(f$code, .pl_unversioned(f$table), .pl_flag_cols(f), turn, sep = "|")
}

# The findings of an earlier run. An audit saved by an earlier version does not
# say of a problem in a column where it was met again. The rules read nothing
# but what an audit has on record, so they are asked once more, and what they
# say of such a finding goes with it.
.pl_old_flags <- function(x) {
  flags <- Filter(function(f) !identical(f$area, "drift"), x$flags)
  silent <- vapply(flags, function(f) {
    identical(.pl_basis(f), "column") && is.null(f$also_at)
  }, logical(1L))
  if (!any(silent)) return(flags)
  x$drift <- NULL
  again <- tryCatch(.pl_flags(x), error = function(e) list())
  key <- function(fs) {
    vapply(fs, function(f) paste(f$node, f$code, .pl_flag_cols(f), sep = "\r"), character(1L))
  }
  at <- match(key(flags), key(again))
  for (i in which(silent & !is.na(at))) flags[[i]]$also_at <- again[[at[[i]]]]$also_at
  flags
}

# Which findings are new since the earlier run, and which are gone.
.pl_mark_new <- function(x, baseline) {
  flags <- x$flags
  mine <- vapply(flags, function(f) !identical(f$area, "drift"), logical(1L))
  old <- .pl_old_flags(baseline)
  files <- .pl_called_files(x, baseline)
  now <- .pl_side(x, flags[mine], files$now)
  then <- .pl_side(baseline, old, files$then)
  turns <- .pl_turns(now, then)
  keys <- vapply(flags[mine], .pl_flag_key, character(1L), turns = turns$now)
  old_keys <- vapply(old, .pl_flag_key, character(1L), turns = turns$then)
  there <- .pl_line_up(now, then)
  here <- stats::setNames(names(there), there)[!is.na(there)]

  for (i in seq_along(flags)) {
    f <- flags[[i]]
    flags[[i]]$new <- FALSE
    if (!mine[[i]] || .pl_flag_key(f, turns$now) %in% old_keys) next
    said <- .pl_answer(f, now, then, there, here)
    if (identical(said, "unasked")) flags[[i]]$not_checked_before <- TRUE
    flags[[i]]$new <- identical(said, "clear")
  }

  gone <- Filter(function(g) !identical(g$severity, "info"), old[!old_keys %in% keys])
  said <- vapply(gone, .pl_answer, character(1L),
                 mine = then, other = now, map = here, back = there)
  brief <- function(fs) lapply(fs, function(f) f[c("severity", "title", "where", "table")])
  list(flags = flags, resolved = brief(gone[said == "clear"]),
       unconfirmed = brief(gone[said == "unasked"]))
}
