# Pipeline audit: what changed since an earlier run.
#
# A refreshed input is the most common source of surprises, and the hardest
# to see from inside one run. Given the audit of an earlier run, each named
# table is compared with the table of the same name there: its schema, its
# size, its categories and its missing values.
#
# Tables are matched by name at two points, when the name is first bound and
# when it is last bound, so adding a verb in the middle of a script does not
# shift every later comparison. Where a run stopped before the last one, they
# are matched at the last one that both runs have. A change is reported where
# it first appears and not again at every table downstream of it.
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

# The nodes bound to each table name, in execution order.
.pl_named_states <- function(x) {
  out <- list()
  for (node in x$nodes) {
    if (is.null(node$name) || !is.null(node$nested_in)) next
    out[[node$name]] <- c(out[[node$name]], node$id)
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
  # Nor is one that a run did not get to.
  sides <- if (.pl_fell_short(x) || .pl_fell_short(baseline)) .pl_sides(x, baseline)
  off <- list(now = .pl_out_of_reach(sides$now, sides$then),
              then = .pl_out_of_reach(sides$then, sides$now))
  why_off <- function(now, then = NULL) {
    c(if (any(now %in% off$now)) "the earlier run did not get there",
      if (any(then %in% off$then)) "this run did not get there")
  }
  tables <- list()
  for (name in names(now)) {
    if (is.null(then[[name]])) {
      tables[[length(tables) + 1L]] <- if (adrift_then) {
        list(name = name, status = "unexamined", why = paste("in the earlier run:", not_all))
      } else if (length(why <- why_off(now[[name]]))) {
        list(name = name, status = "unexamined", why = why)
      } else {
        list(name = name, status = "new")
      }
      next
    }
    # The first and the last table of that name. Where a run stopped before the
    # last one, the last that both runs have is compared too.
    a <- now[[name]]
    b <- then[[name]]
    points <- list(first = c(a[[1L]], b[[1L]]), last = c(a[[length(a)]], b[[length(b)]]))
    if (length(why_off(points$last[[1L]], points$last[[2L]]))) {
      to <- unname(sides$now$map[a])
      met <- utils::tail(which(to %in% b), 1L)
      points <- list(first = points$first, reached = c(a[met], to[met]), last = points$last)
    }
    points <- points[lengths(points) > 0L & !duplicated(points, fromLast = TRUE)]
    for (point in names(points)) {
      ids <- points[[point]]
      if (length(points) == 1L) point <- "only"
      why <- why_off(ids[[1L]], ids[[2L]])
      if (length(why)) {
        tables[[length(tables) + 1L]] <- list(name = name, point = point, status = "unexamined",
                                              why = why[[1L]])
        next
      }
      new <- x$nodes[[ids[[1L]]]]
      old <- baseline$nodes[[ids[[2L]]]]
      cmp <- .pl_compare_states(x, baseline, new, old)
      cmp$name <- name
      cmp$point <- point
      cmp$node <- new$id
      tables[[length(tables) + 1L]] <- cmp
      .pl_drift_flags(new, cmp, add, first_time)
    }
  }
  # A name that now holds a table of which nothing could be read is not the
  # name of a table that is gone: the table is there, and was not compared.
  away <- unlist(lapply(x$unreadable, function(e) e$name))
  gone <- character()
  for (name in setdiff(names(then), names(now))) {
    tables[[length(tables) + 1L]] <- if (name %in% away) {
      list(name = name, status = "unexamined",
           why = "in this run its names or other attributes were not in memory when the audit looked")
    } else if (adrift_now) {
      list(name = name, status = "unexamined", why = paste("in this run:", not_all))
    } else if (length(why <- why_off(NULL, then[[name]]))) {
      list(name = name, status = "unexamined", why = why)
    } else {
      gone <- c(gone, name)
      list(name = name, status = "gone")
    }
  }

  list(
    against = sprintf("%s (%s)", baseline$name, format(baseline$created, "%Y-%m-%d %H:%M")),
    remarks = .pl_remarks(x, baseline),
    tables = tables,
    gone = gone,
    flags = flags
  )
}

# What the report says about the comparison: how far to trust it when a run
# stopped, or went on without the rest of a script, and what it takes for a
# change to be listed.
.pl_remarks <- function(x, baseline) {
  short <- c(.pl_fell_short(x), .pl_fell_short(baseline))
  values <- isTRUE(x$values) && isTRUE(baseline$values)
  c(
    if (any(short)) sprintf(
      "%s through all of its code, so what is listed as new, gone or changed may only be something %s did not get to.",
      if (all(short)) "Neither run got" else if (short[[1L]]) "This run did not get" else
        "The earlier run did not get",
      if (all(short)) "one of them" else "it"
    ),
    if (values) {
      "Categories are compared in text and factor columns with up to 30 different values in both runs (by default)."
    } else {
      "Categories and means are not compared, because one of the runs recorded no values."
    },
    paste0("A change in missing values is listed from 5 percentage points",
           if (values) ", and one in the mean of a column from 25%", ".")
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
  n_sets <- 0L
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
      n_sets <- n_sets + 1L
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
    # From 10% to 15% is less than 0.05 by a rounding error.
    if (isTRUE(abs(share_b - share_a) >= 0.05 - 1e-9)) {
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
    # The columns the two runs share, those of them that were not compared,
    # each with why, and in how many the categories were.
    n_common = length(common), unchecked = unchecked, n_sets = n_sets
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
# other run looked, and found nothing, at every table it may be about. An audit
# raises a problem at the first table it examines that has it, so the problem may
# have come in there, or at any table further up that was not examined. The other
# run is asked about each of these, and what it says decides:
#
#   it had the problem there       the finding is neither new nor gone
#   it did not look, or stopped    it was not checked before, or could not be
#   before it got there            looked for now
#   it looked, and found nothing   it is new, or gone, if that is said of all
#   it has no such step, or made   that says nothing: it is new, or gone, if
#   another table there            nothing else is said of the others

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
# script leaves the others where they were. The table and the file say more of
# a step than its call does: `arrange(t2, id)` can be done to one table today,
# and was done to another before.
#
# A call can hold a value that is not shown (.pl_placeholder()), where that of
# the other run shows one. The two are taken for the same after the ones that
# are the same as they stand. A read whose path was not read in one of the runs
# is known by the table it makes, after the ones whose file both runs know.
#
# `map` is what is known already, where one of the runs stopped: a step that the
# other run did not get to stands for no other one (.pl_sides()).
.pl_line_up <- function(now, then, map = NULL) {
  a <- now$steps
  b <- then$steps
  to <- rep(NA_integer_, length(a$id))
  shut <- integer()
  if (!is.null(map)) {
    to <- match(map, b$id)
    # A number that none of them has: paired, with nothing.
    to[is.na(to) & a$stmt %in% now$missed] <- length(b$id) + 1L
    shut <- which(b$stmt %in% then$missed)
  }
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
    free <- setdiff(which(rep_len(into, length(b$id))), c(to, shut))
    if (length(left) && length(free)) to[left] <<- free[match(kth(a, left), kth(b, free))]
  }
  # Pairs the steps that do the same to a table that was paired. A step comes
  # after the one that made its table, so one pass follows it all the way.
  done <- paste(b$up, b$op, b$does, sep = "\r")
  follow <- function() {
    for (i in which(is.na(to) & !is.na(a$up))) {
      if (is.na(to[[a$up[[i]]]])) next
      same <- which(done == paste(to[[a$up[[i]]]], a$op[[i]], a$does[[i]], sep = "\r"))
      to[[i]] <<- setdiff(same, c(to, shut))[1L]
    }
  }
  # Two paths that were not read are not known to be of one file.
  by_call <- function(file = NULL) {
    known <- function(side) is.null(file) | side$file != "<unread>"
    pair(c("title", "op", "call", file))
    pair(c("op", "call", file), from = !a$named & known(a))
    pair(c("op", "call", file), into = !b$named & known(b))
  }
  by_call("file")
  if (any(.pl_hides(c(a$call, b$call)))) {
    for (what in c("call", "does")) {
      text <- .pl_as_shown(a[[what]], b[[what]])
      a[[what]] <- text$a
      b[[what]] <- text$b
    }
    done <- paste(b$up, b$op, b$does, sep = "\r")
    by_call("file")
  }
  follow()
  then_on <- function(...) {
    pair(...)
    follow()
  }
  reads <- function(by, from = TRUE, into = TRUE) {
    then_on(by, from = a$reads & from, into = b$reads & into)
  }
  then_on(c("title", "op", "does", "file"), needs = "does")
  reads(c("table", "file"))
  then_on(c("title", "op", "file"))
  for (by in list(c("op", "call", "file"), "file")) {
    reads(by, !startsWith(a$file, "<"), !startsWith(b$file, "<"))
  }
  for (by in list(c("table", "op", "call"), "table")) {
    reads(by, nzchar(a$table) & a$open)
    reads(by, into = nzchar(b$table) & b$open)
  }
  by_call()
  follow()
  reads(c("op", "call", "file"))
  reads("file")
  then_on(c("does", "file"), needs = "does")
  then_on(c("title", "op"))
  then_on(c("op", "file"), needs = "file")
  # The table itself comes before the steps of its making.
  then_on(c("title", "file"), needs = "file")
  then_on(c("table", "file"), needs = "file")
  then_on("title")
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

# The texts of the calls of two runs, those that differ in no more than values
# which one of the runs does not show without their values.
.pl_as_shown <- function(a, b) {
  text <- c(a, b)
  if (any(.pl_hides(text))) {
    shape <- .pl_shape(text)
    open <- shape %in% shape[.pl_hides(text)]
    text[open] <- shape[open]
  }
  list(a = utils::head(text, length(a)), b = utils::tail(text, length(b)))
}

# TRUE when two calls are the same by their text. NA when that cannot be told,
# because one of them holds a value that is not shown and they differ in no more
# than the values, or in a part that was cut off. Where a value was not read
# (`unread`), nor is it known of two that do not differ.
.pl_same_text <- function(a, b, unread = FALSE) {
  if (is.na(a) || is.na(b)) return(FALSE)
  if (a == b) return(!(unread && (.pl_hides(a) || endsWith(a, "\u2026"))) || NA)
  if (!any(.pl_hides(c(a, b)))) return(FALSE)
  if (.pl_shape(a) == .pl_shape(b) || any(endsWith(c(a, b), "\u2026"))) NA else FALSE
}

# TRUE when neither of two runs left anything unexamined.
.pl_in_full <- function(a, b) !length(a$unchecked) && !length(b$unchecked)

# What the files of two runs are called when the two are compared: a file that
# both of them have has one name in both. It is the file in the same place, or
# else in the same place as seen from where the run began, for a project can be
# moved, or else the one the script gives by the same path. A temporary file is
# known by its path from the session's own directory for them.
#
# A name in angle brackets does not say which file it is: that of a temporary
# file that R made up a name for, of a connection, or of data in the script itself.
# One whose path was not read is `<unread>`, and can be any of these, or a file that
# has a name (.pl_one_file()).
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
    # An older audit does not say where the run began, but a relative path is one from there.
    if (!length(x$dir)) temp <- temp[grepl("^(/|~|[A-Za-z]:)", called[temp])]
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

# TRUE for files that are the same by what they are called (.pl_called_files()), and NA when that
# cannot be told, as the path of one of them was not read. `a` or `b` can be several. A table that
# comes from no file is called "" here.
.pl_one_file <- function(a, b) {
  same <- a == b
  same[a == "<unread>" | b == "<unread>"] <- NA
  same[xor(a == "", b == "")] <- FALSE
  same
}

# The size and the time of the file that step `id` of a run has read, as they were then. A file can
# be replaced while a script runs, and a run that has them on record for the file alone, as earlier
# versions did, knows them of the last time only. NA when they are not known.
.pl_file_state <- function(x, id) {
  node <- x$nodes[[id]]
  file <- x$files[[node$file %||% ""]]
  if (is.null(file) || anyNA(c(file$size, file$mtime))) return(NA_character_)
  if (!is.null(node$file_state)) return(node$file_state)
  if (length(c(file$read_by, file$written_by)) > 1L) return(NA_character_)
  paste(file$size, file$mtime)
}

# The two sides, with `open` TRUE for the steps that go back to a file of which it is not known
# whether the other run has read it, or not as often as this one.
.pl_open_files <- function(now, then) {
  sides <- list(now = now, then = then)
  read <- lapply(sides, function(side) side$steps$file[side$steps$reads])
  Map(function(side, mine, other) {
    open <- Filter(function(file) {
      again <- if (file == "<unread>") 0L else sum(other == file)
      again < sum(mine == file) && anyNA(.pl_one_file(file, unique(other)))
    }, unique(mine))
    side$steps$open <- side$steps$file %in% open
    side
  }, sides, read, rev(read))
}

# A run as it is asked about findings: its steps, the checks that were not made
# at each of them (`left`) or at none in particular (`lost`), the files that it
# began to read and has no table of (`cut_off`), and where it had a problem
# (`found`). `files` says what its files are called, and `told_by` what tells the turns of its
# loops apart (.pl_told_by()).
.pl_side <- function(x, flags, files, told_by) {
  # An audit saved before there were such records examined everything.
  x$unchecked <- x$unchecked %||% list()
  code <- .pl_lazily_or_not(.pl_valid_text(vapply(unname(x$statements), function(st) {
    paste(st$code, collapse = "\n")
  }, character(1L))))
  x$children <- .pl_children(x)
  x$via_file <- .pl_via_file(x)
  x$lineage <- .pl_lineage()
  # The columns are looked up for every finding that is asked about: by their names, as
  # findings have them, and by their profiles. One that was examined further down has
  # another profile there (`late`), and had one or more before (`early`). The call of a
  # step is parsed once (`parsed`).
  x$nodes <- lapply(x$nodes, function(node) {
    if (length(node$col_names)) node$col_names <- .pl_valid_text(node$col_names)
    node$parsed <- new.env(hash = FALSE, parent = emptyenv())
    node
  })
  x$early <- list2env(if (length(x$late)) split(names(x$late), unname(x$late)) else list())
  x$late <- list2env(as.list(x$late %||% character()))
  x$nested <- names(x$columns)[vapply(x$columns, function(p) {
    identical(.subset2(p, "kind"), "nested")
  }, logical(1L))]
  x$columns <- .pl_keyed(x$columns)
  # What is known of the rules by which its steps left out rows (pipeline-rules.R).
  x$rules <- new.env(hash = TRUE, parent = emptyenv())
  assign("code", code, envir = x$rules)
  at <- vapply(x$unchecked, function(u) u$node %||% "", character(1L))
  side <- list(
    x = x, steps = .pl_steps(x, files, told_by),
    left = split(x$unchecked[nzchar(at)], at[nzchar(at)]),
    lost = x$unchecked[!nzchar(at)],
    # The findings about the files of the run that were not looked for in all of
    # them, a path of one of them not having been read.
    paths = unlist(lapply(x$unchecked, `[[`, "paths")),
    # What the files are called, by the names that the script and the findings give them, the
    # ones that were written, and those that had been read before that.
    files = stats::setNames(files[names(x$files)],
                            vapply(x$files, function(f) f$display %||% "", character(1L))),
    written = files[unlist(lapply(x$io, function(io) if (io$type == "write") io$file))],
    overwritten = files[unlist(lapply(x$io, function(io) if (isTRUE(io$overwrote_input)) io$file))],
    adrift = .pl_adrift(x), apart = new.env(hash = TRUE, parent = emptyenv()),
    # The statements that say what the functions of the scripts do.
    code = code, defines = grep("\\bfunction\\b|\\\\\\(", code, value = TRUE, perl = TRUE),
    said = new.env(hash = TRUE, parent = emptyenv()),
    unseen = new.env(hash = TRUE, parent = emptyenv()),
    clear = list(below = new.env(hash = TRUE, parent = emptyenv()),
                 above = new.env(hash = TRUE, parent = emptyenv())),
    may_be_of = new.env(hash = TRUE, parent = emptyenv()),
    kinds = new.env(hash = TRUE, parent = emptyenv()),
    # The statements that its findings are about.
    about = unlist(lapply(flags, `[[`, "stmt"))
  )
  stopped <- files[!nzchar(names(files))]
  side$cut_off <- stopped[startsWith(stopped, "<") | !stopped %in% side$steps$file]
  side$found <- .pl_found(flags)
  side$known <- .pl_as_in_full(side, flags)
  side
}

# The tables further up that step `id` of a run may have taken values from though
# it was not made from them, such as `a` in `mutate(b, v = a$v[id])`, or in a loop
# that adds rows of `a` to `b`: the ones that are named in its call, next to the
# tables it was given, or in its statement when no more than its verb is on record.
# What the script gave a name and is no table, such as a function, may rest on the
# tables that are named there. When everything is examined, a problem in one of
# them is raised there, and not once more for this step.
.pl_may_be_of <- function(side, id) {
  if (!is.null(side$may_be_of[[id]])) return(side$may_be_of[[id]])
  x <- side$x
  node <- x$nodes[[id]]
  call <- if (.pl_tells(.pl_valid_text(node$call %||% ""))) .pl_call_of(node)
  if (is.null(call)) {
    named <- .pl_names_in(x$statements[[node$stmt %||% ""]]$code)
  } else {
    # All that a bind is given are tables. Another step is given one, and then what
    # to do with it.
    args <- as.list(call)[-1L]
    if (!identical(node$class, "bind")) args <- args[-1L]
    named <- unique(all.names(as.call(c(call[[1L]], args))))
  }
  if (is.null(side$may_be_of$assigned)) {
    assign("assigned", .pl_assigned(side$code), envir = side$may_be_of)
  }
  repeat {
    values <- side$may_be_of$assigned[setdiff(named, side$steps$title)]
    if (!length(more <- setdiff(unlist(values), named))) break
    named <- c(named, more)
  }
  up <- .pl_upstream(x, id)
  up <- up[order(match(up, names(x$nodes)), decreasing = TRUE)]
  name <- vapply(x$nodes[up], function(n) n$name %||% "", character(1L))
  last <- nzchar(name) & name %in% named & !duplicated(name)
  out <- setdiff(up[last][order(match(name[last], named))], .pl_inputs(x, id))
  assign(id, out, envir = side$may_be_of)
  out
}

# The names in a text of code.
.pl_names_in <- function(text) {
  text <- .pl_valid_text(text)
  unique(all.names(tryCatch(parse(text = text, keep.source = FALSE), error = function(e) NULL)))
}

# For each name that a statement (`code`) assigns to, the names in all of these.
.pl_assigned <- function(code) {
  to <- gregexpr("(*UCP)[\\w.]+(?=`?\\s*<<?-)|^\\s*[\\w.]+(?=\\s*=)", code, perl = TRUE)
  to <- lapply(regmatches(code, to), trimws)
  from <- rep(lapply(code, .pl_names_in), lengths(to))
  lapply(split(from, unlist(to)), function(names) unique(unlist(names)))
}

# A text of code without what says whether a file is read lazily. That is no part of
# what a step does, and the first thing to be changed when an audit could not examine
# a table. In the call of a step that reads no file itself (`nested`) it is only what a
# reader is told there: a column can be called `lazy` as well.
.pl_lazily_or_not <- function(code, nested = FALSE) {
  if (nested) {
    of <- grep("\\b(lazy|altrep)\\s*=", code)
    at <- gregexpr(.pl_read_call, code[of], perl = TRUE)
    regmatches(code[of], at) <- lapply(regmatches(code[of], at), .pl_lazily_or_not)
    return(code)
  }
  gsub(",\\s*(lazy|altrep)\\s*=\\s*[\\w.]+(?=\\s*[,)])", "", code, perl = TRUE)
}

# The call of a function that can read a file lazily, up to the bracket that closes it.
.pl_read_call <- paste0(
  "\\b(?:read_\\w+|vroom)\\s*(\\((?:[^()\"'`]++|\"(?:[^\"\\\\]|\\\\.)*+\"|",
  "'(?:[^'\\\\]|\\\\.)*+'|`[^`]*+`|(?1))*+\\))"
)

# Verbs that are one and the same: dplyr's words for two of base R's, and what
# the audit calls a step of base R that puts a table in the place of another.
.pl_one_verb <- c(transform = "mutate", subset = "filter", modify = "untracked")

# What the steps of a run are known by in another (.pl_line_up()).
.pl_steps <- function(x, files, told_by) {
  nodes <- unname(x$nodes)
  own <- vapply(nodes, function(n) is.null(n$nested_in), logical(1L))
  text <- function(f) {
    .pl_valid_text(vapply(nodes[own], function(n) f(n) %||% "", character(1L)))
  }
  class <- text(function(n) n$class)
  told <- function(f) {
    said <- text(f)
    reads <- class == "read"
    said[reads] <- .pl_lazily_or_not(said[reads])
    said[!reads] <- .pl_lazily_or_not(said[!reads], nested = TRUE)
    said
  }
  op <- text(function(n) n$op)
  from <- lapply(.pl_origins(nodes, files, told_by), `[`, own)
  file <- from$file
  title <- .pl_unversioned(text(function(n) .pl_node_title(x, n$id)))
  named <- vapply(nodes[own], function(n) !is.null(n$name), logical(1L))
  # What the verb of a step is told to do, whatever the table it is given is
  # called. Some calls are recorded by their verb alone, or not at all.
  does <- told(function(n) n$label)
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
  table <- replace(substring(title, nchar(op) + 4L), named, title[named])
  one <- match(op, names(.pl_one_verb))
  op[!is.na(one)] <- .pl_one_verb[one[!is.na(one)]]
  call <- told(function(n) n$call)
  reads <- nzchar(file) & class == "read"
  # The step that made the table it is done to.
  up <- match(from$up, id)
  known <- !startsWith(file, "<") | file == "<unread>"
  # What is read in a loop is there many times over.
  what <- paste(call, reads, known, sep = "\r")
  first <- which(is.na(up) & !duplicated(what))
  source <- as.character(unlist(Map(.pl_source_of, call[first], reads[first], known[first])))
  source <- replace(source[match(what, what[first])], !is.na(up), NA_character_)
  # The first table on the line of descent of each, or the file that was read.
  root <- seq_along(id)
  for (i in which(!is.na(up) & !reads)) root[[i]] <- root[[up[[i]]]]
  again <- replace(paste(up, op, call, sep = "\r"), is.na(up), NA)
  stmt <- text(function(n) n$stmt)
  code <- .pl_lazily_or_not(text(function(n) {
    paste(x$statements[[n$stmt %||% ""]]$code, collapse = "\n")
  }))
  # A call with a value in it that was not read.
  hides <- vapply(nodes[own], function(n) {
    isTRUE(n$unread_call) || isTRUE(x$statements[[n$stmt %||% ""]]$unread_call)
  }, logical(1L))
  list(id = id, op = op, call = call, title = title, named = named, file = file, does = does,
       table = table, reads = reads, up = up, source = source, root = root, stmt = stmt, code = code,
       in_turns = .pl_in_turns(again, stmt, named, table), hides = hides,
       place = character(length(id)), shape = character(length(id)),
       lost = vapply(nodes[own], .pl_all_unsaid, logical(1L)))
}

# TRUE for the steps that do the same (`what`) and are not told apart by the
# tables they lead to: two of them lead to one, or to none, or two are done by
# one statement and not both have a name, as in a loop. In a function that is
# called for each table they are told apart.
.pl_in_turns <- function(what, stmt, named, table) {
  same <- function(by) {
    key <- paste(what, by, sep = "\r")
    key %in% key[duplicated(key)]
  }
  !is.na(what) & what %in% what[same(table) | (!named & same(stmt))]
}

# The table that each step is done to (`up`), and the file that the data of the step comes
# from (`file`, "" for none). The table is the first one it was given, unless another one
# tells the turns of a loop apart (`told_by`). A step comes after the ones it was made from,
# so one pass is enough.
.pl_origins <- function(nodes, files, told_by) {
  text <- function(f) vapply(nodes, function(n) f(n) %||% NA_character_, character(1L))
  id <- text(function(n) n$id)
  file <- unname(files[match(text(function(n) n$file), names(files))])
  place <- told_by[id]
  place[is.na(place)] <- 1L
  up <- match(mapply(function(n, k) {
    if (length(n$parents)) n$parents[[min(k, length(n$parents))]] else NA_character_
  }, nodes, place), id)
  for (i in which(is.na(file) & !is.na(up))) file[[i]] <- file[[up[[i]]]]
  list(up = id[up], file = replace(file, is.na(file), ""))
}

# Which of the tables that it is given tells the turns of a step apart that two runs do many
# times over: the place, for each step that is given several, of the one that goes back to the
# most different files, and of the first of those. In `left_join(lookup, d)` that is `d`,
# whether `lookup` was made once or is read again in every turn. Both runs go by the same place,
# so that a loop with a single turn in one of them has it from the other.
.pl_told_by <- function(now, then) {
  sides <- lapply(list(now = now, then = then), function(x) {
    nodes <- unname(x$nodes)
    given <- lapply(nodes, function(n) unlist(n$parents))
    several <- lengths(given) > 1L
    text <- function(f, of) vapply(nodes[of], function(n) f(n) %||% "", character(1L))
    what <- .pl_lazily_or_not(.pl_valid_text(text(function(n) n$call, several)), nested = TRUE)
    what <- paste(text(function(n) n$op, several), what, sep = "\r")
    id <- text(function(n) n$id, TRUE)
    side <- list(id = id[several], what = what)
    if (!anyDuplicated(what)) return(side)
    # The files that each table goes back to.
    at <- match(unlist(given), id)
    at <- split(at, factor(rep(seq_along(given), lengths(given)), seq_along(given)))
    from <- vector("list", length(nodes))
    for (i in seq_along(nodes)) from[i] <- list(unique(c(nodes[[i]]$file, unlist(from[at[[i]]]))))
    from <- vapply(from, function(files) paste(sort(files), collapse = "\r"), character(1L))
    n <- lengths(given[several])
    turns <- unique(data.frame(what = rep(what, n), place = sequence(n),
                               files = from[unlist(at[several])]))
    key <- paste(turns$place, turns$what)
    side$n <- cbind(turns[!duplicated(key), ], n = tabulate(match(key, unique(key))))
    side
  })
  most <- rbind(sides$now$n, sides$then$n)
  if (is.null(most)) return(list(now = integer(), then = integer()))
  most <- most[order(-most$n, most$place), ]
  lapply(sides, function(side) {
    stats::setNames(most$place[match(side$what, most$what)], side$id)
  })
}

.pl_flag_cols <- function(f) paste(sort(unlist(f$columns)), collapse = ",")

# The steps at which a run had each of the problems `flags` are about, for
# .pl_ask() to look up: where it raised the finding, and where it met the problem
# again further down. Kept without the columns, with what these are, and with
# them, with the step that raised it.
.pl_found <- function(flags) {
  found <- unlist(lapply(unname(flags), function(f) {
    at <- unlist(c(f$node, f$also_at))
    if (!length(at)) return(list())
    c(stats::setNames(rep(list(unlist(f$columns)), length(at)), .pl_env_key(at, f$code)),
      stats::setNames(rep(list(f$node), length(at)), .pl_env_key(at, f$code, .pl_flag_cols(f))))
  }), recursive = FALSE)
  list2env(as.list(found[!duplicated(names(found))]), hash = TRUE, parent = emptyenv())
}

# The table further up that was not examined and that the problem `f` is about is known
# to have come to step `id` with, with what the columns are called there.
.pl_came_with <- function(side, f, id) {
  up <- .pl_unseen_above(side, f, id)
  if (length(up) && (.pl_keeps(side$x, id, names(up)[[1L]], f$columns) ||
                       (length(up) == 1L && .pl_hands_on(side$x, id, f$columns, f$code)))) up[1L]
}

# The findings `flags` as a run that looks at every table would have raised them: each at
# the first table that the problem is known to have come with and that has the column by
# the same name. After them those that it would have raised further up, by another name of
# the column. The run had the problem in all of these tables (`side$found`). `raised` is
# the step that did raise it.
.pl_as_in_full <- function(side, flags) {
  also <- vector("list", length(flags))
  met <- new.env(hash = TRUE, parent = emptyenv())
  for (i in seq_along(flags)) {
    f <- flags[[i]]
    f$raised <- f$node
    by_name <- list(f)
    while (length(up <- .pl_came_with(side, f, f$node))) {
      renamed <- !identical(unlist(up[[1L]]), unlist(f$columns))
      f$also_at <- c(f$node, f$also_at)
      f$node <- names(up)
      f$columns <- up[[1L]]
      f$table <- side$steps$title[match(f$node, side$steps$id)]
      assign(.pl_env_key(f$node, f$code, .pl_flag_cols(f)), f$node, envir = met)
      by_name[[length(by_name) + renamed]] <- f
    }
    flags[[i]] <- by_name[[1L]]
    also[[i]] <- by_name[-1L]
  }
  list2env(as.list(met, all.names = TRUE), envir = side$found)
  c(flags, unlist(also, recursive = FALSE))
}

# The steps by which what is in column `col` of the table of step `id` came there, with
# this one. What no table has any more was made there, of anything that the step was given,
# and without a column it is all that is upstream.
.pl_came_by <- function(x, id, col = NULL) {
  if (is.null(col)) return(c(id, .pl_upstream(x, id)))
  met <- character()
  open <- stats::setNames(list(unlist(col)), id)
  while (length(open)) {
    id <- names(open)[[1L]]
    col <- open[[1L]]
    open <- open[-1L]
    if (id %in% met) next
    met <- c(met, id)
    up <- .pl_inputs(x, id)
    called <- vapply(up, .pl_called_above, character(1L), x = x, id = id, col = col)
    if (all(is.na(called))) {
      met <- union(met, .pl_upstream(x, id))
    } else {
      open <- c(open, as.list(stats::setNames(called, up)[!is.na(called)]))
    }
  }
  met
}

# The columns that the check which raises finding `f` left out at step `id` of a
# run: none when it was made in full, and NA when it was not made, or not in a
# way that says which. Without a step it is asked of the run as a whole, and of
# the tables that it did not follow.
.pl_left_out <- function(side, f, id = NA_character_) {
  # What is said of the files of a run rests on the paths of all of them.
  if (f$code %in% side$paths) return(NA_character_)
  if (!length(id) || is.na(id)) {
    records <- side$lost
  } else {
    records <- side$left[[id]]
    # What a change of type did to the values is looked for where there is one,
    # and that is known of a column which was not read.
    if (f$code %in% c("coercion_na", "factor_codes", "type_changed", "na_introduced")) {
      changed <- vapply(side$x$nodes[[id]]$changes$types, `[[`, character(1L), "column")
      if (any(unlist(f$columns) %in% changed) == (f$code == "na_introduced")) return(NULL)
    }
  }
  unlist(lapply(Filter(function(u) .pl_covers(u, f), records), function(u) {
    if (!f$code %in% .pl_lists_columns) return(NA_character_)
    if (is.null(u$unsaid)) return(u$columns)
    unlist(lapply(u$unsaid, function(a) {
      if (is.null(a$codes) || f$code %in% a$codes) a$columns %||% NA_character_
    }))
  }))
}

# TRUE for a finding about the values in one column.
.pl_about_column <- function(f) {
  identical(.pl_basis(f), "column") && length(f$node) > 0L && length(f$columns) == 1L
}

# The tables step `id` was made from in which finding `f` was not looked for,
# each with what the columns it is about are called there. A problem in a column
# is raised where the column was first examined, so it may have come with these. A
# declared key is looked for in every version of the table it is declared for, and
# one that does not hold may have come with an earlier one.
#
# Where the column got another name, the problem is raised a second time. When it
# has got back the one it had in a table that was not examined, it came with that
# one, by way of the table where it was raised first, which counts as one of these.
.pl_unseen_above <- function(side, f, id) {
  if (!length(side$left)) return(list())
  name <- f$columns
  if (.pl_about_column(f)) {
    up <- unique(c(.pl_inputs(side$x, id),
                   if (!.pl_only_given(side$x, id, f$columns)) .pl_may_be_of(side, id)))
    called <- lapply(up, .pl_called_above, x = side$x, id = id, col = f$columns)
  } else if (identical(f$code, "key_invalid")) {
    # The versions of the table with such a key.
    cols <- unlist(f$columns)
    tables <- .pl_key_names(side$x$nodes[[id]], cols)
    up <- .pl_nearest_above(side$x, id, function(n) any(.pl_key_names(n, cols) %in% tables))
    called <- rep(list(f$columns), length(up))
  } else {
    return(list())
  }
  open <- logical(length(up))
  for (i in seq_along(up)) {
    f$columns <- called[[i]]
    open[[i]] <- any(vapply(side$left[[up[[i]]]], .pl_covers, logical(1L), f = f))
    if (open[[i]] || !.pl_about_column(f)) next
    first <- above <- side$found[[.pl_env_key(up[[i]], f$code, f$columns)]]
    if (length(first)) above <- .pl_unseen_above(side, f, first)
    while (length(above) && !name %in% above) {
      above <- unlist(lapply(names(above), function(to) {
        f$columns <- above[[to]]
        .pl_unseen_above(side, f, to)
      }), recursive = FALSE)
      above <- above[!duplicated(paste(names(above), above))]
    }
    if (length(above)) {
      up[[i]] <- first
      open[[i]] <- TRUE
    }
  }
  stats::setNames(called, up)[open]
}

# The same by the name of the column, which is what a problem is known by further
# down. A column can be gone and come back, packed into another one by `nest()`,
# put below others by `pivot_longer()`, or made anew. Then these are the nearest
# tables that have one of its name with values in it.
.pl_unseen_by_name <- function(side, f, id) {
  if (!length(side$left) || !.pl_about_column(f)) return(list())
  x <- side$x
  name <- unlist(f$columns)
  if (is.null(side$unseen$named)) {
    # The steps that left something out, in order, by the names of the columns they have. A
    # name can be empty, or missing, and that of a list cannot.
    called <- lapply(x$nodes[intersect(side$steps$id, names(side$left))], `[[`, "col_names")
    of <- paste0(".", unlist(called, use.names = FALSE))
    assign("named", split(rep(names(called), lengths(called)), of), envir = side$unseen)
  }
  open <- side$unseen$named[[paste0(".", name)]]
  if (!isTRUE(match(open[1L], side$steps$id) < match(id, side$steps$id))) return(list())
  up <- .pl_nearest_above(x, id, function(node) isTRUE(.pl_has_values(x, node, name)))
  up <- Filter(function(to) any(vapply(side$left[[to]], .pl_covers, logical(1L), f = f)),
               intersect(up, open))
  stats::setNames(rep(list(name), length(up)), up)
}

# TRUE when column `col` of a table has values in it, FALSE when it has lists or
# tables, which the audit does not look into, and NA when there is none.
.pl_has_values <- function(x, node, col) {
  k <- match(col, node$col_names)
  if (is.na(k)) NA else !node$cols[[k]] %in% x$nested
}

# TRUE when what is in the columns that step `id` of a run has made was in other
# columns of its table before, or in the lists and tables that were in one.
.pl_unpacks <- function(x, id) {
  node <- x$nodes[[id]]
  identical(node$class, "reshape") ||
    any(vapply(x$nodes[unlist(node$parents)], function(up) any(x$nested %in% up$cols), logical(1L)))
}

# The tables that a key of the columns `cols`, all of them there, is declared
# for at a step.
.pl_key_names <- function(node, cols) {
  keys <- c(list(node$key), unname(node$more_keys))
  unlist(lapply(keys, function(key) {
    if (setequal(key$columns, cols) && !length(key$absent)) key$name %||% node$name
  }))
}

# The tables for which `is` holds that step `id` comes after, the nearest on
# every way.
.pl_nearest_above <- function(x, id, is) {
  out <- met <- character()
  while (length(id)) {
    up <- setdiff(unlist(lapply(id, .pl_inputs, x = x)), met)
    met <- c(met, up)
    one <- vapply(x$nodes[up], is, logical(1L))
    out <- c(out, up[one])
    id <- up[!one]
  }
  out
}

# The kind of join a step made: "left", "full" and so on.
.pl_join_type <- function(node) gsub("^merge \\(|\\)$|_join$", "", node$diag$type %||% "")

# TRUE when a join gave every row of the table of step `up`, once or more, with what that
# one has in the columns `cols`: it is of a kind that keeps them all, or each was seen to
# have a match. Of a column that both tables have it is the one of either of them, unless
# they were joined by it.
.pl_joins_all <- function(x, node, up, cols) {
  given <- unlist(node$parents)
  if (!identical(node$class, "join") || length(given) != 2L) return(FALSE)
  # As in .pl_called_above(), the step can be one that handed on one of the two.
  at <- match(c(up, unlist(x$nodes[[up]]$parents)), given)
  at <- at[!is.na(at)][1L]
  above <- vapply(cols, .pl_called_above, character(1L), x = x, up = up, id = node$id)
  if (is.na(at) || anyNA(above)) return(FALSE)
  type <- .pl_join_type(node)
  # These give no row twice, and nothing of the second table.
  if (type %in% c("semi", "anti")) return(at == 1L && isTRUE(node$nrow == x$nodes[[up]]$nrow))
  if (at == 2L) {
    # Of this one a row that has a match can be left out for another one, and its keys can
    # have a column of their own.
    call <- .pl_call_of(node)
    if (is.null(call) || any(c("multiple", "keep") %in% names(call))) return(FALSE)
  }
  unmatched <- node$diag[[c("n_only_x", "n_only_y")[[at]]]]
  both <- Reduce(`&`, lapply(x$nodes[given], function(t) cols %in% t$col_names))
  by <- node$diag$by_x[node$diag$by_x == node$diag$by_y]
  keeps_all <- list(c("full", "left", "nest"), c("full", "right"))[[at]]
  (type %in% keeps_all || isTRUE(unmatched == 0L)) && !any(both & !cols %in% by)
}

# What the table of step `up` calls the column that the table of step `id`,
# made from it, calls `col`: the very same vector, whatever its name, or else
# the column of that name. NA when it has neither.
#
# The keys of a join have the names they have in the first table, and what they
# hold comes from the second one only where rows are kept that it alone has. The
# step `up` can be one that did no more than hand on one of the two (`via`).
.pl_called_above <- function(x, up, id, col) {
  above <- x$nodes[[up]]
  below <- x$nodes[[id]]
  same <- below$cols[match(col, below$col_names)]
  k <- NA_integer_
  if (length(same) && !is.na(same)) {
    k <- match(same, above$cols)
    # Examined at this step, it has another profile than the one above.
    if (is.na(k) && length(was <- x$early[[same]])) k <- which(above$cols %in% was)[1L]
  }
  role <- below$roles[match(c(up, unlist(above$parents)), unlist(below$parents))]
  if (is.na(k) && identical(below$class, "join") && identical(role[!is.na(role)][1L], "y")) {
    type <- .pl_join_type(below)
    key <- match(col, below$diag$by_x)
    # With `keep = TRUE` each of the two has a column of its own for a key.
    from_one <- c("left", "inner", if (isTRUE(.pl_call_of(below)[["keep"]])) c("right", "full"))
    if (type %in% c("semi", "anti", "nest", if (!is.na(key)) from_one)) return(NA_character_)
    if (!is.na(key)) col <- below$diag$by_y[[key]]
  }
  above$col_names[if (is.na(k)) match(col, above$col_names) else k]
}

# What a finding that was raised without having examined all it is about is
# called at step `node` of a run that did: whether `.keep_all` was set, and
# whether the rows that were dropped differ from the ones that were kept, decide
# between two of them, and a column that changed its type may have lost values. Of
# rows that were sorted first neither is asked, and they are not two names of one
# finding when `.keep_all` is known to have been set in one of the runs only.
.pl_also_called <- function(f, keep_all, node) {
  if (identical(f$code, "type_changed")) return(c("coercion_na", "factor_codes"))
  if (isTRUE(node$diag$sorted) || isTRUE(keep_all != node$diag$keep_all)) return(NULL)
  switch(f$code, distinct = "distinct_arbitrary", distinct_arbitrary = "distinct")
}

# What a run says of the problem of finding `f`, a finding of the other run, at
# step `id` of its own: that it was `there`, that it was `clear`, that it was
# `unasked` (the check was not made, nor one further down that would tell), or
# that there is `no step` to ask, which is also said of a step whose table does
# not have the column, or the declared key, or did not enter the pipeline there,
# when that is where it is looked for.
# `left` is what was left out at the step of the other run that raised it
# (.pl_left_out()), and `keep_all` whether `.keep_all` was set there.
.pl_ask <- function(side, f, id, left = NULL, keep_all = NULL) {
  if (is.na(id)) return("no step")
  node <- side$x$nodes[[id]]
  has <- if (identical(.pl_basis(f), "column")) {
    all(unlist(f$columns) %in% node$col_names)
  } else {
    !identical(f$code, "key_invalid") || length(.pl_key_names(node, unlist(f$columns))) > 0L
  }
  # What a step did is said of a step of its kind alone.
  if (identical(.pl_basis(f), "step") && !is.null(f$class)) {
    kind <- c(node$class, f$class)
    has <- length(unique(replace(kind, kind == "fill", "mutate"))) == 1L
  }
  if (!has || (f$code %in% .pl_of_entry && !node$class %in% .pl_entry_classes)) return("no step")
  unseen <- .pl_left_out(side, f, id)
  either <- c(unseen, left)
  found <- function(keys) {
    any(vapply(keys, exists, logical(1L), envir = side$found, inherits = FALSE))
  }
  if (length(either) && !anyNA(either)) {
    # It lists the columns it holds for, and one of the runs did not look at
    # all of them. It is another finding when the ones that both looked at are
    # not the same, and may be one when it differs in one that this run did not
    # look at.
    key <- .pl_env_key(id, f$code)
    theirs <- side$found[[key]]
    ours <- unlist(f$columns)
    differ <- c(setdiff(theirs, ours), setdiff(ours, theirs))
    if ((!found(key) && !length(unseen)) || length(setdiff(differ, either))) return("clear")
    return(if (any(differ %in% unseen)) "unasked" else "there")
  }
  codes <- c(f$code, if (length(left)) .pl_also_called(f, keep_all, node))
  # What a step did is one finding, and the columns are a detail of it: it is
  # the same finding when one of the runs could not say all of them. A key that
  # does not hold is known by its columns.
  loose <- length(either) > 0L &&
    !isTRUE(.pl_check_of[[f$code]] %in% c(.pl_by_column, "key"))
  if (found(if (loose) .pl_env_key(id, codes) else .pl_env_key(id, codes, .pl_flag_cols(f)))) {
    return("there")
  }
  known <- !length(unseen) || .pl_clear_by_others(side, f, id, "below") ||
    .pl_clear_by_others(side, f, id, "above")
  if (known) "clear" else "unasked"
}

# TRUE when a run that did not look for finding `f` in the table of step `id` is
# known not to have had it there by what it found in others: in one `below`, made
# from it, that has all that was in its columns and is clear, or in those `above`,
# when it has nothing but what came with these, and all of them are clear.
.pl_clear_by_others <- function(side, f, id, where) {
  keyed <- identical(f$code, "key_invalid")
  if (!(.pl_about_column(f) || keyed) || f$code %in% .pl_of_entry) return(FALSE)
  known <- side$clear[[where]]
  key <- function(id, cols) .pl_env_key(f$code, id, paste(cols, collapse = "\r"))
  first <- key(id, unlist(f$columns))
  if (!is.null(known[[first]])) return(known[[first]])
  x <- side$x
  # What is said of a table itself: NA when it was not looked for there. Of a
  # step inside another one, or one whose result went nowhere, nothing is said,
  # whatever there is.
  clear <- function(id, cols) {
    f$columns <- cols
    node <- x$nodes[[id]]
    looked <- is.null(node$nested_in) && !isTRUE(node$abandoned) &&
      (!keyed || length(.pl_key_names(node, cols)) > 0L) && !length(.pl_left_out(side, f, id)) &&
      (keyed || !.pl_saw_part(x, id, cols, f$code))
    if (looked) {
      !exists(.pl_env_key(id, f$code, .pl_flag_cols(f)), envir = side$found, inherits = FALSE)
    } else if (where == "above" && .pl_clear_by_others(side, f, id, "below")) {
      TRUE
    } else {
      NA
    }
  }
  # The tables that tell of the one of step `id`, with what its columns are called
  # there.
  told_by <- function(id, cols) {
    if (where == "above") {
      if (!.pl_hands_on(x, id, cols, f$code)) return(list())
      others <- unique(unlist(x$nodes[[id]]$parents))
      called <- lapply(others, .pl_called_above, x = x, id = id, col = cols)
      return(stats::setNames(called, others)[!is.na(called)])
    }
    others <- unique(x$children[[id]])
    called <- lapply(others, .pl_called_below, x = x, up = id, cols = cols)
    stats::setNames(called, others)[vapply(seq_along(others), function(i) {
      .pl_holds(x, others[[i]], id, called[[i]], f$code)
    }, logical(1L))]
  }
  # From one to the next, to those that say it of themselves.
  met <- list(list(id = id, cols = unlist(f$columns), key = first))
  seen <- new.env(hash = TRUE, parent = emptyenv())
  assign(first, TRUE, envir = seen)
  k <- 0L
  while (k < length(met)) {
    k <- k + 1L
    by <- told_by(met[[k]]$id, met[[k]]$cols)
    for (to in names(by)) {
      name <- key(to, by[[to]])
      met[[k]]$by <- c(met[[k]]$by, name)
      if (!is.null(known[[name]]) || !is.null(seen[[name]])) next
      assign(name, TRUE, envir = seen)
      said <- clear(to, by[[to]])
      if (is.na(said)) {
        met[[length(met) + 1L]] <- list(id = to, cols = by[[to]], key = name)
      } else {
        assign(name, said, envir = known)
      }
    }
  }
  # A step comes after the ones it was made from.
  at <- match(vapply(met, `[[`, "", "id"), names(x$nodes))
  for (one in met[order(at, decreasing = where == "below")]) {
    said <- unlist(mget(one$by %||% character(), envir = known))
    assign(one$key, length(said) > 0L && if (where == "below") any(said) else all(said), envir = known)
  }
  known[[first]]
}

# TRUE when the check that raises finding `code` read no more than a part of
# column `col` of step `id`, so that finding nothing there tells nothing of another
# table with the same values. Of a large table it reads a sample, which is another
# one when the rows are in another order, and too many categories are not compared
# at all. It read no part of a column that was not examined.
.pl_saw_part <- function(x, id, col, code) {
  node <- x$nodes[[id]]
  p <- x$columns[[node$cols[[match(unlist(col), node$col_names)]]]]
  !.pl_is_unexamined(p) &&
    (isTRUE(p$approx) ||
       (code == "category_variants" && identical(p$kind, "chr") && is.null(p$n_variant_groups)))
}

# What the table of step `id`, made from that of step `up`, calls the columns
# that this one calls `cols`: .pl_called_above() the other way round.
.pl_called_below <- function(id, x, up, cols) {
  above <- x$nodes[[up]]
  below <- x$nodes[[id]]
  same <- above$cols[match(cols, above$col_names)]
  k <- match(same, below$cols, incomparables = NA)
  for (i in which(is.na(k) & !is.na(same))) {
    late <- x$late[[same[[i]]]]
    if (!is.null(late)) k[[i]] <- match(late, below$cols)
  }
  out <- below$col_names[ifelse(is.na(k), match(cols, below$col_names), k)]
  # One of that name can be another column of the table above.
  for (i in which(is.na(k) & !is.na(out))) {
    if (!identical(.pl_called_above(x, up, id, out[[i]]), cols[[i]])) out[[i]] <- NA
  }
  out
}

# What .pl_ask() has each of the steps `ids` of a run say. It is kept (`said`):
# any turn of a loop may be asked about what was found in every other one.
.pl_ask_each <- function(side, f, ids, left, keep_all) {
  key <- rlang::hash(list(f$code, f$columns, f$class, left, keep_all))
  said <- side$said[[key]]
  open <- setdiff(ids, names(said))
  if (length(open)) {
    said <- c(said, vapply(open, .pl_ask, character(1L), side = side, f = f, left = left,
                           keep_all = keep_all))
    assign(key, said, envir = side$said)
  }
  said[ids]
}

# The findings for which one value is enough, and those for which it takes a pair
# of them. A table has such a problem when a part of it has.
.pl_one_value <- c("na_words", "empty_strings", "infinite", "nan", "future_date", "ancient_date")
.pl_two_values <- c("category_variants", "key_invalid")

# TRUE for each of the columns `cols` of step `id` of a run that is the very same
# vector as one in the tables of the steps `up`.
.pl_passed_on <- function(x, id, up, cols) {
  node <- x$nodes[[id]]
  tables <- x$nodes[unlist(up)]
  vapply(node$cols[match(unlist(cols), node$col_names)], function(one) {
    !is.na(one) && any(vapply(tables, function(t) {
      one %in% t$cols || any(x$early[[one]] %in% t$cols)
    }, logical(1L)))
  }, logical(1L), USE.NAMES = FALSE)
}

# The call of a step, and NULL when it is not on record in full.
.pl_call_of <- function(node) {
  if (is.null(node$parsed$call)) {
    call <- tryCatch(str2lang(.pl_valid_text(node$call %||% "")), error = function(e) NULL)
    if (is.null(node$parsed)) return(if (is.call(call)) call)
    assign("call", list(if (is.call(call)) call), envir = node$parsed)
  }
  node$parsed$call[[1L]]
}

# TRUE when a step is `d[order(...), ]`, the way R itself has to sort a table.
.pl_sorts <- function(node) {
  call <- .pl_call_of(node)
  at <- unname(as.list(call))
  is.call(call) && identical(at[c(1L, 4L)], as.list(quote(d[i, ]))[c(1L, 4L)]) &&
    is.symbol(at[[2L]]) && is.call(at[[3L]]) && identical(at[[3L]][[1L]], quote(order))
}

# TRUE when a step does no more than choose among the rows and columns it is
# given, or sort them, so that what is in the columns `cols` was in them. The
# verbs that work by groups can give a column other values: by its name, as
# `distinct(d, id = trim(id))`, or by a call, as `count(d, across(id, trim))`.
.pl_chooses <- function(node, cols) {
  if (node$class %in% c("arrange", "filter", "slice", "drop_na")) return(TRUE)
  if (!identical(node$class, "distinct") && !all(cols %in% node$diag[["keys"]])) return(FALSE)
  call <- .pl_call_of(node)
  if (is.null(call)) return(FALSE)
  args <- as.list(call)[-(1:2)]
  name <- names(args) %||% character(length(args))
  plain <- vapply(args, function(a) missing(a) || is.symbol(a), logical(1L))
  all(plain | nzchar(name)) && !any(cols %in% name)
}

# The verbs that can give a row more than once, in place of another one.
.pl_repeats <- c("slice", "slice_sample", "sample_n", "sample_frac", "reframe")

# TRUE when the columns `cols` of step `id` of a run have what they had in the
# table of step `up`, which it was made from, and in as many rows. A step that
# sorts, or finds no row to leave out, makes other vectors of the same values, and so
# does a join that gives every row once. Without columns it is asked of the rows alone.
.pl_keeps <- function(x, id, up, cols = NULL) {
  node <- x$nodes[[id]]
  isTRUE(node$nrow == x$nodes[[up]]$nrow) && !node$op %in% .pl_repeats &&
    (!length(cols) || all(.pl_passed_on(x, id, up, cols)) || .pl_chooses(node, unlist(cols)) ||
       .pl_sorts(node) || .pl_joins_all(x, node, up, unlist(cols)))
}

# TRUE when there is no value in column `col` of step `id` of a run that was not
# in a table it was given, or in one of `several`.
.pl_only_given <- function(x, id, col, several = TRUE) {
  node <- x$nodes[[id]]
  if (!length(node$parents)) return(FALSE)
  if (.pl_passed_on(x, id, node$parents, col) || .pl_chooses(node, col) || .pl_sorts(node)) {
    return(TRUE)
  }
  # Such a step can have been given a table that the audit does not know of.
  bound <- identical(node$class, "bind")
  given <- if (bound) node$diag$n_inputs else 2L
  several && node$class %in% c("join", "bind", "setop") &&
    isTRUE(length(unlist(node$parents)) == given) &&
    (!bound || all(vapply(unlist(node$parents), .pl_was_given, logical(1L), x = x, node = node)))
}

# TRUE when what a finding `code` is about in column `col` of step `id` of a run can have
# been made by the step. It was not when that has only left out rows, or has taken the
# column out of others, or has made no difference to the check.
.pl_may_make <- function(x, id, col, code) {
  if (.pl_hands_on(x, id, col, code)) return(FALSE)
  if (!code %in% c(.pl_one_value, "category_variants")) return(TRUE)
  if (.pl_unpacks(x, id)) return(FALSE)
  call <- .pl_call_of(x$nodes[[id]])
  is.null(call) || !(
    rlang::is_call(call, "[") || (rlang::is_call(call, "subset") && !is.na(.pl_rule(x, id))) ||
      (code %in% .pl_of_text && .pl_only_tidies(call, unlist(col), .pl_script(x)$given))
  )
}

# The findings about a text that are the same whatever its case and the space around it
# (.pl_normalize()), and the functions that change no more of it than that.
.pl_of_text <- c("na_words", "empty_strings", "category_variants")
.pl_tidying <- c("(", "as.character", "tolower", "toupper", "trimws", "str_to_lower",
                 "str_to_upper", "str_to_title", "str_trim", "str_squish")

# TRUE when that is all that a call of `mutate()` does to column `col`, by its name or by
# `across()`. `own` are the names that the script gives something to.
.pl_only_tidies <- function(call, col, own = NULL) {
  verb <- .audit_call_name(call[[1L]])
  if (!verb %in% c("mutate", "transmute", "transform") || .pl_has_gaps(call)) return(FALSE)
  named <- rlang::names2(call)
  at <- c(which(named == .pl_rule_verbs[[verb]]), which(!nzchar(named))[-1L])[1L]
  args <- as.list(call)[-c(1L, at)]
  tidied <- function(e, its) {
    while (rlang::is_call(e, setdiff(.pl_tidying, own), n = 1L)) e <- e[[2L]]
    is.name(e) && as.character(e) %in% its
  }
  does <- lapply(args[rlang::names2(args) %in% c("", col)], identity)
  length(does) > 0L && all(vapply(seq_along(does), function(i) {
    e <- does[[i]]
    if (nzchar(rlang::names2(does)[[i]])) return(tidied(e, col))
    if (!rlang::is_call(e, "across", n = 2L)) return(FALSE)
    f <- e[[3L]]
    if (rlang::is_call(f, "function")) return(length(f[[2L]]) == 1L && tidied(f[[3L]], names(f[[2L]])))
    tidied(if (rlang::is_call(f, "~", n = 1L)) f[[2L]] else as.call(list(f, quote(.x))), c(".x", "."))
  }, logical(1L)))
}

# TRUE when a finding `code` about column `col` of step `id` of a run came with a
# table that the step was given. Of a pair of values each can come with another, and
# what is said of a share of them can hold for some of the rows only.
.pl_hands_on <- function(x, id, col, code) {
  if (code %in% c(.pl_one_value, "category_variants")) {
    return(.pl_only_given(x, id, col, several = code %in% .pl_one_value))
  }
  any(vapply(unlist(x$nodes[[id]]$parents), .pl_keeps, logical(1L), x = x, id = id, cols = col))
}

# TRUE when a finding `code` about columns of the table of step `up` would be
# there in the columns `cols` of step `id`, which was given it: they have all
# that was in them, or, where a value or two are enough, all of these values.
.pl_holds <- function(x, id, up, cols, code) {
  if (anyNA(cols)) return(FALSE)
  if (.pl_keeps(x, id, up, cols)) return(TRUE)
  if (!code %in% c(.pl_one_value, .pl_two_values)) return(FALSE)
  node <- x$nodes[[id]]
  # Some leave out rows that are there once more.
  once <- code != "key_invalid"
  switch(
    node$class,
    join = .pl_joins_all(x, node, up, cols),
    bind = {
      call <- .pl_call_in_full(x, node)
      !is.null(call) && !.pl_id_column(call) %in% c(cols, NA) && .pl_was_given(x, node, up)
    },
    setop = node$op == "union_all" || (once && node$op == "union"),
    distinct = once && .pl_chooses(node, cols) &&
      (!length(node$diag$by) || all(cols %in% node$diag$by)),
    # One row for each group, whatever it was given of it.
    summarise = once && !node$op %in% .pl_repeats && .pl_chooses(node, cols),
    untracked = {
      code <- .pl_parsed(x$statements[[node$stmt %||% ""]]$code)
      # One of a list, as in `bind_rows(l)`, was made in another statement than this one.
      made_here <- length(code) == 1L && rlang::is_call(code[[1L]], c("<-", "="), n = 2L) &&
        identical(as.character(code[[1L]][[2L]]), node$name)
      made_here && .pl_only_stacks(code, .pl_script_at(x, id), cols = cols)
    },
    FALSE
  )
}

# TRUE when the table of step `id` of the run `mine` is known to have in its columns `cols`
# what the one that stands for it (`map`) has in the run `other`: both go back to one file, as
# it was then and read in the same way, by steps that keep all of these or leave out rows by
# the same rule. The rows can be in another order.
.pl_same_data <- function(mine, other, map, id, cols) {
  repeat {
    to <- unname(map[id])
    if (is.na(to)) return(FALSE)
    a <- mine$x$nodes[[id]]
    b <- other$x$nodes[[to]]
    if (a$class == "read") break
    up <- unlist(a$parents)
    if (length(up) != 1L || !identical(unlist(b$parents), unname(map[up]))) return(FALSE)
    above <- vapply(unlist(cols), .pl_called_above, character(1L), x = mine$x, up = up, id = id)
    kept <- .pl_keeps(mine$x, id, up, cols) && .pl_keeps(other$x, to, map[[up]], cols)
    if (anyNA(above) || !(kept || isTRUE(.pl_rule(mine$x, id) == .pl_rule(other$x, to)))) {
      return(FALSE)
    }
    id <- up
    cols <- above
  }
  file <- function(side, id) side$steps$file[match(id, side$steps$id)]
  as_it_was <- function(side, node) {
    c(.pl_file_state(side$x, node$id), node$nrow, .pl_read_as(side$x, node$id))
  }
  b$class == "read" && file(mine, id) == file(other, to) && !startsWith(file(mine, id), "<") &&
    !anyNA(as_it_was(mine, a)) && identical(as_it_was(mine, a), as_it_was(other, b))
}

# TRUE when step `id` of a run put whole tables one below the other, and so has all that was
# in them, whether they are on record or not. A table can be cut in the call itself.
.pl_stacks_whole <- function(x, id) {
  node <- x$nodes[[id]]
  identical(node$class, "bind") &&
    .pl_only_stacks(list(.pl_call_in_full(x, node)), .pl_script_at(x, id), .pl_followed)
}

# TRUE when what a step that puts tables together was given is the very table of step `up`, and
# not a part of it or what a function of the script made of it, as `bind_rows(one("a.csv"), b)`.
# The audit looked at a table that has a name, or is in a list that has one. What a call among
# the arguments gave it could not look at. It took what that left (`waited`), which is what was
# given when the call is that of a reader or a verb, and there is no more of it than that made.
.pl_was_given <- function(x, node, up) {
  waited <- node$waited
  # An older audit does not say which ones those are.
  if (is.null(waited)) {
    waited <- Filter(function(id) {
      is.null(x$nodes[[id]]$name) && identical(x$nodes[[id]]$stmt, node$stmt)
    }, unlist(node$parents))
  }
  if (!up %in% waited) return(TRUE)
  args <- as.list(.pl_unpiped(.pl_call_in_full(x, node)))[-1L]
  if (any(vapply(args, rlang::is_missing, logical(1L)))) return(FALSE)
  calls <- unname(args[vapply(args, is.call, logical(1L))])
  made <- unlist(lapply(calls, .pl_tables_made, script = .pl_script_at(x, node$id)))
  op <- x$nodes[[up]]$op
  left <- sum(vapply(x$nodes[waited], function(n) identical(n$op, op), logical(1L)))
  !anyNA(made) && op %in% made &&
    (any(names(made)[made == op] == "each") || left <= sum(made == op))
}

# The call of a step, from the statement when the record does not have it, as it cannot show one
# with a function written in it. There it is the only call of that verb, for the only such step.
.pl_call_in_full <- function(x, node) {
  call <- .pl_call_of(node)
  if (!is.null(call) || !identical(node$call, "<call>")) return(call)
  same <- vapply(x$nodes, function(n) {
    identical(n$stmt, node$stmt) && identical(n$op, node$op)
  }, logical(1L))
  code <- as.list(.pl_parsed(x$statements[[node$stmt %||% ""]]$code))
  found <- .pl_calls_of(as.expression(lapply(code, .pl_unpiped)), node$op)
  if (sum(same) == 1L && length(found) == 1L && "function" %in% all.names(found[[1L]])) found[[1L]]
}

# The arguments that say which part of a file to read.
.pl_part_args <- c("sheet", "range", "skip", "n_max", "nrows", "col_select", "select", "drop",
                   "col_positions", "widths")

# What the call of a step that was given no table says of where its own comes
# from, and NA when it does not say. Of a file that is which part of it is read,
# such as a sheet of a workbook, whatever it is read with; and where it is not
# `known` by its name which file it is (.pl_called_files()), what the script
# gives for its path as well. Of anything else it is the call, when more than its
# verb is on record, as it is not for `data.frame()`. A variable says nothing: it
# can hold one thing today and another tomorrow.
.pl_source_of <- function(call, reads, known) {
  if (grepl("\\(\\)$", call)) return(NA_character_)
  expr <- tryCatch(str2lang(gsub("[[:alnum:]._]+:{2,3}", "", call)), error = function(e) NULL)
  if (is.call(expr) && reads) {
    args <- as.list(expr)[-1L]
    given <- names(args) %||% character(length(args))
    # The path is the first argument without a name, or has one.
    path <- given %in% c("file", "path", "input")
    if (!any(path)) path[which(!nzchar(given))[1L]] <- TRUE
    part <- given %in% .pl_part_args | (!nzchar(given) & !path)
    expr <- as.call(c(quote(read), unname(if (!known) args[path]), args[part & !path]))
  }
  if (!is.call(expr) || length(setdiff(all.vars(expr), "<value>"))) return(NA_character_)
  paste(deparse(expr), collapse = "")
}

# TRUE when two tables that were made from no other one came from the same
# place. NA when it cannot be told, because one of the runs did not read the
# path, or which part of the file it was.
.pl_same_source <- function(a, b) {
  .pl_same_text(a$source, b$source) && (!.pl_hides(a$source) || NA) &&
    .pl_one_file(a$file, b$file)
}

# TRUE when step `id` of the run `one` did not leave the column all it had, and
# step `to` of the run `two` does something else. NA when it cannot be told
# whether it does.
.pl_parts <- function(one, two, id, to, col) {
  a <- lapply(one$steps, `[`, match(id, one$steps$id))
  b <- lapply(two$steps, `[`, match(to, two$steps$id))
  up <- unlist(one$x$nodes[[id]]$parents)
  if (length(up) && .pl_keeps(one$x, id, up[[1L]], col)) return(FALSE)
  # Nor can it be told of a table that may have been read from another file.
  open <- a$open || isTRUE(b$open)
  if (open && is.na(.pl_one_file(a$file, b$file))) NA else !.pl_alike(a, b)
}

# TRUE when a step of one run does the same as one of the other. NA when that
# cannot be told.
#
# Of a table that goes by one name in both runs it is enough that it was read
# from the same file. One by another name, or without one, can be another table:
# it has to come from the same place, or to be made of a table by the same call,
# and it cannot be told when no more than the verb of that is on record, or when
# one of the runs did not follow what the step was given.
.pl_alike <- function(a, b) {
  unread <- isTRUE(a$hides) || isTRUE(b$hides)
  one_name <- if (any(nzchar(c(a$table, b$table)))) isTRUE(a$table == b$table) else NA
  # Where a run stopped, tables are also known by the step that made them (.pl_in_place()).
  if (nzchar(a$place) && isTRUE(a$place == b$place)) one_name <- TRUE
  if (is.na(a$id) || is.na(b$id)) {
    FALSE
  } else if (isFALSE(one_name) && (isTRUE(a$lost) || isTRUE(b$lost))) {
    a$op == b$op && (.pl_same_text(a$call, b$call, unread) || a$does == b$does) && NA
  } else if (is.na(a$up) && isFALSE(one_name)) {
    .pl_same_source(a, b)
  } else if (a$reads) {
    # One part of a file is not the other, nor all of it, where the calls say which.
    .pl_one_file(a$file, b$file) &&
      (anyNA(c(a$source, b$source)) || .pl_same_text(a$source, b$source, unread))
  } else {
    a$op == b$op &&
      ((.pl_same_text(a$call, b$call, unread) && (one_name || .pl_tells(a$call) || NA)) ||
         (nzchar(a$does) && .pl_same_text(a$does, b$does, unread)))
  }
}

# TRUE for the call of a step when more than its verb is on record, and all of it.
.pl_tells <- function(call) {
  !grepl("^$|\\(\\)$|outside tracked functions$", call) & !endsWith(call, "\u2026")
}

# TRUE when the table of step `id` of the run `one` goes by the same name in the
# run `two`, that is by the name of the table of one of the steps `to`: the one
# that stands for it, unless others are given. Where a run stopped, it is also known
# by the step that made it (.pl_in_place()).
.pl_same_name <- function(one, two, map, id, to = map[id]) {
  at <- match(id, one$steps$id)
  to <- match(to, two$steps$id)
  goes_by <- function(what) {
    name <- one$steps[[what]][at]
    !is.na(name) && nzchar(name) && name %in% two$steps[[what]][to]
  }
  goes_by("table") || goes_by("place")
}

# TRUE when a step on the way to the table of step `id` parts the two runs,
# down from the last table that goes by the same name in both, and NA when one
# may. Kept for every step on the way (`apart`): the findings of a run lie on a
# few such ways.
#
# Two steps that stand for each other can be given different versions of one
# table: a step was added that makes another of it, which stands for none. One that
# stands for none is set against the table the other run has in that place. It may
# be a second read of the same file.
#
# Of several tables that a step was given, the way goes by the one that has the column,
# and by the one that the step is done to (.pl_origins()) when it is about none.
.pl_went_apart <- function(one, two, map, id, col) {
  given_to <- function(side, id) {
    done_to <- side$steps$id[side$steps$up[match(id, side$steps$id)]]
    c(done_to[!is.na(done_to)], .pl_inputs(side$x, id))
  }
  met <- character()
  parts <- logical()
  out <- FALSE
  given <- NULL
  while (!any(parts %in% TRUE) && !is.na(id) && !.pl_same_name(one, two, map, id)) {
    to <- unname(map[id])
    if (is.na(to)) to <- c(given, NA_character_)[1L]
    key <- .pl_env_key(id, to, col)
    if (!is.null(one$apart[[key]])) {
      out <- one$apart[[key]]
      break
    }
    met <- c(met, key)
    parts <- c(parts, .pl_parts(one, two, id, to, col))
    up <- given_to(one, id)
    if (!is.null(col)) {
      called <- vapply(up, .pl_called_above, character(1L), x = one$x, id = id, col = col)
      up <- up[!is.na(called)]
      col <- called[!is.na(called)][1L]
    }
    given <- if (!is.na(to)) given_to(two, to)
    id <- c(up, NA_character_)[1L]
    if (.pl_same_name(one, two, map, id, given)) break
    # The other run did not follow what it was given there.
    if (!is.na(id) && !map[id] %in% given && isTRUE(two$steps$lost[match(to, two$steps$id)])) {
      parts[length(parts)] <- parts[length(parts)] || NA
      break
    }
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
# same steps but for the first. That nothing was found in a table (`said`) says
# nothing when it may be made of another one, or when this very step may have
# taken it out and `mine` does something else there.
.pl_same_table <- function(mine, other, map, back, id, col, said) {
  to <- unname(map[id])
  # In a loop over files one name stands for the data of each of them in turn, as it
  # does in a function that is called for each. Of a file that this was done with in
  # both runs, another one is not the same. For a loop it is enough that both have read
  # it, when both files are known.
  at <- function(side, id) {
    at <- match(id, side$steps$id)
    list(turn = side$steps$loop[at], file = side$steps$file[at], by_loop = side$steps$by_loop[at])
  }
  a <- at(mine, id)
  b <- at(other, to)
  one <- .pl_one_turn(a, b)
  if (is.na(one) && said == "there") return(NA)
  if (isFALSE(one)) {
    all_read <- (a$by_loop || b$by_loop) && !any(startsWith(c(a$file, b$file), "<"))
    known <- function(side) c(side$steps$turn, if (all_read) side$steps$file)
    if (a$file %in% known(other) || b$file %in% known(mine)) return(FALSE)
  }
  if (.pl_same_name(mine, other, map, id)) {
    return(said != "clear" || !.pl_parts(other, mine, to, id, col))
  }
  !.pl_went_apart(other, mine, back, to, col) &&
    !(said == "there" && .pl_went_apart(mine, other, map, id, col))
}

# For each step of the run `other` where it found what `f`, a finding of the run
# `mine`, is about: TRUE when that is not `f` but another finding of this run, and NA
# when it may be. What was found is one finding, and by the name of its table it may be
# that one. In a loop the name is that of every turn, and says nothing.
.pl_of_another <- function(ids, f, mine, other, map, back) {
  if (!identical(.pl_basis(f), "step")) {
    known <- .pl_of_a_kind(f, mine, other, map, back)
    return(vapply(ids, .pl_spoken_for, logical(1L), by = f$node, known = known))
  }
  own <- .pl_flag_keys(list(f), mine)
  at <- lapply(other$steps[c("title", "turn")], `[`, match(ids, other$steps$id))
  vapply(seq_along(ids), function(i) {
    if (nzchar(at$turn[[i]])) return(FALSE)
    f[c("node", "table")] <- list(ids[[i]], at$title[[i]])
    theirs <- .pl_flag_keys(list(f), other)
    .pl_among(theirs, mine$keys) && !.pl_among(theirs, own)
  }, logical(1L))
}

# TRUE when what the other run found in the table of its step `id` is what another
# finding of this run is known by, the one that has the name, and cannot stand for the
# one found at step `by` as well. It can when that one has the name too, or is the same
# problem, or when the one that has the name can do with something else that the other
# run found, and the one that has the name of that with a third: the names of some tables
# may all move on by one file from run to run, as those of the last three months do.
# `known` are the findings of one kind (.pl_of_a_kind()).
#
# With tables further up that were not examined it is not always certain which findings
# are one problem, whether one goes by the name of its table, and what it can do with.
# The answer is NA when it is only not certain that this one is spoken for.
.pl_spoken_for <- function(id, by, known) {
  taken <- function(strict) {
    # The findings that are known by finding `of` of the other run, without `one` and without
    # those that are the same problem as `by`, which need none of their own.
    others <- function(of, one = character()) {
      Filter(function(id) {
        !known$one_problem(id, by, "mine", strict) && (strict || known$has_name(id, "mine"))
      }, setdiff(known$named(of), one))
    }
    met <- character()
    open <- known$found_at[[id]]
    while (length(open)) {
      met <- c(met, open)
      if (by %in% unlist(lapply(open, known$named))) return(FALSE)
      here <- lapply(open, others)
      if (!all(lengths(here))) return(FALSE)
      here <- unique(unlist(here))
      if (!strict && (!known$has_name(open, "other") || any(vapply(here, known$unseen, NA)))) {
        return(FALSE)
      }
      open <- character()
      for (one in here) {
        can <- setdiff(known$can_be(one, strict), met)
        # What is the same problem as one of those is not something else.
        if (strict) {
          same <- function(id) any(vapply(met, known$one_problem, NA, id, "other", TRUE))
          can <- Filter(Negate(same), can)
        }
        # It is spared when there is one that no other finding is known by.
        if (!all(lengths(lapply(can, others, one)))) return(FALSE)
        open <- union(open, can)
      }
    }
    length(met) > 0L
  }
  taken(strict = TRUE) && (taken(strict = FALSE) || NA)
}

# What .pl_spoken_for() asks about the findings with the code of `f` and about the same
# columns. Each is called by the step that raised it, and there can be thousands, so
# what is said of one is kept.
.pl_of_a_kind <- function(f, mine, other, map, back) {
  key <- .pl_env_key(f$code, .pl_flag_cols(f))
  if (!is.null(mine$kinds[[key]])) return(mine$kinds[[key]])
  kind <- .pl_flag_keys(list(f), mine)$kind
  ours <- lapply(mine$keys, `[`, mine$keys$kind == kind)
  theirs <- lapply(other$keys, `[`, other$keys$kind == kind)
  step <- function(id, side) lapply(side$steps, `[`, match(id, side$steps$id))
  ours[c("title", "open")] <- step(ours$node, mine)[c("title", "open")]
  its_name <- function(side) {
    vapply(side$known[side$keys$kind == kind], .pl_has_its_name, logical(1L), side = side)
  }
  ours$its_name <- its_name(mine)
  theirs$its_name <- its_name(other)
  # The steps where the other run met with a problem, and which finding that is `of`.
  met <- step(unlist(theirs$met), other)
  met$of <- rep(theirs$raised, lengths(theirs$met))
  met <- lapply(met, `[`, !is.na(met$id))
  said <- new.env(hash = TRUE, parent = emptyenv())
  once <- function(what, id, answer) {
    key <- paste(what, id)
    if (is.null(said[[key]])) assign(key, answer, envir = said)
    said[[key]]
  }
  # The steps of the other run that speak for step `id`: the one that stands for it and,
  # unless that is the same table of the same file, and it is a known one, the ones that may.
  stands_for <- function(id) once("for", id, {
    file <- step(id, mine)$file
    one <- nzchar(file) && !startsWith(file, "<") && step(map[id], other)$file %in% file &&
      !isFALSE(.pl_same_table(mine, other, map, back, id, if (.pl_about_column(f)) f$columns, "there"))
    also <- .pl_may_stand_for(mine, other, map, back, id)
    c(map[id], names(also)[!one | is.na(also)])
  })
  # The findings of this run that have the name of finding `id` of the other: that of
  # the table where it was found, or of one where that run met with it again and which
  # this run's is asked about. In a loop the name says nothing, and nor does one that
  # may have gone on to another file (.pl_one_file()). Where a table was made of several, the
  # problem can have come with one of these, and this run has a finding about that.
  named <- function(id) once("named", id, {
    at <- lapply(met, `[`, met$of == id & !nzchar(met$turn))
    of <- theirs$raised == id & !nzchar(theirs$turn)
    is <- (ours$about %in% theirs$about[of & theirs$its_name] & ours$its_name) |
      paste(ours$about, map[ours$node]) %in% paste(theirs$about, theirs$node)[of]
    of_another <- function(k) {
      others <- ours$raised != ours$raised[[k]]
      if (any(ours$node[others] %in% names(tables(ours$raised[[k]])))) return(TRUE)
      by_name <- ours$title %in% setdiff(met$title[met$of != id], at$title)
      also <- unique(ours$node[by_name & others])
      length(also) > 0L && any(came_by(ours$node[[k]]) %in% unlist(lapply(also, came_by)))
    }
    for (k in which(!is & !nzchar(ours$turn) & ours$title %in% at$title)) {
      is[[k]] <- any(at$id %in% stands_for(ours$node[[k]])) && !of_another(k)
    }
    moved_on <- ours$open & vapply(ours$file, function(f) anyNA(.pl_one_file(f, at$file)), NA)
    unique(ours$raised[is & !nzchar(ours$turn) & !moved_on])
  })
  # The steps by which what finding `id` of a run is about came to its table, and the files that
  # it can be from. A table that was stacked or joined can have it from several.
  came_by <- function(id, run = "mine") once(paste("by", run), id, {
    .pl_came_by((if (run == "mine") mine else other)$x, id, if (.pl_about_column(f)) f$columns)
  })
  files_of <- function(id, run) once(paste("files", run), id, {
    side <- if (run == "mine") mine else other
    by <- came_by(id, run)
    first <- by[!vapply(by, function(id) any(.pl_inputs(side$x, id) %in% by), logical(1L))]
    unique(step(first, side)$file)
  })
  # The findings of the other run that finding `id` of this one can be. They are not known
  # to be in the data of two files, and the step that raised it is not known to do something
  # else than every step where the other run met with the problem. When that does not have to
  # hold (`strict`), an unexamined table further up is enough.
  above <- function(run, id) {
    side <- if (run == "mine") mine else other
    once(paste("above", run), id, {
      length(.pl_unseen_above(side, f, id)) > 0L || length(.pl_unseen_by_name(side, f, id)) > 0L
    })
  }
  can_be <- function(id, strict) once(paste("can be", strict), id, {
    a <- step(id, mine)
    one <- vapply(unique(met$of), function(of) {
      any(!outer(files_of(id, "mine"), files_of(of, "other"), .pl_one_file) %in% FALSE)
    }, logical(1L))
    is <- met$of %in% names(which(one))
    for (k in which(is)) {
      is[[k]] <- (!strict && (above("mine", id) || above("other", met$of[[k]]))) ||
        !isFALSE(.pl_alike(a, lapply(met, `[`, k)))
    }
    unique(met$of[is])
  })
  # The tables that finding `id` of a run can be about, the one where it was raised and those
  # further up that were not examined, each with what the columns are called there.
  tables <- function(id, run = "mine") once(paste("tables", run), id, {
    side <- if (run == "mine") mine else other
    out <- list()
    open <- stats::setNames(list(f$columns), id)
    while (length(open)) {
      out <- c(out, open[1L])
      f$columns <- open[[1L]]
      up <- .pl_unseen_above(side, f, names(open)[[1L]])
      open <- c(open[-1L], up[!names(up) %in% c(names(out), names(open))])
    }
    out
  })
  # Two findings of a run can be one problem when there is such a table that both can be about,
  # and they are (`strict`) when one of them is known to be about it. In this run that goes for
  # the file which such a table was read from too.
  one_problem <- function(id, to, run, strict) {
    keys <- if (run == "mine") ours else theirs
    from <- function(id, known) {
      at <- if (known) keys$node[keys$raised == id] else names(tables(id, run))
      if (run == "other") return(at)
      read <- !vapply(mine$x$nodes[at], function(n) is.null(n$file), logical(1L))
      files <- step(at[read], mine)$file
      c(at, files[nzchar(files) & !startsWith(files, "<")])
    }
    any(from(id, strict) %in% from(to, FALSE)) ||
      (strict && any(from(to, TRUE) %in% from(id, FALSE)))
  }
  # TRUE when a finding of this run may be about a table the other run did not look at.
  unseen <- function(id) once("unseen", id, {
    any(vapply(names(tables(id)), function(at) {
      f$columns <- tables(id)[[at]]
      to <- stands_for(at)
      "unasked" %in% .pl_ask_each(other, f, to[!is.na(to)], NULL, NULL)
    }, logical(1L)))
  })
  # TRUE when findings of a run are known to go by the names of their tables.
  has_name <- function(ids, run) {
    keys <- if (run == "mine") ours else theirs
    all(keys$its_name[keys$raised %in% ids])
  }
  known <- list(found_at = lapply(split(met$of, met$id), unique), named = named, can_be = can_be,
                one_problem = one_problem, unseen = unseen, has_name = has_name)
  assign(key, known, envir = mine$kinds)
  known
}

# What the other run says of a file that was written twice, when it is not known of it whether
# it was read before: it is then the same finding that a file which was read was written over.
# Which file it is stands in the title. Nothing when that run has to be asked at its steps.
.pl_of_a_source <- function(f, mine, other) {
  if (!identical(f$code, "written_twice") || !"raw_overwritten" %in% mine$paths) return(NULL)
  its <- unique(mine$files[names(mine$files) == sub("^[^`]*`(.*)`.*$", "\\1", f$title)])
  if (length(its) != 1L || startsWith(its, "<")) return(NULL)
  if (its %in% other$overwritten) return("there")
  if (sum(other$written == its) == 1L && "raw_overwritten" %in% other$paths) "unasked"
}

# What the run `other` says of `f`, a finding of the run `mine`: `there`,
# `clear` or `unasked`, or `no step`, which is `clear` for want of a step that
# could say anything else.
#
# A problem is raised where the audit first examined what it is about. It may
# have come in there, or in any table further up that was not examined. So the
# other run is asked about all of these, up every way, and says that the finding
# is new, or gone, when it found nothing in any of them.
#
# With each table goes what is known on the way to it, or on every way where
# there are several: the tables of the other run that are clear of the problem
# although that run did not look for it there (`clear`).
#
# `top` is the finding by the table that it goes by (.pl_as_in_full()).
.pl_answer <- function(f, mine, other, map, back, top = f) {
  keep_all <- if (length(f$node)) mine$x$nodes[[f$node]]$diag$keep_all
  f$class <- if (length(f$node)) mine$x$nodes[[f$node]]$class
  left <- .pl_left_out(mine, f, f$node)
  if (length(said <- .pl_of_a_source(f, mine, other))) return(said)
  keyed <- identical(f$code, "key_invalid")
  # Nothing is open between two such runs, and what cannot be told to be the same is
  # not, unless that is for want of a value in a call.
  in_full <- .pl_in_full(mine$x, other$x) && !any(mine$steps$hides, other$steps$hides)
  step <- function(side, id) lapply(side$steps, `[`, match(id, side$steps$id))
  about <- function(id, cols) .pl_env_key(id, paste(unlist(cols), collapse = "\r"))
  called_above <- function(x, up, id, cols) {
    vapply(unlist(cols), .pl_called_above, character(1L), x = x, up = up, id = id)
  }
  # Nothing was found at step `id` of the other run. That goes for a table it has
  # everything of too. And when this run has done the `same` there, it goes for all
  # the tables it was given: what got through here would have done so there.
  clear_above <- function(clear, id, cols, same) {
    if (!same && .pl_about_column(f) && .pl_saw_part(other$x, id, cols, f$code)) return(clear)
    open <- list(list(id = id, cols = unlist(cols)))
    while (length(open)) {
      at <- open[[1L]]
      open <- open[-1L]
      for (up in unique(c(.pl_inputs(other$x, at$id), if (same) .pl_may_be_of(other, at$id)))) {
        cols <- called_above(other$x, up, at$id, at$cols)
        if (anyNA(cols) || about(up, cols) %in% clear) next
        if (!same && !.pl_holds(other$x, at$id, up, at$cols, f$code)) next
        clear <- c(clear, about(up, cols))
        open[[length(open) + 1L]] <- list(id = up, cols = cols)
      }
      same <- FALSE
    }
    clear
  }
  # What a step did is on record with its call or, when that is no more than its
  # verb, with the statement: it is the same if the other script has it too, gave
  # it the same tables, as they were then, and defines the same functions. Which
  # turn of a loop is which is known by their order alone. Where one of the runs
  # left something unexamined, rows that nobody has looked at may have been left
  # out, and both have to have done that by the same rule.
  given <- function(side, id) {
    at <- match(id, side$steps$id)
    before <- replace(side$steps$title, !side$steps$named, NA)[seq_len(at - 1L)]
    ago <- match(.pl_names_in(side$steps$code[[at]]), rev(before))
    c(unname(.pl_inputs(side$x, id)), side$steps$id[at - ago[!is.na(ago)]])
  }
  does_same <- function(id, to) {
    a <- step(mine, id)
    b <- step(other, to)
    told <- .pl_tells(b$call) ||
      (nzchar(a$code) && a$code == b$code && setequal(mine$defines, other$defines) &&
         identical(unname(map[given(mine, id)]), given(other, to)))
    !a$in_turns && !b$in_turns && told && isTRUE(.pl_alike(b, a)) &&
      (in_full || isTRUE(.pl_rule(mine$x, id) == .pl_rule(other$x, to)))
  }
  # What is said at the steps `ids` of the other run, `same` telling whether each
  # speaks of the same table.
  ask <- function(ids, cols, clear, same = TRUE, left = NULL) {
    f$columns <- cols
    if (in_full) same <- same %in% TRUE
    said <- .pl_ask_each(other, f, ids, left, keep_all)
    said[said == "unasked" & about(ids, cols) %in% clear] <- "clear"
    found <- which(said == "there")
    if (length(found)) {
      another <- .pl_of_another(ids[found], f, mine, other, map, back)
      said[found[is.na(another)]] <- "unasked"
      said[found[another %in% TRUE]] <- "no step"
    }
    said[same %in% FALSE] <- "no step"
    replace(said, is.na(same) & said == "there", "unasked")
  }
  # The versions of the table of step `id` in the other run that can say something
  # when none stands for this one, and whether each is of the same file. The
  # declared key of a plain copy goes with the version it is a copy of. And what
  # takes more than a value or two can have been there before a step left rows out,
  # and is then found without that step.
  #
  # A declared key is looked at in the table that has the name, and of a loop that
  # is the last one. When this turn was not the last one of the other run, it did
  # not look at the key there.
  versions <- function(id, cols) {
    a <- step(mine, id)
    b <- other$steps
    any_turn <- keyed && nzchar(a$turn) && a$turn %in% b$turn
    one <- replace(.pl_one_turn(a, b), any_turn, TRUE)
    of <- stats::setNames(one, b$id)[b$title == a$title & !one %in% FALSE]
    if (keyed) {
      called <- .pl_key_names(mine$x$nodes[[id]], unlist(cols))
      of[vapply(names(of), function(to) {
        any(.pl_key_names(other$x$nodes[[to]], unlist(cols)) %in% called)
      }, logical(1L))]
    } else if (.pl_about_column(f) && !f$code %in% c(.pl_one_value, .pl_two_values) &&
                 .pl_only_given(mine$x, id, cols)) {
      of
    }
  }
  # What is said about the table of step `id`, and the steps that say it is clear, or
  # that the problem was there.
  ask_about <- function(id, cols, clear, left) {
    to <- unname(map[id])
    # Two runs that examined everything would both have it by this name, unless it was
    # only handed on to this table, and is raised further up.
    title <- mine$steps$title[match(id, mine$steps$id)]
    here <- list(code = f$code, node = id, table = title, columns = cols)
    if (.pl_known_by_name(here, mine, other)) {
      f$columns <- cols
      handed_on <- .pl_about_column(f) && .pl_hands_on(mine$x, id, cols, f$code) &&
        length(.pl_unseen_above(mine, f, id)) > 0L
      if (!handed_on) return(list(said = "there"))
    }
    also <- .pl_may_stand_for(mine, other, map, back, id)
    said <- "no step"
    if (!is.na(to) && !to %in% names(also)) {
      said <- ask(to, cols, clear, left = left)
      if (said != "no step") {
        same <- .pl_same_table(mine, other, map, back, id, if (.pl_about_column(f)) cols, said)
        said <- if (is.na(same) && said == "clear") "no step" else ask(to, cols, clear, same, left)
      }
    }
    own <- said
    # Where it is not known which read the table goes back to (NA), it is not
    # enough that nothing was found in one of those it may be.
    if (said == "clear") also <- also[is.na(also)]
    if (said %in% c("clear", "no step") && length(also)) {
      one <- to[said == "clear"]
      to <- names(also)
      said <- ask(to, cols, clear, also, left)
      if ("there" %in% said) return(list(said = "there", at = to[said == "there"]))
      # As in .pl_same_table(), that nothing was found in a table which was made in
      # another way says nothing. Of one that may be the table or not (NA) that is
      # not known.
      col <- if (.pl_about_column(f)) cols
      for (k in which(said == "clear" & !is.na(also))) {
        if (isTRUE(.pl_parts(other, mine, to[[k]], id, col))) said[[k]] <- "no step"
      }
      to <- c(one, to)
      said <- c(rep("clear", length(one)), said)
    }
    if (all(said == "no step") && length(of <- versions(id, cols))) {
      to <- names(of)
      said <- ask(to, cols, clear, of, left)
    }
    out <- intersect(c("there", "unasked", "clear", "no step"), said)[[1L]]
    # It did not look at a step that it never got to.
    if (out %in% c("clear", "no step") && .pl_out_of_sight(mine, id, map[id], own)) out <- "unasked"
    list(said = out, by = to[said == "clear"], at = to[said == "there"])
  }

  its <- f$columns
  name <- unlist(its)
  first <- NULL
  at_top <- ""
  ways <- character()
  open <- list()
  # The tables to ask about by the name of the column alone, if no way leads to them.
  by_name <- list()
  # Those further up that no step of the other run stands for.
  alone <- list()
  asked <- character()
  # `key_of` is given for a table that lies between two versions of one with a
  # declared key. There is nothing to ask about it, but it is on the way.
  go_to <- function(id, cols, said, clear, key_of = NULL) {
    key <- .pl_env_key(said, about(id, cols))
    if (!is.null(met <- open[[key]])) clear <- intersect(clear, met$clear)
    open[[key]] <<- list(id = id, cols = cols, said = said, clear = clear, key_of = key_of)
  }
  if (length(f$node)) go_to(f$node, f$columns, "clear", character())
  repeat {
    if (!length(open)) {
      for (one in by_name[!names(by_name) %in% asked]) go_to(one$id, one$cols, one$said, one$clear)
      by_name <- list()
      if (!length(open)) break
    }
    # The last step first: a table is then asked about once, after every way to it.
    k <- which.max(match(vapply(open, `[[`, "", "id"), names(mine$x$nodes)))
    at <- open[[k]]
    open <- open[-k]
    asked <- c(asked, about(at$id, at$cols))
    if (is.null(at$key_of)) {
      answer <- ask_about(at$id, at$cols, at$clear, if (is.null(first)) left)
      first <- first %||% answer$said
      if (at$id == top$node) at_top <- answer$said
      if (answer$said == "no step" && at$id != f$node) alone <- c(alone, list(at))
      # What is known to have come with a table further up goes by the name of that one.
      f$columns <- at$cols
      if (answer$said == "there" && !length(.pl_came_with(mine, f, at$id))) {
        # With another name it would have been raised once more, and be another finding.
        if (.pl_about_column(f) && !identical(unlist(at$cols), name)) {
          ways <- c(ways, "unasked")
          next
        }
        # With the same data as in the very table that has it there, the table of this run has
        # it too, and it is not new.
        to <- unname(map[at$id])
        if (length(ways) && "there" %in% .pl_ask_each(other, f, to, NULL, keep_all) &&
              .pl_same_data(mine, other, map, at$id, at$cols)) return("there")
        another <- vapply(answer$at, .pl_may_be_of_another_file, logical(1L),
                          f = replace(f, "node", at$id), mine = mine, other = other)
        ways <- c(ways, if (length(another) && all(another)) "unasked" else "there")
        next
      }
      up <- .pl_unseen_above(mine, f, at$id)
      named <- .pl_unseen_by_name(mine, f, at$id)
      if (!length(up) && (answer$said == "no step" || .pl_unpacks(mine$x, at$id))) {
        up <- named
        named <- list()
      }
      # It may have come with a table which the step was given and the audit could
      # not tell, unless nothing was found in the other run where that was stacked
      # with others, nor left open in one that has the name.
      if ((keyed || .pl_about_column(f)) && .pl_came_untold(mine, other, f, at$id) &&
            !(answer$said == "clear" &&
                all(vapply(answer$by, .pl_stacks_whole, logical(1L), x = other$x)) &&
                !.pl_open_by_name(other, f, mine$steps$title[match(at$id, mine$steps$id)], answer$by))) {
        at$said <- "unasked"
      }
      # What only hands on what it was given is no place for it to have come in. But
      # in the table it was found in, the other run may have it from elsewhere.
      if (answer$said == "unasked" &&
            (at$id == f$node || !length(up) || !.pl_hands_on(mine$x, at$id, at$cols, f$code))) {
        at$said <- "unasked"
      }
      # When the step may have made what was found, this is one of the ways.
      if (!length(up) || (.pl_about_column(f) && .pl_may_make(mine$x, at$id, at$cols, f$code))) {
        ways <- c(ways, at$said)
      }
      if (!length(up) && !length(named)) next
      by <- answer$by
    } else {
      by <- unname(map[at$id])
      by <- by[about(by, at$cols) %in% at$clear]
    }
    for (one in by) at$clear <- clear_above(at$clear, one, at$cols, does_same(at$id, one))
    if (keyed) {
      tables <- as.character(at$key_of %||% .pl_key_names(mine$x$nodes[[at$id]], unlist(at$cols)))
      for (id in unique(.pl_inputs(mine$x, at$id))) {
        if (!any(.pl_key_names(mine$x$nodes[[id]], unlist(f$columns)) %in% tables)) {
          cols <- called_above(mine$x, id, at$id, at$cols)
          go_to(id, ifelse(is.na(cols), unlist(at$cols), cols), at$said, at$clear, tables)
        } else if (length(.pl_left_out(mine, f, id))) {
          go_to(id, f$columns, at$said, at$clear)
        }
      }
    } else {
      for (id in names(up)) go_to(id, up[[id]], at$said, at$clear)
      for (id in names(named)) {
        key <- about(id, named[[id]])
        clear <- if (is.null(by_name[[key]])) at$clear else intersect(at$clear, by_name[[key]]$clear)
        by_name[[key]] <- list(id = id, cols = named[[id]], said = at$said, clear = clear)
      }
    }
  }
  f$columns <- its
  # Where the ways lead to different answers, as from two tables that were
  # stacked, it is not known which one the problem came by.
  if (length(ways)) {
    said <- if (length(unique(ways)) == 1L) ways[[1L]] else "unasked"
    if (said != "clear") return(said)
  }
  no_step <- !length(f$node) || first == "no step"
  # A step without a name is a part of the making of the table it leads to. When the finding
  # goes by such a step, and the other run has none but made this table from the same file, what
  # it says of the table goes for the step, if the problem is still there at the end.
  if (at_top == "no step" && isFALSE(step(mine, top$node)$named)) {
    a <- step(mine, top$node)
    to <- unname(map[unlist(top$also_at)])
    b <- step(other, to[!is.na(to)])
    same <- b$title == a$table & .pl_one_file(a$file, b$file)
    said <- intersect(c("there", "unasked"), ask(b$id, f$columns, character(), same))
    if (length(said)) return(said[[1L]])
  }
  # With no step to ask, the name says which tables of the other run it may be about: the
  # one that stands for the table as it was before this step, and what became of that. It
  # is open for one that was not looked at, unless this run looked and has the same data,
  # and for one that has the problem from a table which may have had this name.
  open_by_name <- function(id, cols, clear) {
    f$columns <- cols
    a <- step(mine, id)
    called <- function(side) {
      one <- .pl_one_turn(a, side$steps)
      stats::setNames(one, side$steps$id)[side$steps$title == a$title & !one %in% FALSE]
    }
    before <- intersect(names(called(mine)), mine$steps$id[seq_len(match(id, mine$steps$id) - 1L)])
    one <- called(other)
    from <- match(map[rev(before)], names(one))
    one <- one[seq_along(one) >= c(from[!is.na(from)], 1L)[[1L]]]
    if (!length(one)) return(FALSE)
    of <- names(one)
    said <- ask(of, cols, clear, one)
    for (to in of[said == "there"]) {
      f$node <- other$found[[.pl_env_key(to, f$code, .pl_flag_cols(f))]] %||% to
      if (!.pl_has_its_name(f, other)) return(TRUE)
    }
    any(vapply(unname(back[of[said == "unasked"]]), function(id) {
      is.na(id) || .pl_ask(mine, f, id, keep_all = keep_all) != "clear" ||
        !.pl_same_data(mine, other, map, id, cols)
    }, logical(1L)))
  }
  if (any(vapply(alone, function(at) open_by_name(at$id, at$cols, at$clear), logical(1L)))) {
    return("unasked")
  }
  # A finding about the run as a whole, or about a table it did not follow, or
  # one in the data of a file whose read stopped there.
  file <- if (length(f$node)) mine$steps$file[match(f$node, mine$steps$id)]
  if ((no_step && (length(.pl_left_out(other, f)) > 0L || .pl_not_followed(f, mine, other) ||
                     .pl_cut_off(other, file) ||
                     (length(f$node) && open_by_name(f$node, f$columns, character())))) ||
        .pl_of_unfollowed(f, mine, other, map, back) ||
        any(.pl_said_at(f, mine, other, map) %in% mine$missed)) return("unasked")
  # Where a run stopped, one about a statement is told by that alone.
  if (no_step && (length(f$node) || is.null(mine$missed))) "no step" else "clear"
}

# The steps of the run `other` that may stand for step `id` of the run `mine`
# when what the one that does (`map`) says is no answer: for each of them, as in
# .pl_same_table(), whether it speaks of the same data. It may be
#
#   the same step done once more, or a second read of the file into the table;
#   one that makes the table of that name, and stands for one that does not;
#   any that does the same to the data of a file that may be the same one, when it is
#   not known that the other run has read this one (`open`). This can be the very one
#   that stands for step `id`;
#   any that does the same but for a value which one of the runs did not read.
#
# Otherwise the file a table comes from says which it is, whatever its name.
.pl_may_stand_for <- function(mine, other, map, back, id) {
  a <- lapply(mine$steps, `[`, match(id, mine$steps$id))
  b <- other$steps
  if (is.na(a$id)) return(logical())
  p <- lapply(b, `[`, match(map[id], b$id))
  title <- b$title == a$title
  alike <- b$op == a$op & b$call == a$call
  reads <- b$reads & a$reads
  named <- title & !mine$steps$title[match(back[b$id], mine$steps$id)] %in% a$title
  one <- .pl_one_file(a$file, b$file)
  # A table is known by its name, and what is read into it once more by the file.
  same <- ifelse(title & (named | !reads), .pl_one_turn(a, b), one)
  # Another file of which it is not known says nothing next to the one that is known.
  told <- .pl_one_file(a$file, p$file) %in% TRUE
  may <- ((title & (alike | reads)) | named) & !b$id %in% map[id] & !(told & is.na(same))
  open <- a$open & is.na(one) & !told
  same[open] <- NA
  may <- ifelse(open, .pl_does_it(a, b, p), may)
  by_value <- (a$hides | b$hides) & nzchar(a$shape) & b$op == a$op & b$shape == a$shape &
    !one %in% FALSE & !b$id %in% map[id] & !named
  same[by_value] <- NA
  may <- may | by_value
  stats::setNames(same[may], b$id[may])
}

# TRUE for each of the steps `b` of one run that do what step `a` of the other does, whatever
# table they do it to, or what the one that stands for it (`p`) does.
.pl_does_it <- function(a, b, p) {
  title <- b$title == a$title
  (b$reads & a$reads) | (b$op == a$op & b$call == a$call) |
    (b$op == a$op & (title | (nzchar(a$does) & b$does == a$does))) |
    (b$op == p$op & b$call == p$call) %in% TRUE
}

# TRUE when finding `f` at step `id` of the run `mine` may have come with a table that
# the step was given and that is not on record, such as one of a list written as a
# call, `bind_rows(list(a, b))`: the run `other` has one where it was not looked for.
# It may also be one where the other run found the same: any, when it was not followed
# at all, and else one that goes by another name in this run, if that did not look at all.
.pl_came_untold <- function(mine, other, f, id) {
  node <- mine$x$nodes[[id]]
  lost <- .pl_all_unsaid(node)
  if (!lost && !isTRUE(node$inputs_omitted > 0L)) return(FALSE)
  unseen <- function(side) {
    left <- unlist(unname(side$left), recursive = FALSE)
    any(vapply(left, .pl_covers, logical(1L), f = f))
  }
  if (unseen(other)) return(TRUE)
  if (!lost) return(unseen(mine) && .pl_had_it_elsewhere(f, mine, other))
  any(other$keys$kind == .pl_flag_keys(list(f), mine)$kind) ||
    any(vapply(other$lost, function(u) identical(u$kind, "table"), logical(1L)))
}

# TRUE when the run `other` found what `f` is about in a table by a name that the run
# `mine` does not have, which may be another name of the one that `f` is about.
.pl_had_it_elsewhere <- function(f, mine, other) {
  at <- other$keys$node[other$keys$kind == .pl_flag_keys(list(f), mine)$kind]
  !all(other$steps$title[match(at, other$steps$id)] %in% mine$steps$title)
}

# The steps at which a run did not look for finding `f`.
.pl_open_at <- function(side, f) {
  names(side$left)[vapply(side$left, function(records) {
    any(vapply(records, .pl_covers, logical(1L), f = f))
  }, logical(1L))]
}

# TRUE when a run did not look for finding `f` in a table of the name `title`, other than
# those of the steps `but`: by its name, what was found in that one would be the same.
.pl_open_by_name <- function(side, f, title, but) {
  title %in% side$steps$title[side$steps$id %in% setdiff(.pl_open_at(side, f), but)]
}

# TRUE when the table that finding `f` of the run `mine` is about may be one of
# those that the run `other` did not follow, or one that goes by another name there, when
# it is `mine` that does not know what the table was made of. It is none of them when
# the other run has one by its name.
.pl_not_followed <- function(f, mine, other) {
  at <- match(f$node %||% NA_character_, mine$steps$id)
  if (is.na(at)) return(FALSE)
  named <- nzchar(mine$steps$table[[at]]) && mine$steps$title[[at]] %in% other$steps$title
  lost <- mine$steps$lost[[mine$steps$root[[at]]]]
  !named && (other$adrift || (lost && .pl_had_it_elsewhere(f, mine, other)))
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

# TRUE when the read of `file`, or of one that may be it, stopped in a run.
.pl_cut_off <- function(side, file) {
  if (!length(file) || is.na(file) || !nzchar(file)) return(FALSE)
  one <- .pl_one_file(file, side$cut_off)
  any(one %in% TRUE) || (anyNA(one) && !file %in% side$steps$file)
}

# The two sides, with the `turn` of each step: the file its data comes from when
# it is a step of a loop over files, and "" when it is not. In such a loop one
# name stands for another table in every turn, and does not say which of them a
# finding is about. What is made of them after the loop is known by its name. Steps
# with one verb that lead to no table are told apart by the file as well, in a loop
# or not.
#
# A name in angle brackets does not say which file it is (.pl_called_files()), and
# what comes from there has no turn, unless the path was not read: then each read can
# be of another file, and it is not known which turn is which.
#
# A statement that does what a loop does once more, after it, has a `turn` as
# well, for its step has the call of theirs. In `loop` it has none.
#
# Where a run stopped, a loop may have had one turn in each run, with different ones of
# the files that `both` of them have.
.pl_turns <- function(now, then, both = NULL) {
  sides <- list(now = now, then = then)
  steps <- lapply(sides, function(side) {
    at <- side$steps
    at$its <- ifelse(at$file == "<unread>", paste(at$file, at$root), at$file)
    at
  })
  does <- lapply(steps, function(at) paste(at$op, at$call, sep = "\r"))
  # Tables that each have a name of their own are told apart by it. In a loop
  # the step has one name in all the turns, or a name in the last one only.
  unnamed <- unlist(Map(function(at, what) what[!at$named], steps, does))
  does <- Map(function(at, what) {
    paste(what, replace(at$title, what %in% unnamed, ""), sep = "\r")
  }, steps, does)
  # What is done more than once in one run, to the data of more than one file.
  several <- function(what, file) what[duplicated(what) & !duplicated(paste(what, file, sep = "\r"))]
  looped <- unlist(Map(function(at, what) several(what, at$its), steps, does))
  its <- c(steps$now$its, steps$then$its)
  looped <- c(looped, several(unlist(does)[its %in% both], its[its %in% both]))
  # A step that leads to no table goes by its verb, however its call is written.
  bare <- lapply(steps, function(at) !at$named & !nzchar(at$table))
  verbs <- unlist(Map(function(at, of) several(at$op[of], at$its[of]), steps, bare))
  Map(function(side, at, what, bare) {
    turn <- replace(at$file, (!what %in% looped & !(bare & at$op %in% verbs)) |
                      (startsWith(at$file, "<") & at$file != "<unread>"), "")
    side$steps$turn <- turn
    call <- replace(paste(at$op, at$call, sep = "\r"), !nzchar(turn), NA)
    by <- paste(call, at$stmt, sep = "\r")
    its <- replace(at$its, !nzchar(turn), "")
    of_loop <- by %in% by[duplicated(by) & !duplicated(paste(by, its, sep = "\r"))]
    side$steps$open[!nzchar(turn) & of_loop[at$root]] <- FALSE
    side$steps$loop <- replace(turn, !of_loop & call %in% call[of_loop], "")
    side$steps$by_loop <- of_loop
    side
  }, sides, steps, does, bare)
}

# What the findings `fs` of a run (`side`) are known by: the code, the name of the
# table and the columns, and the turn and the file of the step. With them, what they
# are apart from the table, the step, the one that raised them, which is further down
# when the problem is known to have come with this table (.pl_as_in_full()), and all the
# steps where the run met with it. An error is known by the statement it stopped.
.pl_flag_keys <- function(fs, side) {
  text <- function(f) vapply(fs, function(x) f(x) %||% "", character(1L))
  step <- match(text(function(f) f$node), side$steps$id)
  of_step <- lapply(side$steps[c("turn", "file")], function(x) replace(x[step], is.na(step), ""))
  stopped <- function(f) if (startsWith(f$code, "error")) stats::na.omit(side$errors[f$stmt])
  c(list(about = text(function(f) {
    paste(c(f$code, .pl_unversioned(f$table), .pl_flag_cols(f), stopped(f)), collapse = "\r")
  }),
         kind = text(function(f) paste(f$code, .pl_flag_cols(f), sep = "\r")),
         node = text(function(f) f$node), raised = text(function(f) f$raised %||% f$node),
         met = lapply(fs, function(f) unlist(c(f$node, f$also_at)))),
    of_step)
}

# TRUE when steps of one name are not told apart by the files their data is from, and NA
# when it is not known whether that is one file. It takes a turn: what is made after a loop
# in both runs is known by its name, whichever file came last.
.pl_one_turn <- function(a, b) {
  file <- function(at) replace(at$file, startsWith(at$file, "<") & at$file != "<unread>", "")
  one <- .pl_one_file(file(a), file(b))
  by_name <- (!nzchar(a$turn) & !nzchar(b$turn)) | !nzchar(file(a)) | !nzchar(file(b))
  replace(one, by_name, TRUE)
}

# TRUE for each finding that is among the `known` ones, by what they are known by
# (.pl_flag_keys()).
.pl_among <- function(keys, known) {
  vapply(seq_along(keys$about), function(i) {
    same <- known$about == keys$about[[i]]
    any(same) && any(.pl_one_turn(lapply(keys, `[`, i), lapply(known, `[`, same)) %in% TRUE)
  }, logical(1L))
}

# The findings of an earlier run. An audit saved by an earlier version does not
# say of a problem in a column where it was met again, nor at which statement a
# finding without a table was. The rules read nothing but what an audit has on
# record, so they are asked once more, and what they say of such a finding goes
# with it.
.pl_old_flags <- function(x) {
  flags <- Filter(function(f) !identical(f$area, "drift"), x$flags)
  silent <- vapply(flags, function(f) {
    identical(.pl_basis(f), "column") && is.null(f$also_at)
  }, logical(1L))
  loose <- vapply(flags, function(f) {
    is.null(f$stmt) && (is.null(f$node) || identical(f$area, "files")) && f$code != "absolute_paths"
  }, logical(1L))
  if (!any(silent | loose)) return(flags)
  x$drift <- NULL
  again <- tryCatch(.pl_flags(x), error = function(e) list())
  key <- function(fs) {
    vapply(fs, function(f) {
      paste(f$node, f$code, .pl_flag_cols(f), if (is.null(f$node)) f$title, sep = "\r")
    }, character(1L))
  }
  at <- match(key(flags), key(again))
  for (i in which(!is.na(at))) {
    if (silent[[i]]) flags[[i]]$also_at <- again[[at[[i]]]]$also_at
    flags[[i]]$stmt <- again[[at[[i]]]]$stmt
  }
  flags
}

# Which findings are new since the earlier run, and which are gone.
.pl_mark_new <- function(x, baseline) {
  flags <- x$flags
  mine <- vapply(flags, function(f) !identical(f$area, "drift"), logical(1L))
  old <- .pl_old_flags(baseline)
  sides <- .pl_sides(x, baseline, flags[mine], old)
  now <- sides$now
  then <- sides$then
  now$keys <- .pl_flag_keys(now$known, now)
  then$keys <- .pl_flag_keys(then$known, then)

  said <- .pl_answers(flags[mine], now, then, now$map, then$map)
  for (i in seq_along(flags)) flags[[i]]$new <- FALSE
  for (i in seq_along(said)) {
    at <- which(mine)[[i]]
    if (said[[i]] == "unasked") flags[[at]]$not_checked_before <- TRUE
    flags[[at]]$new <- said[[i]] == "clear"
  }

  said <- .pl_answers(old, then, now, then$map, now$map)
  told <- vapply(old, function(g) !identical(g$severity, "info"), logical(1L))
  brief <- function(fs) lapply(fs, function(f) f[c("severity", "title", "where", "table")])
  list(flags = flags, resolved = brief(old[told & said == "clear"]),
       unconfirmed = brief(old[told & said == "unasked"]))
}

# TRUE when finding `f` of the run `mine` is known by its name (.pl_flag_keys()) in the
# run `other`: a problem has the name of the table where it was first met with, and that
# is the same one in two runs that looked everywhere. It says nothing where one of them
# may have the problem from a table by another name (.pl_has_its_name()), nor when the file
# may be another one now and the one that had this name has the problem in another table.
.pl_known_by_name <- function(f, mine, other) {
  key <- .pl_flag_keys(list(f), mine)
  same <- which(other$keys$about == key$about)
  same <- same[.pl_one_turn(key, lapply(other$keys, `[`, same)) %in% TRUE]
  # One found further down than in a table of this name, which was not looked at, has it too.
  has_it <- mine$keys$raised[mine$keys$about == key$about]
  others <- mine$keys$file[mine$keys$kind == key$kind & !mine$keys$raised %in% has_it]
  same <- same[!vapply(other$keys$file[same], function(file) {
    is.na(.pl_one_file(file, key$file)) && any(.pl_one_file(file, others) %in% TRUE)
  }, logical(1L))]
  length(same) > 0L && .pl_has_its_name(f, mine) &&
    any(vapply(other$known[same], .pl_has_its_name, logical(1L), side = other))
}

# TRUE when a run would have finding `f` by the name of the same table if it had looked at
# every one: it did look at those further up that have another name, or the problem did
# not come with them. A step without a name is a part of the making of the table that it
# leads to, unless it is known by its file.
.pl_has_its_name <- function(f, side) {
  steps <- side$steps
  at <- match(f$node %||% NA_character_, steps$id)
  if (is.na(at) || !length(side$left)) return(TRUE)
  name <- function(at) {
    by_file <- nzchar(steps$turn[at]) | (nzchar(steps$file[at]) & !startsWith(steps$file[at], "<"))
    .pl_unversioned(ifelse(steps$named[at] | by_file, steps$title[at], steps$table[at]))
  }
  all(name(match(.pl_may_come_with(f, side), steps$id)) == name(at))
}

# The tables further up that finding `f` of a run may have come with and that were not
# examined there. A column by another name is another finding, and this one would be there
# as well.
.pl_may_come_with <- function(f, side) {
  met <- character()
  open <- f$node
  while (length(open)) {
    up <- .pl_unseen_above(side, f, open[[1L]])
    up <- names(up)[vapply(up, setequal, logical(1L), unlist(f$columns))]
    met <- c(met, open[[1L]])
    open <- setdiff(c(open[-1L], up), met)
  }
  met[-1L]
}

# TRUE when finding `f`, which the run `other` has at its step `to` as well, may have come
# with a table that goes by its file (.pl_turns()), and none of these is known to be a file
# that the table of that step was made from. It may then be another finding in a run that
# looks at every table.
.pl_may_be_of_another_file <- function(f, mine, other, to) {
  if (!.pl_about_column(f) || !any(nzchar(mine$steps$turn))) return(FALSE)
  at <- function(side, ids) lapply(side$steps, `[`, match(ids, side$steps$id))
  up <- .pl_may_come_with(f, mine)
  if (length(up)) up <- intersect(up, .pl_came_by(mine$x, f$node, f$columns))
  up <- at(mine, up)
  if (!any(nzchar(up$turn))) return(FALSE)
  theirs <- at(other, .pl_came_by(other$x, to, f$columns))
  !any(vapply(which(nzchar(up$turn)), function(k) {
    one <- .pl_one_turn(lapply(up, `[`, k), theirs)
    any(theirs$title == up$title[[k]] & one %in% TRUE)
  }, logical(1L)))
}

# What the run `other` says of each of the findings `fs` of the run `mine`: `there`,
# `clear` or `unasked` (.pl_answer()). They are known by the tables where a run that looks
# at every one would have raised them, and are asked about from the steps that did.
#
# Findings known by the same (.pl_flag_keys()) are one finding, raised at each step
# where the problem was met with. What the other run says of one of these steps goes for
# that step: it had the problem there, found nothing, or did not look. Where it has no
# such step, the finding is known already when it had the problem at another one, and
# not known to be new, or gone, when it did not look for it there.
.pl_answers <- function(fs, mine, other, map, back) {
  keys <- lapply(mine$keys, `[`, seq_along(fs))
  known <- other$keys
  said <- rep("there", length(fs))
  named <- .pl_among(keys, known)
  # It is the same at the very step that stands for this one, or by a name that both runs
  # have to have it by.
  of <- function(side, ids) lapply(side$steps, `[`, match(ids, side$steps$id))
  sure <- paste(keys$about, map[keys$node]) %in% paste(known$about, known$node) &
    !is.na(.pl_one_turn(of(mine, keys$node), of(other, map[keys$node])))
  sure[sure] <- !vapply(mine$known[which(sure)], function(f) {
    .pl_may_be_of_another_file(f, mine, other, unname(map[f$node]))
  }, logical(1L))
  sure[named & !sure] <- vapply(mine$known[which(named & !sure)], .pl_known_by_name, logical(1L),
                                mine, other)
  open <- !(named & sure)
  said[open] <- vapply(which(open), function(i) {
    .pl_answer(fs[[i]], mine, other, map, back, mine$known[[i]])
  }, character(1L))
  # The other run had it in a table of that name, and this run has one more by it, which it
  # did not look at. The audit does not know this table to be made of that one, but it may be.
  for (i in which(named & said == "clear")) {
    f <- mine$known[[i]]
    at <- setdiff(.pl_open_at(mine, f), c(f$node, .pl_upstream(mine$x, f$node)))
    title <- mine$steps$title[match(at, mine$steps$id)]
    if (.pl_unversioned(f$table) %in% .pl_unversioned(title)) said[[i]] <- "unasked"
  }
  one_that <- function(what) .pl_among(keys, lapply(keys, `[`, said == what))
  said[said == "no step" & one_that("there")] <- "there"
  said[said == "no step" & (named | one_that("unasked"))] <- "unasked"
  replace(said, said == "no step", "clear")
}
