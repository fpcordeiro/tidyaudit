# Pipeline audit: flags.
#
# Rules read only what the tracer recorded (profiles, changes and operation
# diagnostics), never the data, so they can be re-run, re-tuned and tested
# without re-running a pipeline.
#
# A flag is a prompt to look, not a verdict. Three things are kept apart:
#   flags     something in the data or the code deserves a look
#   coverage  something the audit could not see, so silence proves nothing
#   outputs   what leaves the pipeline, and which flags sit upstream of it

# Areas a flag can belong to. They organise the report; nothing depends on
# their order.
.pl_areas <- list(
  list(id = "joins",   title = "Joins",
       checks = "Relationship, match rates, repeated matches and key quality of every join."),
  list(id = "keys",    title = "Keys and duplicates",
       checks = "Declared keys, identifiers that are almost unique, repeated rows."),
  list(id = "rows",    title = "Dropped rows",
       checks = "Filters and other steps that remove rows, and results left empty."),
  list(id = "missing", title = "Missing values",
       checks = "Steps that introduce, drop, fill or silently skip missing values."),
  list(id = "types",   title = "Types and parsing",
       checks = "Guessed column types, values lost in conversion, numbers and dates stored as text."),
  list(id = "values",  title = "Values and categories",
       checks = "Categories written more than one way, placeholder values, impossible dates."),
  list(id = "files",   title = "Files and outputs",
       checks = "What was read and written, and inputs that were overwritten."),
  list(id = "drift",   title = "Changes since the last run",
       checks = "Schema, row counts, categories and missing rates against an earlier run."),
  list(id = "repro",   title = "Reproducibility",
       checks = "Unseeded random draws, working-directory changes, absolute paths."),
  list(id = "run",     title = "Run",
       checks = "Errors and warnings raised while the pipeline ran.")
)

# A count, written out. What stands where a count was not taken is no count,
# and is never written as one (pipeline-gate.R).
.pl_n <- function(x) {
  if (.pl_is_unexamined(x)) .pl_stop_unexamined(x)
  format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
}

.pl_pct <- function(x, digits = 1L) {
  if (is.null(x) || is.na(x)) return("?")
  if (x > 0 && x < 0.001) return("<0.1%")
  paste0(formatC(100 * x, format = "f", digits = digits), "%")
}

.pl_num <- function(x) {
  if (is.null(x) || is.na(x)) return("?")
  if (abs(x) >= 1e15 || (abs(x) > 0 && abs(x) < 1e-4)) return(format(x, digits = 4))
  format(round(x, if (abs(x) >= 100) 0L else 2L), big.mark = ",",
         scientific = FALSE, trim = TRUE)
}

# A count of rows taken from column profile `p`. In a column too long to read
# in full it was scaled up from a sample, and is given as the estimate it is.
.pl_n_rows <- function(p, n) {
  if (!isTRUE(p$approx)) return(.pl_n(n))
  paste("about", .pl_n(signif(n, 3L)))
}

# A count of distinct things found in profile `p`: a sample can only miss some.
.pl_n_found <- function(p, n) {
  if (isTRUE(p$approx)) paste("at least", .pl_n(n)) else .pl_n(n)
}

.pl_cols_text <- function(cols, max = 4L) {
  cols <- paste0("`", cols, "`")
  if (length(cols) > max) {
    cols <- c(utils::head(cols, max), paste0("+", length(cols) - max, " more"))
  }
  paste(cols, collapse = ", ")
}

.pl_quote_vals <- function(x) paste(encodeString(as.character(x), quote = '"'), collapse = ", ")

.pl_s <- function(n) if (isTRUE(n == 1)) "" else "s"

# How a sentence names a step: by its verb, with `after` behind it. One that is
# no verb, such as `d[d$v > 1, ]` or `d$v <- 1`, goes by the table that it made.
.pl_step_called <- function(node, after = "") {
  if (!node$op %in% c("source", "modify", "untracked", "assign")) return(paste0(node$op, after))
  if (is.null(node$name)) "a step" else paste0("the step that made `", node$name, "`")
}

.pl_stmt_where <- function(x, st) {
  if (is.null(st)) return("")
  sc <- x$scripts[[st$script %||% ""]]
  .pl_place(if (is.null(sc)) "" else sc$name, st$line1)
}

# Tables read from a file descend from whatever wrote that file earlier in the
# run. Recording that lets lineage cross from one script into the next.
.pl_via_file <- function(x) {
  via <- list()
  writers <- list()
  for (io in x$io) {
    if (identical(io$type, "write")) {
      # A write replaces what the file held, unless it adds to it, or may have.
      keeps <- isTRUE(io$append) || .pl_append_unknown(io)
      writers[[io$file]] <- if (keeps) c(writers[[io$file]], io$node) else io$node
    } else if (length(writers[[io$file]])) {
      via[[io$node]] <- writers[[io$file]]
    }
  }
  via
}

# TRUE for a write that was told whether to add to its file by a value that was
# not in memory (.pl_frame_flag()).
.pl_append_unknown <- function(io) isTRUE(is.na(io$append))

.pl_flags <- function(x) {
  x$children <- .pl_children(x)
  x$via_file <- .pl_via_file(x)
  # The rules ask for a column's profile for every column of every table, and
  # for what lies upstream of a table whenever a problem turns up again.
  x$columns <- .pl_keyed(x$columns)
  x$lineage <- .pl_lineage()
  # The steps at which a problem that was already reported was met again, for
  # each finding (.pl_rules_columns()).
  x$again <- new.env(hash = TRUE, parent = emptyenv())

  flags <- list()
  # `stmt` is the statement a finding is about, or the script, when that is not
  # the statement that made its table. Some take two: a file that was read, or
  # written, and then written.
  add <- function(node, severity, code, area, title, detail = NULL,
                  columns = NULL, where = NULL, stmt = NULL) {
    flags[[length(flags) + 1L]] <<- list(
      node = if (is.null(node)) NULL else node$id,
      table = if (is.null(node)) NULL else .pl_node_title(x, node$id),
      severity = severity, code = code, area = area, title = title,
      detail = detail, columns = columns,
      where = where %||% (if (is.null(node)) "" else .pl_where(x, node)),
      stmt = stmt
    )
    invisible(NULL)
  }
  seen_quality <- list()

  for (node in x$nodes) {
    seen_quality <- .pl_rules_node(x, node, add, seen_quality)
  }

  .pl_rules_files(x, add)
  .pl_rules_code(x, add)

  # One error stops a run, however many statements it unwinds on its way out.
  if (isTRUE(x$failed)) {
    why <- .pl_trunc(x$error$message %||% "Stopped before completing.", 200L)
    at <- x$error$stmt %||% x$error$script
    if (is.null(x$error$status)) {
      add(NULL, "high", "error", "run", paste0("Error: ", why),
          "The pipeline stopped here. Everything before this point is in the report.",
          where = x$error$where %||% "", stmt = at)
    } else {
      # No error stopped it: the script left, and said with the status how.
      add(NULL, "high", "error", "run", why,
          "The script ended the session here, with a status that says the run did not succeed. Everything before this point is in the report.",
          where = x$error$where %||% "", stmt = at)
    }
  }
  # An error that the calling code handled leaves the run standing and a
  # script unfinished.
  unfinished <- "The rest of that script never ran. Whatever it would have produced is missing from everything downstream."
  for (sc in x$scripts) {
    if (isTRUE(sc$caught) && !is.null(sc$error)) {
      add(NULL, "medium", "error_caught", "run",
          sprintf("%s could not be read as R code, and the run carried on", sc$name),
          paste0(unfinished, " The parser said: ", .pl_trunc(gsub("\\s+", " ", sc$error), 200L)),
          where = .pl_place(sc$name, NULL), stmt = sc$id)
    }
  }
  for (st in x$statements) {
    where <- .pl_stmt_where(x, st)
    if (isTRUE(st$caught) && !is.null(st$error)) {
      sc <- x$scripts[[st$script %||% ""]]
      who <- if (is.null(sc) || startsWith(sc$name, "<")) "A script" else sc$name
      add(NULL, "medium", "error_caught", "run",
          sprintf("%s stopped with an error, and the run carried on: %s", who,
                  .pl_trunc(gsub("\\s+", " ", st$error), 160L)),
          unfinished, where = where, stmt = st$id)
    }
    if (!is.null(st$passed)) {
      add(NULL, "medium", "error_caught", "run",
          sprintf("An error went unhandled, and the script carried on: %s",
                  .pl_trunc(gsub("\\s+", " ", st$passed), 160L)),
          "The session's error option let the script go on to its next statement. Whatever the one that stopped would have produced is missing from everything downstream.",
          where = where, stmt = st$id)
    }
    if (length(st$warnings) && all(st$warnings == .pl_withheld)) {
      # Their text was not kept, so they cannot be told apart: all are counted.
      n <- st$n_warnings %||% length(st$warnings)
      add(NULL, "info", "warning", "run",
          sprintf("%d warning%s %s", n, .pl_s(n), .pl_withheld), NULL, where = where, stmt = st$id)
    } else if (length(st$warnings)) {
      # Each different warning is listed once, however often it was raised,
      # and a statement keeps only so many of them.
      w <- unique(st$warnings)
      first <- .pl_trunc(gsub("\\s+", " ", w[[1L]]), 160L)
      add(NULL, "info", "warning", "run",
          if (isTRUE(st$warnings_more)) {
            sprintf("More than %d different warnings: %s", length(w), first)
          } else {
            sprintf("%d warning%s: %s", length(w), .pl_s(length(w)), first)
          },
          if (length(w) > 1L) paste(.pl_trunc(gsub("\\s+", " ", w), 200L), collapse = "\n"),
          where = where, stmt = st$id)
    }
  }

  # A problem in a column is raised once. The steps further down at which it
  # was met again go with the finding, if only to say that there were none, for
  # the comparison of two runs (.pl_mark_new()).
  for (i in seq_along(flags)) {
    f <- flags[[i]]
    if (identical(.pl_basis(f), "column")) {
      flags[[i]]$also_at <- x$again[[.pl_env_key(f$node, f$code, f$columns[1L])]] %||% character()
    }
  }

  flags <- c(flags, x$drift$flags)
  if (!length(flags)) return(flags)
  # What a finding says is for reading. The names and values it quotes are
  # the data's own, and are written out here if they are not valid text; see
  # .pl_valid_text().
  said <- c("table", "title", "detail", "columns", "where")
  for (i in seq_along(flags)) {
    for (field in said) {
      if (is.character(flags[[i]][[field]])) {
        flags[[i]][[field]] <- .pl_valid_text(flags[[i]][[field]])
      }
    }
  }
  rank <- c(high = 1L, medium = 2L, info = 3L)
  ord <- order(rank[vapply(flags, `[[`, character(1L), "severity")])
  flags <- flags[ord]
  for (i in seq_along(flags)) flags[[i]]$id <- paste0("g", i)
  flags
}

# Every rule that looks at a single step. Shared by the report, which runs it
# over the finished audit, and by the console messages, which run it over the
# steps of the statement that just ended. `x` only has to answer lookups by
# id, so it can be a finished audit or a view of a running one. Returns the
# updated record of column problems already reported upstream.
.pl_rules_node <- function(x, node, add, seen) {
  # Every table is a link in the lineage of the ones after it, whether or not
  # anything is said about it.
  if (!is.null(node) && !is.null(x$lineage)) .pl_upstream(x, node$id, walk = FALSE)
  if (is.null(node) || !is.null(node$nested_in) || isTRUE(node$abandoned)) {
    return(seen)
  }
  d <- node$diag
  if (!is.null(d)) {
    switch(
      node$class,
      join      = .pl_rules_join(node, d, add),
      filter    = .pl_rules_filter(node, d, add),
      drop_na   = ,
      distinct  = ,
      slice     = .pl_rules_rows(node, d, add),
      mutate    = ,
      fill      = .pl_rules_mutate(x, node, d, add),
      summarise = .pl_rules_summarise(x, node, d, add),
      bind      = .pl_rules_bind(node, d, add),
      read      = .pl_rules_read(x, node, d, add),
      NULL
    )
  }
  .pl_rules_step(x, node, add)
  .pl_rules_columns(x, node, add, seen)
}


# ---- Joins ------------------------------------------------------------------

.pl_rules_join <- function(node, d, add) {
  type <- d$type
  if (.pl_crosses(d)) {
    add(node, "medium", "join_cartesian", "joins",
        sprintf("%s paired every row with every row: %s x %s = %s rows",
                type, .pl_n(d$n_x), .pl_n(d$n_y), .pl_n(d$n_out)),
        "Make sure a full cross product is what is wanted; it is also what a join with no usable key produces.")
    return(invisible(NULL))
  }
  if (is.null(d$by_x)) return(invisible(NULL))
  keys <- .pl_cols_text(unique(c(d$by_x, d$by_y)))

  if (isTRUE(d$implicit_by)) {
    add(node, "info", "join_implicit_by", "joins",
        sprintf("%s joined on every shared column: %s", type, .pl_cols_text(d$by_x)),
        "No `by` was given, so the keys are whatever column names the two tables happen to share.")
  }
  if (length(d$suffixed)) {
    add(node, "medium", "join_suffix", "joins",
        sprintf("%s created %s: both tables carry the same non-key column", type,
                .pl_cols_text(d$suffixed)),
        "Columns with the same name on both sides were kept twice with suffixes. Often one side should have been dropped or added to the keys.",
        columns = d$suffixed)
  }

  float <- c(vapply(Filter(function(k) isTRUE(k$float), d$keys_x), `[[`, character(1L), "column"),
             vapply(Filter(function(k) isTRUE(k$float), d$keys_y), `[[`, character(1L), "column"))
  if (length(float)) {
    add(node, "medium", "join_float_key", "joins",
        sprintf("%s uses a fractional number as a key: %s", type, .pl_cols_text(unique(float))),
        "Floating-point values that print the same can differ in their last bits and fail to match.",
        columns = unique(float))
  }
  tx <- vapply(d$keys_x, function(k) k$type %||% "", character(1L))
  ty <- vapply(d$keys_y, function(k) k$type %||% "", character(1L))
  differ <- which(tx != ty)
  if (length(differ)) {
    pairs <- paste0("`", d$by_x[differ], "` (", tx[differ], ") = `", d$by_y[differ],
                    "` (", ty[differ], ")")
    add(node, "info", "join_key_type", "joins",
        sprintf("%s keys have different types: %s", type, paste(pairs, collapse = ", ")),
        NULL, columns = d$by_x[differ])
  }
  na_x <- sum(vapply(d$keys_x, function(k) k$n_na %||% 0, numeric(1L)), na.rm = TRUE)
  na_y <- sum(vapply(d$keys_y, function(k) k$n_na %||% 0, numeric(1L)), na.rm = TRUE)
  # Said only of a join that does match them: the call may have ruled it out.
  if (na_x > 0 && na_y > 0 && identical(d$na_matches, "na")) {
    add(node, "medium", "join_na_keys", "joins",
        sprintf("%s: both tables have missing keys (%s left, %s right), and NA matches NA",
                type, .pl_n(na_x), .pl_n(na_y)),
        if (startsWith(type, "merge")) {
          "merge() treats missing keys as equal by default, so rows with an unknown key are joined to each other. Use `incomparables = NA` to prevent it."
        } else {
          "dplyr treats missing keys as equal by default, so rows with an unknown key are joined to each other. Use `na_matches = \"never\"` to prevent it."
        },
        columns = d$by_x)
  }

  if (is.null(d$relation)) return(invisible(NULL))

  rec <- d$recoverable
  if (!is.null(rec) && isTRUE(rec$n_keys > 0)) {
    ex <- if (length(rec$examples)) {
      paste0(" For example ", paste(vapply(rec$examples, function(e) {
        paste0(e$x, " vs ", e$y)
      }, character(1L)), collapse = "; "), ".")
    } else ""
    add(node, "high", "join_recoverable", "joins",
        sprintf("%s: %s unmatched key%s (%s row%s) would match after trimming spaces and ignoring case",
                type, .pl_n(rec$n_keys), .pl_s(rec$n_keys), .pl_n(rec$n_rows),
                .pl_s(rec$n_rows)),
        paste0("The keys name the same thing but are not written the same way.", ex,
               " Standardise both sides before joining."),
        columns = d$by_x)
  }

  # Rows beyond what this kind of join gives when each row matches once.
  extra <- d$extra %||% 0
  declared <- d$declared
  if (extra > 0) {
    both <- identical(d$relation, "many-to-many")
    repeated <- if (both) {
      sprintf("Matching keys repeat on both sides (%s on the left, %s on the right), so every combination is produced.",
              .pl_n(d$n_dup_keys_x), .pl_n(d$n_dup_keys_y))
    } else if (grepl("right", type)) {
      sprintf("%s key value%s repeat in the left table, so matching right rows are repeated.",
              .pl_n(d$n_dup_keys_x), .pl_s(d$n_dup_keys_x))
    } else {
      sprintf("%s key value%s repeat in the right table, so matching left rows are repeated.%s",
              .pl_n(d$n_dup_keys_y), .pl_s(d$n_dup_keys_y),
              if (length(d$dup_y)) paste0(" For example: ", paste(d$dup_y, collapse = "; "), ".") else "")
    }
    cancelled <- if (d$n_out <= d$n_x) {
      " The row count hides it, because other rows were dropped at the same step."
    } else ""
    # A join that is not what its `relationship` says is one dplyr stops. So one
    # that was declared, by a value the audit did not read (NA), is as declared.
    expected <- !is.null(declared) && (!both || declared %in% c("many-to-many", NA))
    add(node, if (expected) "info" else "high",
        if (both) "join_many_to_many" else "join_row_growth", "joins",
        sprintf("%s added %s row%s through repeated matches on %s (%s in, %s out)",
                type, .pl_n(extra), .pl_s(extra), keys, .pl_n(d$n_x), .pl_n(d$n_out)),
        paste0(repeated, cancelled, .pl_sums_text(d),
               if (expected) " The relationship was declared in the call." else ""),
        columns = d$by_x)
  }

  if (identical(d$relation, "no matches")) {
    add(node, "high", "join_no_match", "joins",
        sprintf("%s: no key matched between the two tables", type),
        "Check that the key columns hold the same kind of value on both sides.",
        columns = d$by_x)
    return(invisible(NULL))
  }

  only_x <- d$n_only_x %||% 0
  share <- only_x / max(d$n_x, 1)
  ex <- if (length(d$only_x)) paste0(" Unmatched keys include ", paste(d$only_x, collapse = "; "), ".") else ""
  if (only_x > 0 && grepl("left_join|full_join|merge \\((left|full)\\)", type)) {
    add(node, if (share >= 0.05) "medium" else "info", "join_unmatched", "joins",
        sprintf("%s: %s of %s rows (%s) found no match", type, .pl_n(only_x),
                .pl_n(d$n_x), .pl_pct(share)),
        paste0("Those rows are kept, with NA in every column that comes from the right table",
               if (length(d$from_y)) paste0(" (", .pl_cols_text(d$from_y), ")") else "", ".", ex),
        columns = d$from_y)
  } else if (only_x > 0 && grepl("inner_join|semi_join|right_join|merge \\((inner|right)\\)", type)) {
    # Leaving out rows is what semi_join() is for.
    add(node, if (type == "semi_join" || share < 0.05) "info" else if (share < 0.5) "medium" else "high",
        "join_rows_lost", "joins",
        sprintf("%s dropped %s of %s rows (%s) that had no match", type, .pl_n(only_x),
                .pl_n(d$n_x), .pl_pct(share)),
        paste0("Rows without a partner in the other table disappear from the result.", ex),
        columns = d$by_x)
  }
  invisible(NULL)
}

.pl_sums_text <- function(d) {
  if (!length(d$sums)) return("")
  parts <- vapply(d$sums, function(sm) {
    sprintf("sum of `%s` went from %s to %s (%s%s)", sm$column, .pl_num(sm$before),
            .pl_num(sm$after), if (sm$rel > 0) "+" else "", .pl_pct(sm$rel))
  }, character(1L))
  paste0(" Totals changed: ", paste(parts, collapse = "; "), ".")
}


# ---- Rows -------------------------------------------------------------------

.pl_rules_filter <- function(node, d, add) {
  if (is.null(d$n_in) || d$n_in == 0) return(invisible(NULL))
  share <- d$dropped / d$n_in
  cond <- if (is.null(d$condition)) "" else paste0(" (", .pl_trunc(d$condition, 80L), ")")
  if (d$n_out > 0 && share >= 0.5) {
    add(node, "info", "filter_most", "rows",
        sprintf("%s dropped %s of rows%s: %s to %s", node$op, .pl_pct(share), cond,
                .pl_n(d$n_in), .pl_n(d$n_out)))
  } else if (d$dropped == 0 && identical(node$op, "filter")) {
    add(node, "info", "filter_none", "rows",
        sprintf("filter had no effect%s", cond),
        "Every row already satisfied the condition.")
  }
  if (isTRUE(d$na_dropped > 0)) {
    cols <- vapply(d$na_columns, function(k) {
      sprintf("`%s` (%s NA)", k$column, .pl_n(k$n_na))
    }, character(1L))
    add(node, "medium", "filter_na", "missing",
        sprintf("filter dropped %s row%s because the condition was NA%s",
                .pl_n(d$na_dropped), .pl_s(d$na_dropped), cond),
        paste0("A comparison with a missing value is neither TRUE nor FALSE, and filter() keeps only TRUE.",
               if (length(cols)) paste0(" Missing values come from ", paste(cols, collapse = ", "), ".") else ""),
        columns = vapply(d$na_columns, `[[`, character(1L), "column"))
  }
  invisible(NULL)
}

.pl_rules_rows <- function(node, d, add) {
  if (is.null(d$n_in) || d$n_in == 0 || d$dropped <= 0) return(invisible(NULL))
  share <- d$dropped / d$n_in
  if (identical(node$class, "drop_na")) {
    cols <- vapply(d$na_columns, function(k) {
      sprintf("`%s` (%s)", k$column, .pl_n(k$n_na))
    }, character(1L))
    add(node, if (share >= 0.05) "medium" else "info", "drop_na", "missing",
        sprintf("drop_na removed %s of %s rows (%s)", .pl_n(d$dropped), .pl_n(d$n_in),
                .pl_pct(share)),
        if (length(cols)) paste0("Missing values by column: ", paste(cols, collapse = ", "), "."),
        columns = vapply(d$na_columns, `[[`, character(1L), "column"))
  } else if (identical(node$class, "distinct")) {
    by <- if (length(d$by)) paste0(" by ", paste(d$by, collapse = ", ")) else ""
    kept <- "With `.keep_all = TRUE` the first row of each key survives. Nothing sorted the rows first, so which values are kept depends on the order the data happened to arrive in."
    compared <- !.pl_is_unexamined(d$conflicting)
    differ <- if (compared) d$conflicting %||% d$dropped else NULL
    if (isTRUE(d$keep_all) && !isTRUE(d$sorted) && !compared) {
      # That rows were dropped by position is known. Whether they differ from
      # the ones that were kept was not looked at, and is not said.
      add(node, "medium", "distinct_arbitrary", "keys",
          sprintf("distinct%s dropped %s row%s, chosen by position", by, .pl_n(d$dropped),
                  .pl_s(d$dropped)),
          paste(kept, "Whether the rows that were dropped differ from the ones that were kept was not examined:",
                paste0(d$conflicting$why, ".")))
    } else if (isTRUE(d$keep_all) && !isTRUE(d$sorted) && differ > 0) {
      add(node, "medium", "distinct_arbitrary", "keys",
          sprintf("distinct%s dropped %s row%s that %s from the one it kept, chosen by position",
                  by, .pl_n(differ), .pl_s(differ), if (differ == 1) "differs" else "differ"),
          kept)
    } else {
      add(node, "info", "distinct", "keys",
          sprintf("distinct%s removed %s repeated row%s (%s)", by, .pl_n(d$dropped),
                  .pl_s(d$dropped), .pl_pct(share)))
    }
  }
  invisible(NULL)
}

# Checks that apply to any step, whatever the verb.
.pl_rules_step <- function(x, node, add) {
  parent <- if (length(node$parents)) x$nodes[[node$parents[[1L]]]] else NULL

  if (!is.null(parent) && isTRUE(parent$nrow > 0) && identical(node$nrow, 0L)) {
    # Of these two it is often what was hoped for: every row has its partner.
    add(node, if (node$op %in% c("anti_join", "setdiff")) "info" else "high", "empty_result", "rows",
        sprintf("%s left no rows (%s went in)", .pl_step_called(node), .pl_n(parent$nrow)),
        "Everything downstream of this step works on an empty table.")
  }

  # One check for each name the table goes by that has a declared key.
  for (key in c(list(node$key), unname(node$more_keys))) {
    if (is.null(key)) next
    table <- key$name %||% node$name
    cols <- .pl_cols_text(key$columns)
    if (length(key$absent)) {
      add(node, "high", "key_absent", "keys",
          sprintf("`%s` lacks its declared key column%s %s", table,
                  .pl_s(length(key$absent)), .pl_cols_text(key$absent)),
          NULL, columns = key$absent)
    } else if (.pl_is_unexamined(key$valid)) {
      # Not checked: neither a key that holds nor one that does not.
      next
    } else if (!isTRUE(key$valid)) {
      why <- c(
        if (isTRUE(key$duplicates > 0)) {
          sprintf("%s key value%s repeated (%s surplus row%s)", .pl_n(key$duplicates),
                  if (key$duplicates == 1) " is" else "s are", .pl_n(key$dup_rows),
                  .pl_s(key$dup_rows))
        },
        if (length(key$missing)) paste0("there are missing values in ", .pl_cols_text(key$missing))
      )
      add(node, "high", "key_invalid", "keys",
          sprintf("%s does not identify the rows of `%s`", cols, table),
          paste0("Declared as the key of this table, but ", paste(why, collapse = " and "), "."),
          columns = key$columns)
    }
  }

  if (!.pl_is_unexamined(node$dup_rows) && isTRUE(node$dup_rows > 0)) {
    add(node, "medium", "duplicate_rows", "keys",
        sprintf("`%s` has %s row%s that %s another row exactly (%s)",
                .pl_node_title(x, node$id), .pl_n(node$dup_rows), .pl_s(node$dup_rows),
                if (node$dup_rows == 1) "repeats" else "repeat",
                .pl_pct(node$dup_rows / node$nrow)),
        "Every column is identical. Sums and counts include them once for each copy.")
  }

  if (identical(node$class, "reshape") && !is.null(parent)) {
    nested <- function(n) {
      kinds <- vapply(n$cols, function(id) x$columns[[id]]$kind %||% "", character(1L))
      n$col_names[kinds == "nested"]
    }
    new_lists <- setdiff(nested(node), nested(parent))
    if (length(new_lists) && identical(node$op, "pivot_wider")) {
      add(node, "medium", "pivot_list", "keys",
          sprintf("pivot_wider produced list-columns: %s", .pl_cols_text(new_lists)),
          "Some cells would hold more than one value: the id columns do not identify rows uniquely.",
          columns = new_lists)
    }
  }

  # Missing values that appear at a step with no more specific rule.
  generic <- node$class %in% .pl_generic_classes
  if (generic && !is.null(node$changes)) {
    up <- Filter(function(r) isTRUE(r$to > r$from), node$changes$nas)
    if (length(up)) {
      parts <- vapply(utils::head(up, 4L), function(r) {
        sprintf("`%s` (+%s)", r$column, .pl_n(r$to - r$from))
      }, character(1L))
      add(node, "info", "missing_rose", "missing",
          sprintf("%s: missing values appeared in %s%s", .pl_step_called(node),
                  paste(parts, collapse = ", "),
                  if (length(up) > 4L) sprintf(" and %d more", length(up) - 4L) else ""),
          NULL, columns = vapply(up, `[[`, character(1L), "column"))
    }
  }

  if (!is.null(node$name) && length(node$groups) &&
      !node$class %in% c("group", "source", "modify", "untracked", "read")) {
    add(node, "info", "still_grouped", "rows",
        sprintf("`%s` is still grouped by %s", node$name, .pl_cols_text(node$groups)),
        "Later verbs will run per group until the data is ungrouped.")
  }
  invisible(NULL)
}


# ---- Column-changing verbs --------------------------------------------------

.pl_rules_mutate <- function(x, node, d, add) {
  types <- node$changes$types
  parent <- if (length(node$parents)) x$nodes[[node$parents[[1L]]]] else NULL
  type_of <- function(col) {
    hit <- Filter(function(t) identical(t$column, col), types)
    if (length(hit)) hit[[1L]] else NULL
  }
  prof <- function(n, col) {
    k <- match(col, n$col_names)
    if (is.na(k)) NULL else x$columns[[n$cols[[k]]]]
  }
  explained <- character()
  for (m in d$modified) {
    tc <- type_of(m$column)
    # A column that was not compared with what it replaced has no counts.
    if (.pl_is_unexamined(m$na_new)) next
    if (isTRUE(m$na_new > 0)) {
      lost <- if (length(m$lost)) {
        paste0(" Values lost include ", .pl_quote_vals(m$lost),
               if (isTRUE(m$n_lost_distinct > length(m$lost))) ", ..." else "", ".")
      } else ""
      if (!is.null(tc)) {
        explained <- c(explained, m$column)
        add(node, "high", "coercion_na", "types",
            sprintf("%s value%s of `%s` became NA when it changed from %s to %s",
                    .pl_n(m$na_new), .pl_s(m$na_new), m$column, tc$from, tc$to),
            paste0("The conversion could not read them.", lost),
            columns = m$column)
      } else {
        add(node, "medium", "na_introduced", "missing",
            sprintf("%s set %s value%s of `%s` to NA", .pl_step_called(node), .pl_n(m$na_new),
                    .pl_s(m$na_new), m$column),
            if (nzchar(lost)) trimws(lost) else NULL, columns = m$column)
      }
    }
    if (isTRUE(m$na_filled > 0)) {
      add(node, "info", "na_filled", "missing",
          sprintf("%s filled %s missing value%s of `%s`", .pl_step_called(node),
                  .pl_n(m$na_filled), .pl_s(m$na_filled), m$column),
          "Make sure the replacement means what the missing value meant: unknown is not zero.",
          columns = m$column)
    }
  }
  for (tc in types) {
    before <- if (is.null(parent)) NULL else prof(parent, tc$column)
    after <- prof(node, tc$column)
    # Of a column that was not examined nothing is known but its type.
    if (.pl_is_unexamined(before)) before <- NULL
    if (.pl_is_unexamined(after)) after <- NULL
    seen <- Filter(function(m) identical(m$column, tc$column), d$modified)
    # as.numeric() on a factor returns the position of each level. The step
    # compared the two columns when it could; otherwise the range has to do.
    codes <- identical(tc$from, "factor") && identical(after$kind, "num") &&
      if (length(seen) && !is.null(seen[[1L]]$factor_codes)) {
        isTRUE(seen[[1L]]$factor_codes)
      } else {
        isTRUE(after$whole) && isTRUE(after$min >= 1) &&
          isTRUE(after$max <= (before$n_distinct %||% 0))
      }
    if (codes) {
      explained <- c(explained, tc$column)
      levels <- if (length(seen)) seen[[1L]]$n_levels else NULL
      add(node, "high", "factor_codes", "types",
          sprintf("`%s` went from factor to %s and now holds level numbers (1 to %s)",
                  tc$column, tc$to, .pl_num(levels %||% after$max)),
          "Converting a factor straight to a number gives the position of each level, not the number written in its label. Convert to character first.",
          columns = tc$column)
    } else if (!tc$column %in% explained) {
      add(node, "info", "type_changed", "types",
          sprintf("%s changed `%s` from %s to %s", .pl_step_called(node), tc$column, tc$from,
                  tc$to),
          NULL, columns = tc$column)
    }
  }
  invisible(NULL)
}

.pl_rules_summarise <- function(x, node, d, add) {
  for (r in d$na_results) {
    add(node, "medium", "summary_na", "missing",
        sprintf("`%s` is NA for %s of %s group%s", r$column, .pl_n(r$n_na), .pl_n(d$n_out),
                .pl_s(d$n_out)),
        "A single missing value makes sum(), mean() and friends return NA for the whole group unless `na.rm = TRUE`.",
        columns = r$column)
  }
  for (r in d$na_rm) {
    add(node, "info", "na_rm", "missing",
        sprintf("%s() skipped %s missing value%s of `%s` (na.rm = TRUE)", r$fn,
                .pl_n(r$n_na), .pl_s(r$n_na), r$column),
        "The total is computed as if those rows were not there.",
        columns = r$column)
  }
  for (r in d$na_keys) {
    add(node, "info", "na_group", "missing",
        sprintf("Grouping column `%s` has a missing-value group", r$column),
        "Rows with an unknown group are summarised together under NA.",
        columns = r$column)
  }
  # Grouping by a column whose values are written more than one way splits
  # what should be one group.
  for (col in d$keys) {
    k <- match(col, node$col_names)
    p <- if (is.na(k)) NULL else x$columns[[node$cols[[k]]]]
    if (.pl_is_unexamined(p)) next
    if (isTRUE(p$n_variant_groups > 0)) {
      ex <- if (length(p$variants)) paste0(" For example ", .pl_quote_vals(p$variants[[1L]]$values), ".") else ""
      add(node, "medium", "split_groups", "values",
          sprintf("%s groups by `%s`, which has %s value%s written more than one way",
                  node$op, col, .pl_n_found(p, p$n_variant_groups), .pl_s(p$n_variant_groups)),
          paste0("Each spelling gets its own group, so one category is reported as several.", ex),
          columns = col)
    }
  }
  invisible(NULL)
}

.pl_rules_bind <- function(node, d, add) {
  if (length(d$partial)) {
    cols <- vapply(d$partial, `[[`, character(1L), "column")
    add(node, "info", "bind_partial", "missing",
        sprintf("bind_rows: %s %s not in every input and filled with NA",
                .pl_cols_text(cols), if (length(cols) == 1L) "is" else "are"),
        NULL, columns = cols)
  }
  invisible(NULL)
}


# ---- Reading files ----------------------------------------------------------

.pl_id_like <- "(^|[_.])(id|ids|key|code|cod|zip|zipcode|postcode|postal|cep|cpf|cnpj|ssn|fips|isbn|sku|phone|account|acct)($|[_.0-9])"

# Columns whose name says they identify the rows of their own table.
.pl_key_like <- "(^|[_.])(id|ids|key|uuid|guid)($|[_.0-9])|[_.](no|num|number)$"

.pl_rules_read <- function(x, node, d, add) {
  file <- x$files[[node$file %||% ""]]
  what <- if (is.null(file)) node$op else paste0(node$op, "(\"", basename(file$display), "\")")
  for (z in d$lost_zeros) {
    add(node, "high", "leading_zeros", "types",
        sprintf("`%s` was read as a number and lost its leading zeros", z$column),
        paste0(if (length(z$examples)) {
                 paste0("In the file the values are written like ", .pl_quote_vals(z$examples), ". ")
               } else {
                 "In the file the values start with zeros. "
               }, "Declare the column as text when reading."),
        columns = z$column)
  }
  for (z in d$big_ints) {
    add(node, "high", "big_int", "types",
        sprintf("`%s` has more digits than a number can hold exactly", z$column),
        paste0(if (length(z$examples)) {
                 paste0("Values such as ", .pl_quote_vals(z$examples), " are")
               } else {
                 "Values with 16 digits or more are"
               }, " rounded when stored as doubles. Read the column as text."),
        columns = z$column)
  }
  unfit <- "Some cells did not fit the column type and were set to NA. Inspect them with readr::problems()."
  if (.pl_is_unexamined(d$problems)) {
    # A file read lazily: the reader was asked what it has met, which is no
    # count of what the file holds. None met is not said to be none.
    if (isTRUE(d$met_problems > 0)) {
      add(node, "high", "parse_problems", "types",
          sprintf("%s reported at least %s parsing problem%s", what, .pl_n(d$met_problems),
                  .pl_s(d$met_problems)),
          paste(unfit, "The file was read lazily: these are the problems the reader met in what the pipeline read, and what nothing read may hold more."))
    }
  } else if (isTRUE(d$problems > 0)) {
    add(node, "high", "parse_problems", "types",
        sprintf("%s reported %s parsing problem%s", what, .pl_n(d$problems), .pl_s(d$problems)),
        unfit)
  }
  if (identical(d$types_declared, FALSE)) {
    flagged <- vapply(d$lost_zeros, `[[`, character(1L), "column")
    # The type of a column is known whether or not it was read.
    numbers <- vapply(node$cols, function(id) .pl_numeric_column(x$columns[[id]]), logical(1L))
    ids <- node$col_names[numbers &
                            grepl(.pl_id_like, tolower(.pl_valid_text(node$col_names)), perl = TRUE)]
    ids <- setdiff(ids, flagged)
    add(node, "info", "types_guessed", "types",
        sprintf("%s: column types were guessed", what),
        paste0("The parser decided the type of all ", node$ncol, " columns from the data.",
               if (length(ids)) paste0(" Identifier-like columns read as numbers: ",
                                       .pl_cols_text(ids), ".") else "",
               " Set `", if (identical(node$pkg, "utils")) "colClasses" else "col_types",
               "` so that a changed file cannot change them."),
        columns = ids)
  }
  invisible(NULL)
}


# ---- Column quality ---------------------------------------------------------

# The finding each kind of problem is raised as, where its name is another.
.pl_finding_of <- list(variants = "category_variants", inexact = "inexact_number",
                       sentinel_max = "sentinel", sentinel_min = "sentinel",
                       future = "future_date", ancient = "ancient_date")

# Raised where a problem first appears, not at every later step that merely
# carries the same column along.
.pl_rules_columns <- function(x, node, add, seen) {
  entry <- node$class %in% .pl_entry_classes
  upstream <- NULL
  # A table without column names has none to read. Its columns go by the
  # empty name, as those of a table whose names are all empty do.
  #
  # `called` is what the table calls its columns, and what a problem already
  # reported is remembered by. `legible` is the same names as they can be
  # matched and said: a name that is not valid text is written out there, and
  # nowhere else (see .pl_valid_text()).
  called <- node$col_names %||% character(length(node$cols))
  legible <- .pl_valid_text(called)
  if (entry) {
    # No name at all, or one a reader made up for a column that had none.
    nameless <- is.na(called) | !nzchar(called)
    odd <- nameless | grepl("^\\.\\.\\.[0-9]+$", legible)
    if (any(odd)) {
      made_up <- legible[odd & !nameless]
      add(node, "info", "unnamed_columns", "types",
          sprintf("`%s` has %s column%s without a name%s", .pl_node_title(x, node$id),
                  sum(odd), .pl_s(sum(odd)),
                  if (length(made_up)) paste0(": ", .pl_cols_text(made_up)) else ""),
          "Often a row index that was saved into the file along with the data.",
          columns = legible[odd])
    }
    # Having no name is not having one that differs from another by its case.
    folded <- tolower(trimws(legible))
    folded[nameless] <- NA
    twins <- legible[folded %in% folded[duplicated(folded) & !nameless]]
    if (length(twins)) {
      add(node, "info", "similar_names", "types",
          sprintf("Column names are the same when case and spacing are ignored: %s",
                  .pl_cols_text(twins)),
          NULL, columns = twins)
    }
  }
  # `seen` holds, for each kind of problem and column name, the tables that
  # reported it. A wide table asks about thousands of columns, and a list is
  # read from its start for every name. So the place of each column is found
  # once for each kind of problem (`slots`), and what this table reports for
  # the first time anywhere (`fresh`) joins the list when the table is done.
  # Two columns of one name would not find each other's entry that way: a
  # table that has such columns keeps the list up to date as it goes. So does
  # one whose columns have no names at all, which are then all of one name.
  twins <- length(node$col_names) != length(node$cols) ||
    anyDuplicated(paste0("", node$col_names)) > 0L
  slots <- list()
  fresh <- character()
  for (j in seq_along(node$cols)) {
    p <- x$columns[[node$cols[[j]]]]
    col <- legible[[j]]
    # Nothing is said of a column that was not examined: see .pl_unchecked().
    if (is.null(p) || .pl_is_unexamined(p)) next
    # TRUE when one of the tables `at` that reported this problem lies above
    # this one. It is then not said again, but noted as seen here too.
    known <- function(code, at) {
      from <- at[at %in% upstream]
      if (length(from) && !is.null(x$again)) {
        code <- .pl_finding_of[[code]] %||% code
        for (key in .pl_env_key(from, code, col)) {
          x$again[[key]] <- c(x$again[[key]], node$id)
        }
      }
      length(from) > 0L
    }
    # TRUE the first time this problem shows up in this column's lineage.
    once <- function(code) {
      if (twins) {
        key <- paste(code, called[[j]], sep = "\r")
        if (length(seen[[key]])) {
          if (is.null(upstream)) upstream <<- .pl_upstream(x, node$id)
          if (known(code, seen[[key]])) return(FALSE)
        }
        seen[[key]] <<- c(seen[[key]], node$id)
        return(TRUE)
      }
      at <- slots[[code]]
      if (is.null(at)) {
        at <- match(paste(code, node$col_names, sep = "\r"), names(seen))
        slots[[code]] <<- at
      }
      i <- at[[j]]
      if (is.na(i)) {
        fresh[[length(fresh) + 1L]] <<- paste(code, called[[j]], sep = "\r")
        return(TRUE)
      }
      if (is.null(upstream)) upstream <<- .pl_upstream(x, node$id)
      if (known(code, seen[[i]])) return(FALSE)
      seen[[i]] <<- c(seen[[i]], node$id)
      TRUE
    }
    n_ok <- node$nrow - (p$n_na %||% 0)

    if (entry && node$nrow > 1L && isTRUE(p$n_na == node$nrow) && once("all_missing")) {
      add(node, "medium", "all_missing", "missing",
          sprintf("`%s` is entirely missing", col), NULL, columns = col)
    }
    if (entry && node$nrow > 1L && isTRUE(p$n_distinct == 1) && isTRUE(p$n_na == 0) &&
        once("constant")) {
      add(node, "info", "constant", "values",
          sprintf("`%s` holds a single value in every row%s", col,
                  if (isTRUE(p$approx)) " of the sample that was read" else ""),
          NULL, columns = col)
    }

    if (identical(p$kind, "chr")) {
      if (isTRUE(p$n_variant_groups > 0)) {
        if (once("variants")) {
          ex <- if (length(p$variants)) {
            paste0(" For example ", paste(vapply(p$variants, function(v) {
              .pl_quote_vals(v$values)
            }, character(1L)), collapse = "; "), ".")
          } else ""
          add(node, "medium", "category_variants", "values",
              sprintf("`%s` has %s value%s written more than one way", col,
                      .pl_n_found(p, p$n_variant_groups), .pl_s(p$n_variant_groups)),
              paste0("They differ only by case or spacing, so they are counted as separate categories and will not match in joins.", ex),
              columns = col)
        }
      } else if (isTRUE(p$n_padded > 0) && once("padded")) {
        add(node, "info", "padded", "values",
            sprintf("`%s` has %s value%s with leading or trailing spaces", col,
                    .pl_n_rows(p, p$n_padded), .pl_s(p$n_padded)),
            NULL, columns = col)
      }
      if (isTRUE(p$n_na_like > 0) && once("na_words")) {
        shown <- if (length(p$na_like$values)) {
          # Per value the counts are estimates too in a sampled column; the
          # sentence already says "about".
          each <- if (isTRUE(p$approx)) signif(p$na_like$counts, 3L) else p$na_like$counts
          paste0(": ", paste(sprintf("%s (%s)", encodeString(p$na_like$values, quote = '"'),
                                     .pl_n(each)), collapse = ", "))
        } else ""
        add(node, "medium", "na_words", "missing",
            sprintf("`%s` spells out missing values as text in %s row%s%s", col,
                    .pl_n_rows(p, p$n_na_like), .pl_s(p$n_na_like), shown),
            "R does not treat these as missing: is.na() is FALSE, and they count as a category of their own.",
            columns = col)
      }
      # Whichever of the two counts is known.
      empties <- sum(p$n_empty, p$n_blank, na.rm = TRUE)
      if (empties > 0 && once("empty_strings")) {
        add(node, "info", "empty_strings", "missing",
            sprintf("`%s` has %s empty or blank string%s", col, .pl_n_rows(p, empties),
                    .pl_s(empties)),
            "An empty string is not NA. Decide whether it means missing.", columns = col)
      }
      if (isTRUE(p$num_share >= 0.9 && p$num_share < 1) && once("text_number")) {
        add(node, "medium", "text_number", "types",
            sprintf("`%s` is text, but %s%s of its values are numbers", col,
                    if (isTRUE(p$approx)) "about " else "", .pl_pct(p$num_share)),
            if (length(p$not_numeric)) {
              paste0("The exceptions that keep it from being numeric include ",
                     .pl_quote_vals(p$not_numeric), ".")
            },
            columns = col)
      }
      # A writer turns dates into text itself (.pl_writers_copy()).
      if (entry && isTRUE(p$date_share >= 0.9) && !isTRUE(node$writers_copy) &&
          once("text_date")) {
        add(node, "info", "text_date", "types",
            sprintf("`%s` is text, but its values look like dates", col),
            "Comparisons and sorting treat it as text until it is converted.", columns = col)
      }
      if (entry && isTRUE(p$n_distinct > 1) && !isTRUE(p$unique) &&
          grepl(.pl_key_like, tolower(col), perl = TRUE)) {
        .pl_near_unique(node, col, p, add, once)
      }
    }

    if (identical(p$kind, "num")) {
      if (isTRUE(p$inexact) && once("inexact")) {
        add(node, "high", "inexact_number", "types",
            sprintf("`%s` holds whole numbers too large to be stored exactly%s", col,
                    if (is.null(p$max)) "" else {
                      sprintf(" (up to %s)", format(p$max, scientific = FALSE, big.mark = ","))
                    }),
            "Beyond 2^53 a double skips integers, so different identifiers can become the same number. Keep such columns as text.",
            columns = col)
      }
      if (isTRUE(p$n_inf > 0) && once("infinite")) {
        add(node, "medium", "infinite", "values",
            sprintf("`%s` has %s infinite value%s", col, .pl_n(p$n_inf), .pl_s(p$n_inf)),
            "Usually a division by zero. One infinite value makes every sum and mean infinite.",
            columns = col)
      }
      if (isTRUE(p$n_nan > 0) && once("nan")) {
        add(node, "medium", "nan", "values",
            sprintf("`%s` has %s NaN value%s", col, .pl_n(p$n_nan), .pl_s(p$n_nan)),
            "Usually zero divided by zero. R counts NaN as missing.", columns = col)
      }
      # Whether the largest and smallest values look like codes was settled
      # when the column was profiled; the values are quoted if they were kept.
      if (isTRUE(p$nines) && once("sentinel_max")) {
        add(node, "medium", "sentinel", "values",
            if (is.null(p$max)) {
              sprintf("`%s` has a maximum written only with nines, which looks like a placeholder", col)
            } else {
              sprintf("`%s` has a maximum of %s, which looks like a placeholder", col,
                      .pl_num(p$max))
            },
            paste0(if (is.null(p$q75)) {
                     "Three quarters of the values are far below it."
                   } else {
                     sprintf("Three quarters of the values are at or below %s.", .pl_num(p$q75))
                   },
                   " A code such as 999 standing in for \"missing\" will distort every mean and sum."),
            columns = col)
      }
      rare_neg <- isTRUE(p$n_neg > 0) && isTRUE(n_ok > 0 && p$n_neg / n_ok <= 0.05) &&
        isTRUE(p$mostly_positive)
      if (rare_neg && isTRUE(p$code_min)) {
        if (once("sentinel_min")) {
          add(node, "medium", "sentinel", "values",
              if (is.null(p$min)) {
                sprintf("`%s` has a minimum that looks like a placeholder", col)
              } else {
                sprintf("`%s` has a minimum of %s, which looks like a placeholder", col,
                        .pl_num(p$min))
              },
              sprintf("%s value%s negative in a column that is otherwise positive.",
                      .pl_n(p$n_neg), if (p$n_neg == 1) " is" else "s are"),
              columns = col)
        }
      } else if (rare_neg && once("negatives")) {
        add(node, "info", "negatives", "values",
            sprintf("`%s` is almost always positive but has %s negative value%s%s",
                    col, .pl_n(p$n_neg), .pl_s(p$n_neg),
                    if (is.null(p$min)) "" else sprintf(" (min %s)", .pl_num(p$min))),
            NULL, columns = col)
      }
      if (entry && isTRUE(p$whole) && !isTRUE(p$unique) &&
          grepl(.pl_key_like, tolower(col), perl = TRUE)) {
        .pl_near_unique(node, col, p, add, once)
      }
    }

    if (identical(p$kind, "date")) {
      if (isTRUE(p$n_future > 0) && once("future")) {
        add(node, "medium", "future_date", "values",
            sprintf("`%s` has %s date%s in the future%s", col, .pl_n(p$n_future),
                    .pl_s(p$n_future),
                    if (is.null(p$max)) "" else sprintf(" (latest %s)", p$max)),
            NULL, columns = col)
      }
      if (isTRUE(p$n_ancient > 0) && once("ancient")) {
        add(node, "medium", "ancient_date", "values",
            sprintf("`%s` has %s date%s before 1900%s", col, .pl_n(p$n_ancient),
                    .pl_s(p$n_ancient),
                    if (is.null(p$min)) "" else sprintf(" (earliest %s)", p$min)),
            "Dates this old are usually a default or a parsing accident.", columns = col)
      }
    }
  }
  if (length(fresh) && length(node$id)) {
    seen <- c(seen, stats::setNames(rep(list(node$id), length(fresh)), fresh))
  }
  seen
}

# The tables a table was made from: its inputs, the steps that handed one of
# these on as it was, and whatever wrote the file it was read from.
.pl_inputs <- function(x, id) {
  node <- x$nodes[[id]]
  c(node$parents, node$via, x$via_file[[id]])
}

# Everything upstream of a table, nearest first: its inputs, then theirs, each
# table once, in the order it is first come to.
.pl_ancestors <- function(x, id) {
  out <- character()
  met <- new.env(hash = TRUE, parent = emptyenv())
  # Inputs wait their turn in the order they were found, a table's worth at a
  # time.
  queue <- list(.pl_inputs(x, id))
  k <- 0L
  while (k < length(queue)) {
    k <- k + 1L
    for (cur in queue[[k]]) {
      if (is.na(cur) || !nzchar(cur)) {
        # No name an environment could keep.
        if (cur %in% out) next
      } else if (is.null(met[[cur]])) {
        met[[cur]] <- TRUE
      } else {
        next
      }
      out[[length(out) + 1L]] <- cur
      more <- .pl_inputs(x, cur)
      if (length(more)) queue[[length(queue) + 1L]] <- more
    }
  }
  out
}

# What lies upstream of each table, for as long as the tables stay as they
# are: .pl_flags() keeps one for the finished audit, .pl_live() one for the
# statement it reports on.
.pl_lineage <- function() {
  memo <- new.env(parent = emptyenv())
  memo$sets <- new.env(hash = TRUE, parent = emptyenv())
  memo$held <- 0
  memo
}

# More than this many names of tables are not kept at a time. A pipeline of
# three thousand steps in a row stays below it.
.pl_lineage_max <- 5e6

# Everything upstream of a table, in no particular order.
#
# A table's lineage is its inputs and their lineages. Where those were worked
# out before (`x$lineage`), the answer is put together from them. Otherwise the
# lineage is walked, which gives the same tables, unless `walk` is FALSE: then
# the answer is NULL, and nothing is kept.
.pl_upstream <- function(x, id, walk = TRUE) {
  memo <- x$lineage
  kept <- !is.null(memo) && is.character(id) && length(id) == 1L && !is.na(id) && nzchar(id)
  set <- NULL
  if (kept) {
    set <- memo$sets[[id]]
    if (!is.null(set)) return(set)
    inputs <- .pl_inputs(x, id)
    if (!length(inputs)) {
      set <- character()
    } else if (is.character(inputs) && !anyNA(inputs) && all(nzchar(inputs))) {
      theirs <- mget(inputs, envir = memo$sets, ifnotfound = list(NULL))
      if (!any(vapply(theirs, is.null, logical(1L)))) {
        set <- unique(c(inputs, unlist(theirs, use.names = FALSE)))
      }
    }
  }
  if (is.null(set)) {
    if (!walk) return(NULL)
    set <- .pl_ancestors(x, id)
  }
  if (kept) {
    if (memo$held + length(set) > .pl_lineage_max) {
      memo$sets <- new.env(hash = TRUE, parent = emptyenv())
      memo$held <- 0
    }
    memo$sets[[id]] <- set
    memo$held <- memo$held + length(set)
  }
  set
}

# A named list as an environment, where a name is found at once. Returned as
# it is when its names are not the plain, distinct names an environment keeps,
# or when it is one already.
.pl_keyed <- function(items) {
  nms <- names(items)
  if (!is.list(items) || !length(items) || is.null(nms) || anyNA(nms) ||
      !all(nzchar(nms)) || anyDuplicated(nms) || "NA" %in% nms) {
    return(items)
  }
  list2env(items, hash = TRUE, parent = emptyenv())
}

# An identifier that is unique for almost every row usually marks duplicates.
.pl_near_unique <- function(node, col, p, add, once) {
  n_ok <- node$nrow - (p$n_na %||% 0)
  # Without both counts there is nothing to say.
  if (isTRUE(p$approx) || !isTRUE(n_ok >= 2) || is.null(p$n_distinct)) return(invisible(NULL))
  ratio <- p$n_distinct / n_ok
  if (isTRUE(ratio >= 0.9 && ratio < 1) && once("near_unique")) {
    add(node, "medium", "near_unique", "keys",
        sprintf("`%s` is almost a key: %s row%s share a value with another row", col,
                .pl_n(n_ok - p$n_distinct), .pl_s(n_ok - p$n_distinct)),
        sprintf("%s non-missing rows but only %s distinct values. If this column should identify rows, the table has duplicates.",
                .pl_n(n_ok), .pl_n(p$n_distinct)),
        columns = col)
  }
  invisible(NULL)
}


# ---- Files and code ---------------------------------------------------------

# What is found out about the files of a run rests on their paths, and is not
# known of a run that could not read one of them (.pl_mark_new()).
.pl_rules_files <- function(x, add) {
  written <- list()
  for (io in x$io) written <- .pl_rule_write(x, io, add, written)
  paths <- unique(unlist(lapply(x$files, function(f) {
    if (identical(f$kind, "file") && grepl("^(/|~|[A-Za-z]:[\\\\/])", f$display)) f$display
  })))
  if (length(paths)) {
    # A finding about the run as a whole.
    add(NULL, "info", "absolute_paths", "repro",
        sprintf("%d file%s addressed by an absolute path", length(paths),
                if (length(paths) == 1L) " is" else "s are"),
        paste0("For example ", .pl_quote_vals(utils::head(paths, 2L)),
               ". The script only runs where that exact folder exists."))
  }
  invisible(NULL)
}

# One write, judged against the reads and writes that came before it.
# `written` maps a file to where it was last written; the updated map is
# returned.
.pl_rule_write <- function(x, io, add, written) {
  if (!identical(io$type, "write")) return(written)
  f <- x$files[[io$file]]
  node <- x$nodes[[io$node]]
  where <- .pl_stmt_where(x, x$statements[[io$stmt %||% ""]])
  # Whether it replaced what the file held is not always known, and is not
  # said then: see .pl_unchecked() for the file that was written before.
  unknown <- .pl_append_unknown(io)
  replaced <- !isTRUE(io$append) && !unknown
  if (isTRUE(io$overwrote_input)) {
    read <- Filter(function(r) identical(r$type, "read") && identical(r$file, io$file), x$io)
    add(node, "high", "raw_overwritten", "files",
        sprintf("%s() %s `%s`, a file this pipeline read as input", io$op,
                if (replaced) "overwrote" else if (unknown) "wrote to" else "added rows to",
                f$display),
        if (replaced) {
          "The original contents are gone: the pipeline can no longer be re-run from the same raw data."
        } else {
          "The file no longer holds what was read from it: run again, the pipeline starts from different data."
        },
        where = where, stmt = c(io$stmt, if (length(read)) read[[1L]]$stmt))
  } else if (!is.null(written[[io$file]]) && replaced) {
    add(node, "medium", "written_twice", "files",
        sprintf("`%s` is written twice in one run", f$display),
        if (nzchar(written[[io$file]]$where)) {
          sprintf("First at %s. Only the second version survives.", written[[io$file]]$where)
        } else {
          "Only the second version survives."
        },
        where = where, stmt = c(io$stmt, written[[io$file]]$stmt))
  }
  written[[io$file]] <- list(where = where, stmt = io$stmt)
  written
}

# Checks on the code itself, read from the statements that ran.
.pl_rules_code <- function(x, add) {
  state <- list(seeded = FALSE, told = FALSE)
  for (st in x$statements) {
    state <- .pl_rule_code(st, state, add, .pl_stmt_where(x, st))
  }
  invisible(NULL)
}

.pl_random_draws <- "\\b(sample|sample_n|sample_frac|slice_sample|runif|rnorm|rbinom|rpois|rexp|sample\\.int)\\s*\\("

# TRUE when a statement matters to the checks on code even though it touched
# no data frame: it sets a seed, draws random numbers or changes directory.
# Such statements are kept when the others are dropped from a console audit,
# or the report would not know that a seed had been set.
.pl_code_matters <- function(code) {
  if (is.null(code) || length(code) != 1L || is.na(code)) return(FALSE)
  code <- gsub("#[^\n]*", "", code)
  grepl("\\b(set\\.seed|setwd)\\s*\\(", code) ||
    grepl(.pl_random_draws, code, perl = TRUE)
}

# One statement, given whether a seed was set and whether the missing seed
# has been reported already; the updated state is returned.
.pl_rule_code <- function(st, state, add, where) {
  code <- st$code
  if (is.null(code) || is.na(code)) return(state)
  code <- gsub("#[^\n]*", "", code)
  if (grepl("\\bset\\.seed\\s*\\(", code)) state$seeded <- TRUE
  if (!state$seeded && !state$told && grepl(.pl_random_draws, code, perl = TRUE)) {
    state$told <- TRUE
    add(NULL, "medium", "unseeded_random", "repro",
        "Random numbers are drawn before any set.seed()",
        "The result differs from run to run, so it cannot be reproduced or compared with an earlier run.",
        where = where, stmt = st$id)
  }
  if (grepl("\\bsetwd\\s*\\(", code)) {
    add(NULL, "info", "setwd", "repro",
        "setwd() ties the script to one machine's folders",
        "Paths relative to the project root keep it portable.", where = where, stmt = st$id)
  }
  state
}


# ---- Coverage and outputs ---------------------------------------------------

# What the audit could not see. Reported alongside the flags so that an empty
# flag list is not read as proof that nothing is wrong.
.pl_coverage <- function(x) {
  out <- list()
  add <- function(kind, text, items = NULL) {
    out[[length(out) + 1L]] <<- list(kind = kind, text = text,
                                     items = utils::head(items, 6L),
                                     n = length(items))
    invisible(NULL)
  }
  visible <- Filter(function(n) is.null(n$nested_in), x$nodes)
  at <- function(n) paste0(.pl_where(x, n), "  ", .pl_trunc(n$label %||% n$op, 60L))

  soft <- Filter(function(n) n$class %in% c("modify", "untracked"), visible)
  if (length(soft)) {
    add("untracked",
        sprintf("%d step%s changed data outside the tracked verbs. Their result is profiled, but not what they did.",
                length(soft), .pl_s(length(soft))),
        vapply(soft, at, character(1L)))
  }
  loops <- Filter(function(st) isTRUE(st$overflow), x$statements)
  if (length(loops)) {
    add("collapsed",
        sprintf("%d statement%s repeated tracked verbs too many times to record each call; only the end state was kept.",
                length(loops), .pl_s(length(loops))),
        vapply(loops, function(st) .pl_stmt_where(x, st), character(1L)))
  }
  joins <- Filter(function(n) {
    # A join whose keys were not in memory is listed with what was not
    # examined, below.
    identical(n$class, "join") && is.null(n$diag$relation) &&
      !.pl_crosses(n$diag) && is.null(n$diag$unexamined) && !length(n$away)
  }, visible)
  if (length(joins)) {
    add("join", sprintf("%d join%s could not be checked for match rates (no plain equality keys).",
                        length(joins), .pl_s(length(joins))),
        vapply(joins, at, character(1L)))
  }
  conds <- Filter(function(n) {
    !is.null(n$diag$na_unchecked) && is.null(n$diag$unexamined) && !length(n$away)
  }, visible)
  if (length(conds)) {
    # A bare name is a function the condition calls; anything else is spelled out.
    why <- function(r) if (grepl("^[[:alnum:]._]+$", r)) paste0(r, "()") else r
    add("filter",
        sprintf("%d filter%s not checked for rows dropped by NA. Counting them means evaluating the condition again, and that is only done when it cannot run code of yours a second time.",
                length(conds), if (length(conds) == 1L) " was" else "s were"),
        vapply(conds, function(n) paste0(at(n), "  [", why(n$diag$na_unchecked), "]"),
               character(1L)))
  }
  profiles <- .pl_keyed(x$columns)
  sampled <- Filter(function(n) {
    any(vapply(n$cols, function(id) {
      p <- profiles[[id]]
      !.pl_is_unexamined(p) && isTRUE(p$approx)
    }, logical(1L)))
  }, visible)
  if (length(sampled)) {
    add("sampled",
        sprintf("%d table state%s too large to read every value of. Quartiles, distinct counts and the checks on text values come from an evenly spaced sample of rows, and the counts they give are estimates. Row counts, missing values, ranges and totals are exact.",
                length(sampled), if (length(sampled) == 1L) " is" else "s are"))
  }
  # A table that was not followed is listed on its own, below.
  left <- Filter(function(u) !identical(u$kind, "table"), x$unchecked)
  if (length(left)) {
    add("not_examined",
        sprintf("%d check%s not made, because what %s is about was not in memory when the audit looked. A reader that parses lazily (readr with `lazy = TRUE`, vroom) hands back columns whose values are worked out when something first reads them, and arrow converts its columns in the same way. The audit reads a column only once the pipeline has brought it into memory: reading it sooner would do work the script may never do, and raise the reader's warnings in the script's place. Nothing is known of what was not examined, and nothing is reported of it as fine. To have everything examined, read into memory: `lazy = FALSE` (readr), `altrep = FALSE` (vroom), `options(arrow.use_altrep = FALSE)` (arrow).",
                length(left), if (length(left) == 1L) " was" else "s were",
                if (length(left) == 1L) "it" else "each"),
        vapply(left, function(u) {
          cols <- if (length(u$columns)) paste0(" (", .pl_cols_text(u$columns), ")") else ""
          trimws(sprintf("%s  `%s`: %s%s", u$where %||% "", u$table, u$what, cols))
        }, character(1L)))
  }
  if (length(x$unreadable)) {
    add("unreadable",
        sprintf("%d table%s could not be looked at: the names or other attributes of the table were not in memory, so that not even its columns could be told apart. Nothing of such a table is read, and it is not followed: what was done to it, and what was made of it, is not in this report, and a table made from it is shown as one that comes from nowhere.",
                length(x$unreadable), .pl_s(length(x$unreadable))),
        unique(vapply(x$unreadable, function(e) {
          trimws(sprintf("%s  %s: a table of %s column%s",
                         .pl_stmt_where(x, x$statements[[e$stmt %||% ""]]), e$what,
                         .pl_n(e$ncol), .pl_s(e$ncol)))
        }, character(1L))))
  }
  if (length(x$foreign)) {
    n <- x$foreign_n %||% length(x$foreign)
    classes <- unique(vapply(x$foreign, function(e) e$class %||% "?", character(1L)))
    add("foreign",
        sprintf("%s call%s worked on tables that are not data frames (%s). A lazy or remote table is examined only from the point where it is collected into memory.",
                .pl_n(n), .pl_s(n), paste(classes, collapse = ", ")),
        unique(vapply(x$foreign, function(e) {
          trimws(paste0(.pl_stmt_where(x, x$statements[[e$stmt %||% ""]]), "  ", e$op, "()"))
        }, character(1L))))
  }
  if (length(x$displaced)) {
    masked <- unique(unlist(lapply(x$displaced, `[[`, "masked")))
    add("displaced",
        sprintf("During %d statement%s something attached an environment in front of the audit's own. Calls to the functions it also defines (%s) may be missing from that point to the end of the statement.",
                length(x$displaced), .pl_s(length(x$displaced)),
                paste(utils::head(masked, 6L), collapse = ", ")),
        unique(vapply(x$displaced, function(e) {
          .pl_stmt_where(x, x$statements[[e$stmt %||% ""]])
        }, character(1L))))
  }
  if (isTRUE(x$exit_unread)) {
    add("exit_status", "The script ended the session with a status that was not in memory when the audit looked. Whether that status says the run succeeded is not known.")
  }
  hidden <- length(x$nodes) - length(visible)
  if (hidden) {
    add("nested", sprintf("%d call%s made inside another verb (in a lambda or an expression) are recorded but not drawn.",
                          hidden, .pl_s(hidden)))
  }
  if (!length(x$keys)) {
    add("keys", "No keys were declared, so uniqueness was only examined for columns whose name suggests an identifier.")
  }
  if (is.null(x$drift)) {
    add("baseline", "No earlier run was supplied, so nothing is known about what changed since last time.")
  }
  if (length(x$notes)) {
    add("internal", sprintf("%d internal note%s from the tracer.", length(x$notes),
                            .pl_s(length(x$notes))), x$notes)
  }
  out
}

# What leaves the pipeline, with the unresolved flags upstream of each.
.pl_outputs <- function(x) {
  x$children <- .pl_children(x)
  x$via_file <- .pl_via_file(x)
  by_node <- list()
  for (f in x$flags) {
    if (is.null(f$node) || identical(f$severity, "info")) next
    by_node[[f$node]] <- c(by_node[[f$node]], f$id)
  }
  sev <- vapply(x$flags, `[[`, character(1L), "severity")
  names(sev) <- vapply(x$flags, `[[`, character(1L), "id")
  # Where a check was not made (.pl_unchecked()): no finding upstream of an
  # output is then no finding in what was examined, and is counted as that.
  not_made <- vapply(x$unchecked, function(u) u$node %||% "", character(1L))
  # A table that was not followed has no place in any lineage, and may be
  # upstream of anything: it counts against every output.
  adrift <- sum(!nzchar(not_made))
  describe <- function(kind, label, node, where) {
    lineage <- c(node$id, .pl_ancestors(x, node$id))
    ids <- unique(unlist(by_node[lineage], use.names = FALSE))
    list(kind = kind, label = label, node = node$id, where = where,
         nrow = node$nrow, ncol = node$ncol,
         high = sum(sev[ids] == "high"), medium = sum(sev[ids] == "medium"),
         flags = ids, unchecked = sum(not_made %in% lineage) + adrift)
  }
  out <- list()
  written <- character()
  for (io in x$io) {
    if (!identical(io$type, "write")) next
    node <- x$nodes[[io$node]]
    if (is.null(node)) next
    written <- c(written, node$id)
    out[[length(out) + 1L]] <- describe(
      "file", x$files[[io$file]]$display, node,
      .pl_stmt_where(x, x$statements[[io$stmt %||% ""]])
    )
  }
  # Tables nothing else uses are results too, even if they are never saved.
  for (node in x$nodes) {
    if (is.null(node$name) || !is.null(node$nested_in) || node$id %in% written) next
    if (length(x$children[[node$id]])) next
    out[[length(out) + 1L]] <- describe("table", .pl_node_title(x, node$id), node,
                                        .pl_where(x, node))
  }
  out
}

# How much each area had to look at, so a clean area can be told apart from
# one with nothing to check.
.pl_examined <- function(x) {
  visible <- Filter(function(n) is.null(n$nested_in), x$nodes)
  n_class <- function(cls) sum(vapply(visible, function(n) n$class %in% cls, logical(1L)))
  kinds <- vapply(x$columns, function(p) p$kind %||% "other", character(1L))
  n_io <- function(type) sum(vapply(x$io, function(e) identical(e$type, type), logical(1L)))
  # A declared key whose columns were not in memory was not checked.
  n_keys <- sum(vapply(visible, function(n) {
    sum(vapply(c(list(n$key), unname(n$more_keys)), function(key) {
      !is.null(key) && !.pl_is_unexamined(key$valid)
    }, logical(1L)))
  }, numeric(1L)))
  entry <- n_class(.pl_entry_classes)
  plural <- function(n, word) sprintf("%s %s%s", .pl_n(n), word, .pl_s(n))
  list(
    joins = plural(n_class("join"), "join"),
    keys = paste0(if (n_keys) paste0(plural(n_keys, "declared key"), " checked, ") else "",
                  plural(entry, "incoming table")),
    rows = plural(n_class(c("filter", "slice", "distinct", "drop_na")), "row-removing step"),
    missing = plural(length(visible), "step"),
    types = paste0(plural(n_io("read"), "file"), " read, ",
                   plural(n_class(c("mutate", "fill")), "column edit")),
    values = sprintf("%s text, %s numeric, %s date columns", .pl_n(sum(kinds == "chr")),
                     .pl_n(sum(kinds == "num")), .pl_n(sum(kinds == "date"))),
    files = sprintf("%s read, %s written", .pl_n(n_io("read")), .pl_n(n_io("write"))),
    # A table of which nothing could be read was not compared.
    drift = if (is.null(x$drift)) "no earlier run supplied" else
      sprintf("%s compared with %s",
              plural(sum(vapply(x$drift$tables, function(t) !identical(t$status, "unexamined"),
                                logical(1L))), "table"), x$drift$against),
    repro = plural(length(x$statements), "statement"),
    run = plural(length(x$statements), "statement")
  )
}


# ---- What was not examined --------------------------------------------------

# Every check that was not made because what it is about was not in memory
# when the audit looked (pipeline-gate.R), read off the markers the tracer
# left where a value was not taken. One record for each step and kind of
# check: the table, what was not checked, why, and the columns it is about.
#
# The rules say nothing of what was not examined. These records are what says
# it: in the list of what the audit could not see, next to each area of the
# report, and when two runs are compared, where a finding one run lacks is
# only gone, or new, if that run looked.
.pl_unchecked <- function(x) {
  out <- list()
  # Most kinds of check are known by their name to raise certain findings
  # (.pl_check_of). For a value that was not in memory it is the record that
  # says which could not be looked for: `unsaid`, as .pl_away() put it down, and
  # `paths`, the codes of those that are about the files of the run. It is the
  # path of a file that was not read then, and what is said of the files of a
  # run was not looked for in all of them.
  add <- function(node, kind, areas, what, why, columns = NULL, unsaid = NULL, paths = NULL) {
    out[[length(out) + 1L]] <<- list(
      node = node$id, table = .pl_valid_text(.pl_node_title(x, node$id)),
      where = .pl_where(x, node), kind = kind, area = areas[[1L]], areas = areas,
      what = what, why = why,
      columns = if (length(columns)) .pl_valid_text(columns),
      unsaid = unsaid, paths = if (length(paths)) paths
    )
    invisible(NULL)
  }
  why_of <- function(marker) .subset2(marker, "why") %||% ""
  profiles <- .pl_keyed(x$columns)
  # Every record names its table, which is looked for among a step's children.
  x$children <- .pl_children(x)
  for (node in x$nodes) {
    if (!is.null(node$nested_in) || isTRUE(node$abandoned)) next
    left <- vapply(node$cols, function(id) .pl_is_unexamined(profiles[[id]]), logical(1L))
    if (any(left)) {
      called <- node$col_names %||% character(length(node$cols))
      nameless <- is.na(called) | !nzchar(called)
      called[nameless] <- paste("column", which(nameless))
      add(node, "columns", c("missing", "values", "types", "keys"),
          if (sum(left) == 1L) "the values of the column" else "the values of the columns",
          why_of(profiles[[node$cols[[which(left)[[1L]]]]]]), called[left])
    }
    if (.pl_is_unexamined(node$dup_rows)) {
      add(node, "rows", "keys", "repeated rows", why_of(node$dup_rows))
    }
    for (key in c(list(node$key), unname(node$more_keys))) {
      if (!is.null(key) && .pl_is_unexamined(key$valid)) {
        add(node, "key", "keys", "the declared key", why_of(key$valid), key$columns)
      }
    }
    # A value the step was given, or names, that was wanted and was not in
    # memory (.pl_away()).
    if (length(node$away)) {
      # The name of an argument or a variable, or a few words for what has
      # none.
      given <- unlist(lapply(node$away, `[[`, "what"))
      given <- unique(gsub("`", "", .pl_valid_text(given), fixed = TRUE))
      why <- if (length(given) == 1L) "was" else "were"
      given <- paste(ifelse(grepl(" ", given, fixed = TRUE), given, paste0("`", given, "`")),
                     collapse = ", ")
      codes <- unlist(lapply(node$away, `[[`, "codes"))
      about <- vapply(.pl_value_codes, function(area) any(area %in% codes), logical(1L))
      add(node, "given",
          c(names(about)[about],
            if (.pl_all_unsaid(node)) .pl_class_areas[[node$class]] %||% "values"),
          sprintf("what %s did, as far as that depends on %s", .pl_step_called(node, "()"),
                  given),
          sprintf("%s %s not in memory when the audit looked", given, why),
          unsaid = lapply(node$away, function(a) {
            if (!is.null(a$columns)) a$columns <- .pl_valid_text(a$columns)
            a
          }),
          paths = intersect(.pl_resting_on$paths, codes))
    }
    # What was done with a table is not what was done to it: where it went is
    # said of the files of the run, and of nothing else.
    if (length(node$wrote_away)) {
      add(node, "given", "files",
          sprintf("where %s wrote the table", paste0(node$wrote_away, "()", collapse = ", ")),
          "the path depends on a value that was not in memory when the audit looked",
          paths = .pl_resting_on$paths)
    }
    if (length(node$append_away)) {
      add(node, "given", "files",
          sprintf("whether %s replaced what its file held",
                  paste0(node$append_away, "()", collapse = ", ")),
          "`append` was given by a value that was not in memory when the audit looked",
          unsaid = list(list(codes = "written_twice")))
    }
    if (node$class %in% .pl_generic_classes && length(node$changes$nas_left)) {
      add(node, "changes", "missing", "missing values that appeared at the step",
          sprintf("%s %s not examined both before and after the step",
                  .pl_cols_text(.pl_valid_text(node$changes$nas_left)),
                  if (length(node$changes$nas_left) == 1L) "was" else "were"),
          node$changes$nas_left)
    }
    d <- node$diag
    if (is.null(d)) next
    if (identical(node$class, "join") && length(d$unexamined)) {
      add(node, "join", "joins", "the matches and the keys of the join", d$why, d$unexamined)
    }
    if (identical(node$class, "filter") && length(d$unexamined)) {
      add(node, "filter", "missing", "rows dropped because the condition was missing",
          d$na_unchecked, d$unexamined)
    }
    if (.pl_is_unexamined(d$conflicting)) {
      add(node, "distinct", "keys", "rows that differ from the one that was kept",
          why_of(d$conflicting))
    }
    if (length(d$na_unexamined)) {
      add(node, "drop_na", "missing", "which columns the missing values were in",
          .pl_why_cols(d$na_unexamined), d$na_unexamined)
    }
    edits <- Filter(function(m) .pl_is_unexamined(m$na_new), d$modified)
    if (length(edits)) {
      add(node, "edit", c("types", "missing"), "values changed or lost by the step",
          why_of(edits[[1L]]$na_new), vapply(edits, `[[`, character(1L), "column"))
    }
    if (length(d$rm_unexamined)) {
      add(node, "na_rm", "missing", "missing values skipped with `na.rm = TRUE`",
          .pl_why_cols(d$rm_unexamined), d$rm_unexamined)
    }
    if (.pl_is_unexamined(d$problems)) {
      add(node, "problems", "types",
          if (isTRUE(d$met_problems > 0)) {
            "parsing problems in what nothing read"
          } else {
            "parsing problems"
          }, why_of(d$problems))
    }
  }
  # A table of which nothing could be read (.pl_followable()) is no node: it
  # was not followed. Whatever was done to it or made of it went unseen, in
  # every area that looks at tables.
  for (e in x$unreadable) {
    out[[length(out) + 1L]] <- list(
      node = NULL, table = .pl_valid_text(e$name %||% gsub("`", "", e$what, fixed = TRUE)),
      where = .pl_stmt_where(x, x$statements[[e$stmt %||% ""]]), kind = "table",
      area = "keys",
      areas = c("joins", "keys", "rows", "missing", "types", "values", "files", "repro"),
      what = sprintf("the table and what was made of it (%s column%s)", .pl_n(e$ncol),
                     .pl_s(e$ncol)),
      why = "its names or other attributes were not in memory when the audit looked",
      # A table that was not followed may have been written anywhere.
      columns = NULL, paths = .pl_resting_on$paths, named = !is.null(e$name)
    )
  }
  out
}

# The steps that have no rule of their own for missing values that appear:
# what they did to each column is read off its counts before and after.
.pl_generic_classes <- c("reshape", "bind", "setop", "untracked", "modify", "select")

# The steps by which a table enters the pipeline.
.pl_entry_classes <- c("read", "source", "collect")

# What a finding rests on, by its code: the table a step left (`table`), one
# of that table's columns (`column`), the paths of the files the run read and
# wrote (`paths`), or the code and the run as a whole (`run`). Every other one
# rests on what a step did, as worked out from what it was given (`step`).
#
# When two runs are compared, this is what says which of the checks that were
# not made could have found it (.pl_left_out()). It is read off the code and is
# not kept with a finding, so that it holds for an audit saved by any version.
.pl_resting_on <- list(
  table = c("empty_result", "key_absent", "key_invalid", "duplicate_rows", "pivot_list",
            "missing_rose", "still_grouped"),
  column = c("unnamed_columns", "similar_names", "all_missing", "constant", "category_variants",
             "padded", "na_words", "empty_strings", "text_number", "text_date", "near_unique",
             "inexact_number", "infinite", "nan", "sentinel", "negatives", "future_date",
             "ancient_date"),
  paths = c("raw_overwritten", "written_twice", "absolute_paths"),
  run = c("error", "error_caught", "warning", "setwd", "unseeded_random")
)

.pl_basis <- function(f) {
  for (basis in names(.pl_resting_on)) {
    if (f$code %in% .pl_resting_on[[basis]]) return(basis)
  }
  "step"
}

# The findings that can rest on a value a step was given, by the area of the
# report they belong to: what .pl_away() puts on record that it was wanted for.
.pl_value_codes <- list(
  joins = c("join_suffix", "join_float_key", "join_key_type", "join_na_keys", "join_recoverable",
            "join_row_growth", "join_many_to_many", "join_no_match", "join_unmatched",
            "join_rows_lost"),
  keys = c("distinct", "distinct_arbitrary"),
  missing = c("filter_na", "summary_na", "na_group", "na_rm"),
  types = c("types_guessed", "leading_zeros", "big_int"),
  values = "split_groups",
  files = c("raw_overwritten", "written_twice"),
  repro = "absolute_paths"
)

# TRUE for a step that was given something of which it is not known what the
# audit would have made of it, such as one of its tables: all it has to say of
# what the step did is then left unsaid.
.pl_all_unsaid <- function(node) {
  any(vapply(node$away, function(a) is.null(a$codes), logical(1L)))
}

# The areas of the report a step's own checks belong to, by its class.
.pl_class_areas <- list(
  join = "joins", filter = c("rows", "missing"), slice = "rows",
  distinct = c("rows", "keys"), drop_na = c("rows", "missing"),
  mutate = c("types", "missing"), fill = c("types", "missing"), summarise = "missing",
  bind = "types", read = c("types", "files"), write = "files"
)

# The check each finding comes from, by the finding's code, in the words the
# records of .pl_unchecked() use. A code that is not listed comes from a check
# that is always made: it rests on names, types or numbers of rows.
.pl_check_of <- list(
  join_float_key = "join", join_na_keys = "join",
  join_recoverable = "join", join_many_to_many = "join", join_row_growth = "join",
  join_no_match = "join", join_unmatched = "join", join_rows_lost = "join",
  filter_na = "filter", drop_na = "drop_na",
  distinct = "distinct", distinct_arbitrary = "distinct",
  coercion_na = "edit", na_introduced = "edit", na_filled = "edit",
  # Said of a changed type when nothing worse was found.
  factor_codes = "edit", type_changed = "edit",
  na_rm = "na_rm", missing_rose = "changes", parse_problems = "problems",
  leading_zeros = "text", big_int = "text",
  key_invalid = "key", duplicate_rows = "rows",
  summary_na = "columns", na_group = "columns", split_groups = "columns",
  all_missing = "columns", constant = "columns", category_variants = "columns",
  padded = "columns", na_words = "columns", empty_strings = "columns",
  text_number = "columns", text_date = "columns", near_unique = "columns",
  inexact_number = "columns", infinite = "columns", nan = "columns",
  sentinel = "columns", negatives = "columns", future_date = "columns",
  ancient_date = "columns"
)

# The checks that look at each column on its own: a finding is then about its
# column. The others look at a step once, and the columns are a detail of what
# they find.
.pl_by_column <- c("columns", "edit", "na_rm", "text")

# The findings about a step that list the columns they hold for, and that can be
# raised without all of the columns having been looked at.
.pl_lists_columns <- c("missing_rose", "types_guessed")

# The findings about the table a step left that are read off the first one it
# was given as well.
.pl_from_input <- c("empty_result", "missing_rose", "pivot_list")

# The ones that are looked for in a table that enters the pipeline, and in no
# other.
.pl_of_entry <- c("unnamed_columns", "similar_names", "all_missing", "constant", "text_date",
                  "near_unique", "duplicate_rows")

# TRUE when the check that raises finding `f` is the one the record `u` says
# was not made, both being about the same step.
.pl_covers <- function(u, f) {
  # Of a table that was not followed nothing was checked. It has no step, and
  # is known by its name.
  if (identical(u$kind, "table")) return(identical(.pl_unversioned(u$table), .pl_unversioned(f$table)))
  # A value that was not in memory was wanted for certain findings, or else for
  # all that is said of what the step did.
  if (identical(u$kind, "given")) {
    return(any(vapply(u$unsaid, function(a) {
      if (is.null(a$codes)) return(.pl_basis(f) == "step")
      f$code %in% a$codes && (is.null(a$columns) || f$code %in% .pl_lists_columns ||
                                any(unlist(f$columns) %in% a$columns))
    }, logical(1L))))
  }
  if (!identical(u$kind, .pl_check_of[[f$code]])) return(FALSE)
  # A table can have more than one declared key, under each of its names one.
  if (identical(u$kind, "key")) return(setequal(unlist(f$columns), u$columns))
  about <- unlist(f$columns)
  if (!u$kind %in% .pl_by_column || any(about %in% u$columns)) return(TRUE)
  # A column without a name is listed by its place.
  any(is.na(about) | !nzchar(about)) && any(grepl("^column [0-9]+$", u$columns))
}

# What each area of the report did not look at, in a few words, for the areas
# that left something out: said next to the area's verdict, so that an area
# with nothing flagged is not taken for one in which everything was examined.
.pl_unexamined_areas <- function(x) {
  left <- x$unchecked
  count <- function(area, kind) {
    sum(vapply(left, function(u) identical(u$kind, kind) && area %in% u$areas, logical(1L)))
  }
  say <- function(n, one, many) {
    if (n) sprintf("%s %s not examined", .pl_n(n), if (n == 1L) one else many)
  }
  # A column carried along from step to step is one column.
  unread <- names(x$columns)[vapply(x$columns, .pl_is_unexamined, logical(1L))]
  columns <- function(area) {
    ids <- unlist(lapply(left, function(u) {
      if (identical(u$kind, "columns") && area %in% u$areas) x$nodes[[u$node]]$cols
    }))
    say(length(intersect(ids, unread)), "column", "columns")
  }
  # A step given a value that was not in memory, and a table that was not
  # followed, in every area they belong to.
  apart <- function(area) {
    n <- count(area, "given")
    c(if (n) sprintf("%s step%s not checked in full, given a value that was not in memory",
                     .pl_n(n), .pl_s(n)),
      say(count(area, "table"), "table", "tables"))
  }
  n_drift <- length(unique(unlist(lapply(x$drift$tables, function(t) {
    if (!length(t$unchecked)) return(NULL)
    paste(t$name, vapply(t$unchecked, `[[`, character(1L), "column"), sep = "\r")
  }))))
  n_lost <- length(x$drift$unconfirmed)
  n_away <- sum(vapply(x$drift$tables, function(t) identical(t$status, "unexamined"), logical(1L)))
  # A path that was not read: what is said of where the files of a run are.
  n_paths <- sum(vapply(left, function(u) length(u$paths) > 0L && !identical(u$kind, "table"),
                        logical(1L)))
  parts <- list(
    joins = c(say(count("joins", "join"), "join", "joins"), apart("joins")),
    rows = apart("rows"),
    files = apart("files"),
    repro = c(if (n_paths) sprintf("%s file path%s not read", .pl_n(n_paths), .pl_s(n_paths)),
              say(count("repro", "table"), "table", "tables")),
    keys = c(say(count("keys", "key"), "declared key", "declared keys"),
             say(count("keys", "rows"), "table's repeated rows", "tables' repeated rows"),
             say(count("keys", "distinct"), "distinct()", "distinct() steps"),
             columns("keys"), apart("keys")),
    missing = c(columns("missing"),
                say(count("missing", "filter"), "filter's condition", "filters' conditions"),
                say(count("missing", "edit"), "column edit", "column edits"),
                say(count("missing", "na_rm") + count("missing", "drop_na"),
                    "step that skips missing values", "steps that skip missing values"),
                say(count("missing", "changes"), "step's new missing values",
                    "steps' new missing values"),
                apart("missing")),
    types = c(columns("types"),
              say(count("types", "edit"), "column edit", "column edits"),
              say(count("types", "problems"), "file's parsing problems",
                  "files' parsing problems"),
              apart("types")),
    values = c(columns("values"), apart("values")),
    drift = c(if (n_drift) sprintf("%s column%s not compared", .pl_n(n_drift), .pl_s(n_drift)),
              if (n_away) sprintf("%s table%s not compared", .pl_n(n_away), .pl_s(n_away)),
              if (n_lost) sprintf("%s earlier finding%s could not be looked for", .pl_n(n_lost),
                                  .pl_s(n_lost)))
  )
  parts <- lapply(parts, function(p) if (length(p)) paste(p, collapse = ", "))
  parts[!vapply(parts, is.null, logical(1L))]
}
