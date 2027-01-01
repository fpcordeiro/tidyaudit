# Pipeline audit: operation diagnostics.
#
# Computed at the exit of a tracked call, while its inputs and its result are
# both still available. Everything here is evidence, not judgement: counts,
# rates and examples are stored on the node, and the rules in
# pipeline-flags.R decide later what deserves a flag.

.pl_diagnose <- function(s, spec, node, inputs, value, frame, rec, orig) {
  # A step whose input was not followed (a table of which nothing could be
  # read, or something that is no data frame) has nothing to be set against.
  alone <- c("filter", "slice", "distinct", "drop_na", "mutate", "fill", "summarise")
  if (spec$class %in% alone && !length(inputs)) return(NULL)
  # What follows looks columns up by name.
  inputs <- Map(.pl_well_named, inputs, names(inputs))
  value <- .pl_well_named(value, "the result")
  switch(
    spec$class,
    join      = .pl_diag_join(s, spec, node, inputs, value, frame, rec),
    filter    = .pl_diag_filter(s, spec, node, inputs, value, frame, rec),
    slice     = ,
    distinct  = ,
    drop_na   = .pl_diag_rows(s, spec, node, inputs, value, frame),
    mutate    = ,
    fill      = .pl_diag_mutate(s, spec, node, inputs, value, frame),
    summarise = .pl_diag_summarise(s, spec, node, inputs, value, frame),
    bind      = .pl_diag_bind(spec, rec$bound, value),
    read      = .pl_diag_read(s, spec, node, value, frame, rec, orig),
    NULL
  )
}

.pl_col_prof <- function(s, node, column) {
  k <- match(column, node$col_names)
  if (is.na(k)) return(NULL)
  s$colprof[[node$cols[[k]]]]
}

# What is known of a column of a step's input once the step has run. `node`
# holds what was found when its table `df` was first looked at, and stays as
# it was recorded. A column that was not in memory then may be by now, the
# step itself having read it: it is examined here, once, for every step that
# takes the table in (pipeline-gate.R). Otherwise this is .pl_col_prof().
.pl_col_now <- function(s, node, df, column) {
  k <- match(column, node$col_names)
  if (is.na(k)) return(NULL)
  id <- node$cols[[k]]
  p <- s$colprof[[id]]
  if (!.pl_is_unexamined(p)) return(p)
  late <- get0(id, envir = s$late, inherits = FALSE)
  if (!is.null(late)) return(s$colprof[[late]])
  nms <- .pl_names(df)
  at <- if (identical(nms[k], column)) k else match(column, nms)
  if (is.na(at)) return(p)
  col <- .subset2(df, at)
  if (!.pl_in_memory(col)) return(p)
  fresh <- tryCatch(.pl_profile_column(col, s$opts), error = function(e) NULL)
  if (is.null(fresh)) return(p)
  s$col_seq <- s$col_seq + 1L
  new <- paste0("c", s$col_seq)
  assign(new, fresh, envir = s$colprof)
  assign(id, new, envir = s$late)
  fresh
}

.pl_key_values <- function(df, cols, n = 5L) {
  if (is.null(df) || !nrow(df)) return(NULL)
  df <- utils::head(df[cols], n)
  rows <- vapply(seq_len(nrow(df)), function(i) {
    paste(vapply(df[i, , drop = FALSE], function(v) {
      if (is.na(v)) "NA" else encodeString(.pl_trunc(as.character(v), 30L),
                                           quote = if (is.character(v) || is.factor(v)) '"' else "")
    }, character(1L)), collapse = ", ")
  }, character(1L))
  rows
}


# -- Joins --------------------------------------------------------------------

# `dots` are the arguments read from `...`, looked up with `[[` throughout:
# `$` would take `all.x` for `all` and `by.x` for `by`.
#
# NULL when the keys are not plain equalities, or cannot be read back from the
# call. FALSE when they were given by a value that is not in memory: the join
# has keys, and the audit does not know them. No names in `x` and `y` when the
# join has no keys.
.pl_join_by <- function(spec, x, y, frame, dots, unread = character()) {
  implicit <- FALSE
  # Keys given by a value that is not in memory are not read, and not guessed.
  # Nearly all that is said of a join rests on them.
  unknown <- function(...) {
    gone <- unique(unlist(lapply(list(...), .pl_gone)))
    .pl_away(gone, .pl_value_codes$joins)
    length(gone) > 0L
  }
  if (identical(spec$fn, "merge")) {
    # Keys given as an expression cannot be read, and are not guessed.
    if (any(c("by", "by.x", "by.y") %in% unread)) return(NULL)
    # `by = NULL` says that there are no keys, and so does an empty vector. To
    # data.table they say nothing, and what setkey() has set comes before the
    # names the tables share: first the keys that both have, unless `by` was an
    # empty vector.
    given <- names(dots)
    set <- NULL
    if (inherits(x, "data.table")) {
      set <- attr(x, "sorted")
      both <- if (is.null(dots[["by"]])) intersect(set, attr(y, "sorted"))
      if (length(both)) set <- both
      given <- given[!vapply(dots, function(v) is.null(v) || identical(v, character()), NA)]
    }
    or <- function(name, value) if (name %in% given) dots[[name]] else value
    by <- or("by", set %||% intersect(.pl_names(x), .pl_names(y)))
    by_x <- or("by.x", by)
    by_y <- or("by.y", by)
    if (unknown(by_x, by_y)) return(FALSE)
    if (!length(by_x) && !length(by_y)) return(list(x = character(), y = character()))
    if (!is.character(by_x) || !is.character(by_y) ||
        length(by_x) != length(by_y)) return(NULL)
    return(list(x = by_x, y = by_y,
                implicit = is.null(set) && !any(c("by", "by.x", "by.y") %in% given)))
  }
  by <- .pl_frame_get(frame, "by")
  if (unknown(by)) return(FALSE)
  if (is.null(by)) {
    common <- intersect(.pl_names(x), .pl_names(y))
    if (!length(common)) return(NULL)
    return(list(x = common, y = common, implicit = TRUE))
  }
  by <- .normalize_by(by)
  if (is.null(by)) return(NULL)
  nms <- names(by)
  by_x <- if (is.null(nms)) by else ifelse(nzchar(nms), nms, by)
  list(x = unname(by_x), y = unname(by), implicit = FALSE)
}

# The arguments that merge() takes after its two tables, in their order. The
# methods for data frames and for data.tables have the same.
.pl_merge_takes <- function(by, by.x, by.y, all, all.x, all.y, sort, suffixes, no.dups, ...) NULL

# TRUE for a join that paired every row with every row.
.pl_crosses <- function(d) identical(d$type, "cross_join") || isTRUE(d$crossed)

.pl_diag_join <- function(s, spec, node, inputs, value, frame, rec) {
  x <- inputs$x
  y <- inputs$y
  if (is.null(x) || is.null(y)) return(NULL)
  px <- s$nodes[[node$parents[[1L]]]]
  py <- s$nodes[[node$parents[[2L]]]]

  diag <- list(
    type = spec$fn,
    n_x = .pl_nrow(x), n_y = .pl_nrow(y), n_out = .pl_nrow(value)
  )
  read <- .pl_dots_values(rec, if (identical(spec$fn, "merge")) .pl_merge_takes)
  dots <- read$values
  unread <- read$unread
  given <- function(name) name %in% names(dots)
  # What says which rows without a match are kept, when it is not in memory.
  keeping <- character()
  if (identical(spec$fn, "merge")) {
    all_x <- dots[[if (given("all.x")) "all.x" else "all"]]
    all_y <- dots[[if (given("all.y")) "all.y" else "all"]]
    if (any(c("all", "all.x", "all.y") %in% unread)) {
      # Which rows are kept was written as an expression: not known.
      diag$type <- "merge"
    } else if (length(keeping <- unique(c(.pl_gone(all_x), .pl_gone(all_y))))) {
      diag$type <- "merge"
    } else {
      all_x <- isTRUE(all_x)
      all_y <- isTRUE(all_y)
      diag$type <- if (all_x && all_y) "merge (full)" else if (all_x) "merge (left)"
                   else if (all_y) "merge (right)" else "merge (inner)"
    }
  } else if (is.character(dots[["relationship"]])) {
    diag$declared <- dots[["relationship"]][[1L]]
  } else if (.pl_is_away(dots[["relationship"]])) {
    # Declared, and not read: NA.
    diag$declared <- NA_character_
  }
  if (identical(spec$fn, "cross_join")) return(diag)

  by <- .pl_join_by(spec, x, y, frame, dots, unread)
  if (isFALSE(by)) {
    # Not a join without keys to match: one whose keys were not read. The
    # step's record says which value that was (.pl_away()).
    diag$why <- "the keys of the join were given by a value that was not in memory when the audit looked"
    diag$note <- "The keys of the join were given by a value that was not in memory when the audit looked; match rates are not computed."
    return(diag)
  }
  if (is.null(by)) {
    diag$note <- "Join condition is not a plain equality; match rates are not computed."
    diag$why <- "the join condition is not a plain equality"
    return(diag)
  }
  if (!length(by$x)) {
    # No keys: every row was paired with every row, as cross_join() does. But
    # where one table is empty the rows of the other are kept, or are not.
    if (identical(spec$fn, "merge")) diag$type <- "merge"
    pairs <- as.numeric(diag$n_x) * diag$n_y
    diag$crossed <- !spec$fn %in% c("semi_join", "anti_join", "nest_join") &&
      isTRUE(pairs > 0 && pairs == diag$n_out)
    return(diag)
  }
  if (!all(by$x %in% .pl_names(x)) || !all(by$y %in% .pl_names(y))) return(diag)
  # Copies, for the reason given at .pl_col_names(): with `by = key(y)` this is
  # the vector that setnames() changes.
  diag$by_x <- by$x[seq_along(by$x)]
  diag$by_y <- by$y[seq_along(by$y)]
  diag$implicit_by <- by$implicit

  # Columns the join had to rename because both sides had them. One without a
  # name, `NA` in the record, was renamed by nobody, and nest_join() renames
  # none: its new column holds the rows of `y`.
  came <- c(.pl_names(x), .pl_names(y))
  diag$suffixed <- if (!identical(spec$fn, "nest_join")) setdiff(node$col_names, c(came, NA))
  if (length(came) == length(node$col_names)) {
    # Every column of both sides is there, so the call asked for the keys of
    # both (`keep = TRUE`). Keys of one name are then told apart by a suffix.
    is_key <- c(.pl_names(x) %in% by$x, .pl_names(y) %in% by$y)
    diag$suffixed <- setdiff(diag$suffixed, node$col_names[is_key])
  }
  diag$from_y <- setdiff(intersect(.pl_names(value), .pl_names(y)), .pl_names(x))

  # A key column that was not in memory when its table was recorded has a
  # profile that says so and nothing else. The join itself usually brings its
  # keys into memory, and they are examined here then, as the gate allows
  # (pipeline-gate.R). One that is still not in memory is left alone: its
  # type is known, and nothing else.
  ok_x <- .pl_cols_ok(x, by$x)
  ok_y <- .pl_cols_ok(y, by$y)
  key_info <- function(node, df, cols) {
    lapply(cols, function(col) {
      p <- .pl_col_now(s, node, df, col)
      if (is.null(p) || .pl_is_unexamined(p)) {
        return(list(column = col, type = p$type %||% NA_character_, n_na = NA_integer_,
                    float = FALSE))
      }
      list(column = col, type = p$type %||% NA_character_,
           n_na = p$n_na %||% NA_integer_,
           float = identical(p$kind, "num") && identical(p$type, "numeric") &&
             identical(p$whole, FALSE))
    })
  }
  diag$keys_x <- key_info(px, x, by$x)
  diag$keys_y <- key_info(py, y, by$y)

  if (!isTRUE(s$opts$join_checks)) return(diag)
  # Counting matches reads every key of both tables.
  if (!all(ok_x) || !all(ok_y)) {
    left <- unique(c(by$x[!ok_x], by$y[!ok_y]))
    diag$why <- "a key column was not in memory when the audit looked"
    diag$note <- "A key column was not in memory when the audit looked; match rates are not computed."
    diag$unexamined <- left
    return(diag)
  }

  # Whether a missing key matches a missing key. dplyr says so with
  # `na_matches`, merge() with `incomparables`; both match them by default.
  how <- if (identical(spec$fn, "merge")) "incomparables" else "na_matches"
  gone <- .pl_gone(dots[[how]])
  na_matches <- if (how %in% unread || length(gone)) {
    NA_character_
  } else if (identical(spec$fn, "merge")) {
    if (given(how) && anyNA(dots[[how]])) "never" else "na"
  } else {
    v <- dots[[how]]
    if (is.character(v) && length(v) && v[[1L]] %in% c("na", "never")) v[[1L]] else "na"
  }
  both_na <- function() {
    n <- function(keys) sum(vapply(keys, function(k) k$n_na %||% 0, numeric(1L)), na.rm = TRUE)
    n(diag$keys_x) > 0 && n(diag$keys_y) > 0
  }
  if (is.na(na_matches)) {
    # It only matters when both sides have missing keys to match.
    if (both_na()) {
      diag$note <- "How missing keys are matched could not be read from the call; match rates are not computed."
      diag$why <- "how missing keys are matched could not be read from the call"
      .pl_away(gone, setdiff(.pl_value_codes$joins, c("join_suffix", "join_float_key", "join_key_type")))
      return(diag)
    }
    na_matches <- "na"
  }
  diag$na_matches <- na_matches
  x <- .pl_part(x)
  y <- .pl_part(y)
  vj <- tryCatch(
    .pl_hush(validate_join(x, y, by = stats::setNames(by$y, by$x),
                           na_matches = na_matches)),
    error = function(e) NULL
  )
  if (is.null(vj)) return(diag)

  # Relationship among the keys that actually match. Keys repeated only among
  # unmatched rows cannot multiply anything, so they do not count.
  pairs <- vj$counts$n_matched_pairs
  matched_x <- vj$counts$x_rows - vj$counts$n_only_x
  matched_y <- vj$counts$y_rows - vj$counts$n_only_y
  diag$relation <- if (pairs == 0) {
    "no matches"
  } else {
    paste0(if (pairs > matched_y) "many" else "one", "-to-",
           if (pairs > matched_x) "many" else "one")
  }
  # Rows the join type yields when every match is unique. Comparing the
  # result with this, rather than with the input, still shows repeated
  # matches when dropped rows happen to cancel them out.
  kind <- diag$type
  diag$expected <- if (grepl("inner", kind)) matched_x
    else if (grepl("full", kind)) vj$counts$x_rows + vj$counts$n_only_y
    else if (grepl("right", kind)) vj$counts$y_rows
    else if (grepl("left", kind)) vj$counts$x_rows
    else NULL
  if (!is.null(diag$expected)) diag$extra <- diag$n_out - diag$expected
  diag$match_x   <- vj$counts$match_rate_x
  diag$match_y   <- vj$counts$match_rate_y
  diag$n_only_x  <- vj$counts$n_only_x
  diag$n_only_y  <- vj$counts$n_only_y
  diag$x_dups    <- vj$duplicates$x_has_dups
  diag$y_dups    <- vj$duplicates$y_has_dups
  diag$n_dup_keys_x <- nrow(vj$duplicates$x_dupe_keys)
  diag$n_dup_keys_y <- nrow(vj$duplicates$y_dupe_keys)
  # Whether repeated matches added rows, and what became of the rows without
  # one, is told by which of those are kept. A right join is told by the rows
  # of `y`, and any other by those of `x`. Where no key matched, that is all
  # there is to say.
  if (length(keeping) && diag$relation != "no matches") {
    may <- function(flag, value) .pl_is_away(flag) || isTRUE(flag) == value
    .pl_away(keeping, c(
      character(),
      switch(diag$relation,
             "many-to-many" = "join_many_to_many",
             "one-to-many" = "join_row_growth",
             "many-to-one" = if (may(all_x, FALSE) && may(all_y, TRUE)) "join_row_growth"),
      if (diag$n_only_x > 0) c(if (may(all_x, TRUE)) "join_unmatched", if (may(all_x, FALSE)) "join_rows_lost")
    ))
  }

  if (isTRUE(s$opts$values)) {
    diag$only_x <- .pl_key_values(vj$keys_only_in_x, by$x)
    diag$only_y <- .pl_key_values(vj$keys_only_in_y, by$x)
    if (diag$n_dup_keys_y > 0L) {
      diag$dup_y <- .pl_key_values(vj$duplicates$y_dupe_keys, by$y, 3L)
    }
  }

  diag$recoverable <- tryCatch(
    .pl_join_recoverable(s, vj, x, y, by),
    error = function(e) NULL
  )

  # Totals that moved because rows were duplicated or dropped by the join.
  if (!identical(diag$n_out, diag$n_x)) {
    sums <- list()
    for (col in intersect(px$col_names, node$col_names)) {
      # A total only means something for a measure, not for an identifier.
      if (col %in% by$x || grepl(.pl_id_like, tolower(.pl_valid_text(col)), perl = TRUE)) next
      a <- .pl_col_prof(s, px, col)
      b <- .pl_col_prof(s, node, col)
      if (!identical(a$kind, "num") || !identical(b$kind, "num") || isTRUE(a$unique)) next
      if (is.null(a$sum) || is.null(b$sum) || !is.finite(a$sum) || a$sum == 0) next
      rel <- (b$sum - a$sum) / abs(a$sum)
      if (abs(rel) > 1e-9) {
        sums[[length(sums) + 1L]] <- list(column = col, before = a$sum,
                                          after = b$sum, rel = rel)
      }
    }
    if (length(sums)) {
      ord <- order(-abs(vapply(sums, `[[`, numeric(1L), "rel")))
      diag$sums <- sums[utils::head(ord, 4L)]
    }
  }
  diag
}

# Unmatched keys that would match once case and surrounding whitespace are
# ignored: the most common reason a join silently loses rows.
.pl_join_recoverable <- function(s, vj, x, y, by) {
  only_x <- vj$keys_only_in_x
  if (is.null(only_x) || !nrow(only_x)) return(NULL)
  is_text <- function(col) is.character(col) || is.factor(col)
  text_x <- vapply(by$x, function(k) is_text(x[[k]]), logical(1L))
  text_y <- vapply(by$y, function(k) is_text(y[[k]]), logical(1L))
  if (!any(text_x & text_y)) return(NULL)

  keys_y <- dplyr::distinct(dplyr::ungroup(y)[by$y])
  if (nrow(keys_y) > 2000000L) return(NULL)
  names(keys_y) <- by$x
  norm <- function(d) {
    for (k in by$x[text_x & text_y]) d[[k]] <- .pl_normalize(d[[k]])
    d
  }
  count_col <- setdiff(names(only_x), c(by$x, by$y))
  count_col <- count_col[grepl("\\.x$", count_col)]
  rows <- if (length(count_col)) only_x[[count_col[[1L]]]] else rep(1L, nrow(only_x))

  left <- norm(as.data.frame(only_x[by$x], stringsAsFactors = FALSE))
  left$.pl_row <- seq_len(nrow(left))
  right <- norm(as.data.frame(keys_y, stringsAsFactors = FALSE))
  right$.pl_orig <- seq_len(nrow(right))
  right <- right[!duplicated(right[by$x]), , drop = FALSE]
  hit <- tryCatch(
    dplyr::inner_join(left, right, by = by$x, na_matches = "never"),
    error = function(e) NULL
  )
  if (is.null(hit) || !nrow(hit)) return(NULL)

  out <- list(n_keys = nrow(hit), n_rows = sum(rows[hit$.pl_row], na.rm = TRUE))
  if (isTRUE(s$opts$values)) {
    k <- by$x[text_x & text_y][[1L]]
    show <- utils::head(seq_len(nrow(hit)), 3L)
    out$examples <- lapply(show, function(i) {
      list(
        x = encodeString(.pl_trunc(as.character(only_x[[k]][hit$.pl_row[[i]]]), 30L),
                         quote = '"'),
        y = encodeString(.pl_trunc(as.character(keys_y[[k]][hit$.pl_orig[[i]]]), 30L),
                         quote = '"')
      )
    })
  }
  out
}


# -- Filters and other row-removing verbs -------------------------------------

.pl_diag_filter <- function(s, spec, node, inputs, value, frame, rec) {
  x <- inputs[[1L]]
  if (is.null(x)) return(NULL)
  n_in <- .pl_nrow(x)
  n_out <- .pl_nrow(value)
  diag <- list(n_in = n_in, n_out = n_out, dropped = n_in - n_out)
  exprs <- .pl_dots_exprs(frame)
  if (length(exprs)) {
    diag$condition <- paste(vapply(exprs, .pl_deparse, character(1L), max = 200L),
                            collapse = " & ")
  }

  # Rows whose condition is NA are dropped without a word. Counting them takes
  # evaluating the conditions once more on the input, which is only done when
  # that cannot run any code of the user's a second time (pipeline-pure.R).
  if (!identical(spec$fn, "filter") || diag$dropped <= 0L ||
      n_in > s$opts$filter_na_rows || !length(exprs)) {
    return(diag)
  }
  if (!is.null(.pl_by_expr(frame))) return(diag)
  # A condition with a name is something no filter takes.
  if (any(nzchar(names(exprs) %||% ""))) return(diag)
  # The conditions are captured as they were written, which runs nothing, and
  # what is injected into them is worked out by hand (pipeline-pure.R). They
  # are never captured the way the verb captured them: that runs it.
  quos <- .pl_capture(frame)
  if (is.null(quos)) return(diag)
  quos <- quos[!vapply(quos, rlang::quo_is_missing, logical(1L))]
  if (!length(quos) || any(nzchar(names(quos) %||% ""))) return(diag)
  ran <- .pl_conditions(quos)
  if (!is.null(ran$why)) {
    diag$na_unchecked <- ran$why
    return(diag)
  }
  quos <- ran$quos
  if (!length(quos)) return(diag)
  # Judged as they will run: after injection, each in its own environment.
  why <- .pl_pure(quos, rec$caller, .pl_pure_fns, data = x)
  left <- attr(why, "column")
  gone <- attr(why, "away")
  if (!isTRUE(why) && !length(left) && !length(gone)) {
    diag$na_unchecked <- why
    return(diag)
  }
  # Working the conditions out again reads the columns they name, and the
  # columns the table is grouped by: only when those are in memory
  # (pipeline-gate.R). A filter that read a column value by value has left it
  # where it was.
  groups <- intersect(.pl_groups(x), .pl_names(x))
  left <- union(left, groups[!.pl_cols_ok(x, groups)])
  if (length(left)) {
    diag$na_unchecked <- .pl_why_cols(left)
    diag$unexamined <- left
    return(diag)
  }
  if (length(gone)) {
    diag$na_unchecked <- as.vector(why)
    .pl_away(gone, "filter_na")
    return(diag)
  }
  names(quos) <- paste0(".pl_p", seq_along(quos))
  res <- tryCatch(
    .pl_hush(suppressMessages(dplyr::transmute(.pl_part(x), !!!quos))),
    error = function(e) NULL
  )
  if (is.null(res)) return(diag)
  preds <- lapply(names(quos), function(nm) res[[nm]])
  ok <- vapply(preds, function(p) is.logical(p) && length(p) == n_in, logical(1L))
  if (!all(ok)) return(diag)

  # A row is kept when every condition is TRUE, dropped when one is FALSE, and
  # lost to NA when none is FALSE and one is missing.
  if (all(vapply(preds, .pl_bare_lgl, logical(1L)))) {
    # Which is what `&` makes of plain logical vectors, in one pass.
    every <- Reduce(`&`, preds)
    kept <- sum(every, na.rm = TRUE)
    lost <- sum(is.na(every))
  } else {
    any_false <- Reduce(`|`, lapply(preds, function(p) !is.na(p) & !p))
    any_na <- Reduce(`|`, lapply(preds, is.na))
    kept <- sum(!any_false & !any_na)
    lost <- sum(any_na & !any_false)
  }
  # The conditions as worked out here must keep the rows the filter kept. If
  # they do not, they are not the conditions that ran, and nothing is said
  # about them.
  if (kept != n_out) {
    diag$na_unchecked <- "a condition that could not be worked out again"
    return(diag)
  }
  diag$na_dropped <- lost
  if (diag$na_dropped > 0L) {
    px <- s$nodes[[node$parents[[1L]]]]
    # The columns each condition reads, taken from the condition as it ran:
    # written through a helper, it reads `{{ cond }}` and names no column.
    vars <- unique(unlist(lapply(seq_along(quos), function(i) {
      if (anyNA(preds[[i]])) all.vars(rlang::quo_get_expr(quos[[i]])) else character()
    })))
    vars <- intersect(vars, px$col_names)
    diag$na_columns <- Filter(Negate(is.null), lapply(vars, function(v) {
      n <- .pl_na_of(.pl_col_now(s, px, x, v))
      if (isTRUE(n > 0)) list(column = v, n_na = n) else NULL
    }))
  }
  diag
}

# The `...` of a finished call as they were written, each with the
# environment it was written in. rlang::enquos0() captures without injecting,
# so nothing runs. The function is put into the call itself, so that nothing
# in the user's code is looked up to find it.
#
# Each comes back as the audit may have it (.pl_taken_expr()), or with `raw` as
# the script holds it, for the one place that looks for tables among them.
.pl_capture <- function(frame, raw = FALSE) {
  quos <- tryCatch(eval(as.call(list(rlang::enquos0, quote(...))), frame), error = function(e) NULL)
  if (raw || is.null(quos)) quos else lapply(quos, .pl_taken_expr)
}

.pl_diag_rows <- function(s, spec, node, inputs, value, frame = NULL) {
  x <- inputs[[1L]]
  if (is.null(x)) return(NULL)
  n_in <- .pl_nrow(x)
  n_out <- .pl_nrow(value)
  diag <- list(n_in = n_in, n_out = n_out, dropped = n_in - n_out)
  if (identical(spec$class, "distinct") && diag$dropped > 0L) {
    # Keeping whole rows for a subset of columns picks one row per key by
    # position; unless the rows were sorted first, that choice is arbitrary.
    cols <- .pl_dots_exprs(frame)
    diag$by <- vapply(cols, .pl_deparse, character(1L), max = 60L)
    keep_all <- length(cols) > 0L && .pl_frame_flag(frame, ".keep_all")
    parent <- s$nodes[[node$parents[[1L]]]]
    diag$sorted <- identical(parent$class, "arrange")
    if (is.na(keep_all) && !diag$sorted) {
      .pl_away(".keep_all", c("distinct", "distinct_arbitrary"))
    }
    # NA when it is not known.
    diag$keep_all <- keep_all
    # Dropping an exact copy loses nothing. Only rows that differ from the
    # one kept make the choice matter.
    # It takes every value of every column of the input: only when all of
    # them are in memory (pipeline-gate.R).
    if (isTRUE(keep_all) && !diag$sorted && as.double(n_in) * .pl_ncol(x) <= s$opts$dup_cells) {
      left <- .pl_names(x)[!.pl_cols_ok(x)]
      if (length(left)) {
        diag$conflicting <- .pl_unexamined(.pl_why_cols(left))
      } else {
        exact <- tryCatch(n_in - nrow(dplyr::distinct(dplyr::ungroup(x))),
                          error = function(e) NULL)
        if (!is.null(exact)) diag$conflicting <- max(0L, diag$dropped - exact)
      }
    }
  }
  if (identical(spec$class, "drop_na") && diag$dropped > 0L) {
    px <- s$nodes[[node$parents[[1L]]]]
    profiles <- lapply(px$col_names, function(col) .pl_col_now(s, px, x, col))
    left <- px$col_names[vapply(profiles, .pl_is_unexamined, logical(1L))]
    if (length(left)) {
      # Which columns the missing values were in is said of all of them or of
      # none: a list of the ones that happened to be counted would be read as
      # the whole of it.
      diag$na_unexamined <- left
    } else {
      nas <- lapply(seq_along(profiles), function(i) {
        n <- profiles[[i]]$n_na
        if (isTRUE(n > 0)) list(column = px$col_names[[i]], n_na = n) else NULL
      })
      nas <- Filter(Negate(is.null), nas)
      ord <- order(-vapply(nas, `[[`, numeric(1L), "n_na"))
      diag$na_columns <- nas[utils::head(ord, 6L)]
    }
  }
  diag
}


# TRUE for a logical vector and nothing more: no class whose methods could
# answer for it, no names or dimensions to carry along. What `&` and `|` make
# of such vectors is settled by their values alone.
.pl_bare_lgl <- function(x) is.logical(x) && is.null(attributes(x))


# -- Column-changing verbs ----------------------------------------------------

.pl_diag_mutate <- function(s, spec, node, inputs, value, frame) {
  x <- inputs[[1L]]
  if (is.null(x)) return(NULL)
  diag <- list()
  exprs <- .pl_dots_exprs(frame)
  if (length(exprs) && !is.null(names(exprs))) {
    named <- nzchar(names(exprs))
    diag$exprs <- lapply(which(named), function(i) {
      list(column = names(exprs)[[i]], expr = .pl_deparse(exprs[[i]], 160L))
    })
  }
  ch <- node$changes
  if (is.null(ch) || !length(ch$modified) || .pl_nrow(x) != .pl_nrow(value) ||
      .pl_nrow(x) > 5000000L) {
    return(if (length(diag)) diag else NULL)
  }

  ok_x <- .pl_cols_ok(x, ch$modified)
  ok_value <- .pl_cols_ok(value, ch$modified)
  diag$modified <- lapply(seq_along(ch$modified), function(i) {
    col <- ch$modified[[i]]
    out <- list(column = col)
    # The two columns are compared cell by cell, which reads both: only when
    # both are in memory (pipeline-gate.R). A conversion reads the old column
    # value by value, and may well leave it where it was.
    if (!ok_x[[i]] || !ok_value[[i]]) {
      out$na_new <- out$na_filled <- out$n_changed <- .pl_unexamined(.pl_why_cols(col))
      return(out)
    }
    a <- .subset2(x, col)
    b <- .subset2(value, col)
    if (!is.atomic(a) || !is.atomic(b) || length(a) != length(b)) return(out)
    na_a <- is.na(a)
    na_b <- is.na(b)
    out$na_new <- sum(!na_a & na_b)
    out$na_filled <- sum(na_a & !na_b)
    # as.numeric() on a factor gives the position of each level, not the
    # number its label spells.
    if (is.factor(a) && is.numeric(b) && !is.factor(b)) {
      out$factor_codes <- any(!na_b) && identical(as.numeric(b), as.numeric(unclass(a)))
      out$n_levels <- nlevels(a)
    }
    same_type <- identical(class(a), class(b))
    if (same_type || (is.numeric(a) && is.numeric(b))) {
      if (is.factor(a)) {
        a <- as.character(a)
        b <- as.character(b)
      }
      eq <- .pl_hush(a == b)
      # A cell changed unless the two values are equal or both are missing.
      both <- na_a & na_b
      out$n_changed <- if (.pl_bare_lgl(eq) && .pl_bare_lgl(both) && !anyNA(both) &&
                           length(eq) == length(both)) {
        # Counted from the cells that did not change: `|` is TRUE for exactly
        # those, when both sides are plain logical vectors.
        length(eq) - sum(eq | both, na.rm = TRUE)
      } else {
        sum(!(eq %in% TRUE) & !both)
      }
    }
    # Values that existed and are now missing: the fingerprint of a failed
    # conversion such as as.numeric("N/A").
    if (out$na_new > 0L && isTRUE(s$opts$values)) {
      lost <- unique(a[!na_a & na_b])
      out$lost <- .pl_trunc(utils::head(as.character(lost), 5L), 30L)
      out$n_lost_distinct <- length(lost)
    }
    out
  })
  diag
}

# Columns reduced with `na.rm = TRUE` while they still contained NAs. A flag
# that is not in memory may be TRUE: `gone` says what it is called.
.pl_na_rm_calls <- function(expr, cols) {
  found <- list()
  walk <- function(e) {
    if (!is.call(e)) return(invisible(NULL))
    args <- as.list(e)[-1L]
    nms <- names(args) %||% rep("", length(args))
    if ("na.rm" %in% nms) {
      flag <- args[[match("na.rm", nms)]]
      gone <- if (.pl_is_away(flag) && identical(flag$type, "logical")) flag$what
      if (isTRUE(flag) || identical(flag, quote(T)) || !is.null(gone)) {
        fn <- .audit_call_name(e[[1L]])
        vars <- intersect(unlist(lapply(args[nms != "na.rm"], all.vars)), cols)
        for (v in vars) {
          found[[length(found) + 1L]] <<- c(list(column = v, fn = fn),
                                            if (!is.null(gone)) list(gone = gone))
        }
      }
    }
    for (a in args) if (!missing(a)) walk(a)
    invisible(NULL)
  }
  walk(expr)
  found
}

# The columns a summary is computed within: the groups of its input, the
# columns given in `.by`, or for count() everything but the count. A result
# may well carry the name of an input column (`revenue = sum(revenue)`), so
# sharing a name says nothing. NULL when `.by` is more than a list of names:
# working out a selection would mean evaluating it. The marker for it when a
# name in it is not in memory.
.pl_summary_keys <- function(spec, x, value, frame) {
  if (spec$fn %in% c("count", "tally")) return(utils::head(.pl_names(value), -1L))
  # A wrapper around the verb (tidylog's, say) passes `.by` along in `...`.
  by <- .pl_by_expr(frame) %||% .pl_dots_exprs(frame)[[".by"]]
  if (is.null(by)) {
    return(intersect(.pl_groups(x), .pl_names(value)))
  }
  gone <- NULL
  named <- function(e) {
    if (is.symbol(e)) return(as.character(e))
    if (is.character(e)) return(e)
    if (.pl_is_away(e) && identical(e$type, "character")) {
      gone <<- e
      return(character())
    }
    if (is.call(e) && identical(e[[1L]], quote(c))) {
      parts <- lapply(as.list(e)[-1L], named)
      if (!any(vapply(parts, is.null, logical(1L)))) return(unlist(parts))
    }
    NULL
  }
  cols <- named(by)
  if (is.null(cols) || !all(cols %in% .pl_names(x)) || !all(cols %in% .pl_names(value))) {
    return(NULL)
  }
  # A copy, for the reason given at .pl_col_names(): `.by = !!key(x)`, say.
  if (is.null(gone)) cols[seq_along(cols)] else gone
}

.pl_diag_summarise <- function(s, spec, node, inputs, value, frame) {
  x <- inputs[[1L]]
  if (is.null(x)) return(NULL)
  px <- s$nodes[[node$parents[[1L]]]]
  keys <- .pl_summary_keys(spec, x, value, frame)
  gone <- .pl_gone(keys)
  if (length(gone)) keys <- NULL
  diag <- list(n_in = .pl_nrow(x), n_out = .pl_nrow(value), keys = keys %||% character())
  if (is.null(keys)) diag$keys_unknown <- TRUE

  exprs <- if (spec$fn %in% c("summarise", "summarize", "reframe")) {
    .pl_dots_exprs(frame)
  } else {
    list()
  }
  hidden <- list()
  unknown <- character()
  for (e in exprs) {
    for (hit in .pl_na_rm_calls(e, px$col_names)) {
      p <- .pl_col_now(s, px, x, hit$column)
      n <- .pl_na_of(p)
      if (!is.null(hit$gone)) {
        # Whether any were skipped is not known, of a column that has some or
        # may have.
        if (.pl_is_unexamined(p) || isTRUE(n > 0)) .pl_away(hit$gone, "na_rm", hit$column)
        next
      }
      # How many missing values `na.rm = TRUE` skipped is not known of a
      # column that was not examined.
      if (.pl_is_unexamined(p)) {
        unknown <- union(unknown, hit$column)
        next
      }
      if (isTRUE(n > 0)) {
        hit$n_na <- n
        hidden[[paste(hit$column, hit$fn)]] <- hit
      }
    }
  }
  if (length(hidden)) diag$na_rm <- unname(hidden)
  # Not a name that begins with `na_rm`: `$` matches a list's names by their
  # beginning, and `diag$na_rm` would find this one where there is no other.
  if (length(unknown)) diag$rm_unexamined <- unknown

  # Without knowing which columns are groups, a missing value cannot be put
  # down to a group or to a result, and a value written in two ways not to a
  # group.
  if (is.null(keys)) {
    has <- function(count) {
      Filter(function(col) {
        p <- .pl_col_prof(s, node, col)
        !.pl_is_unexamined(p) && isTRUE(p[[count]] > 0)
      }, .pl_names(value))
    }
    .pl_away(gone, c("summary_na", "na_group"), has("n_na"))
    .pl_away(gone, "split_groups", has("n_variant_groups"))
    return(diag)
  }
  na_keys <- list()
  na_results <- list()
  for (col in .pl_names(value)) {
    n <- .pl_na_of(.pl_col_prof(s, node, col))
    if (!isTRUE(n > 0)) next
    item <- list(column = col, n_na = n)
    if (col %in% keys) na_keys[[length(na_keys) + 1L]] <- item
    else na_results[[length(na_results) + 1L]] <- item
  }
  if (length(na_keys)) diag$na_keys <- na_keys
  if (length(na_results)) diag$na_results <- na_results
  diag
}

# `bound` is what .pl_dots_parents() learned about the inputs: every one of
# them counts here, whether or not the graph has room to draw it.
.pl_diag_bind <- function(spec, bound, value) {
  # One table passed on its own is no bind worth describing, unless that one
  # argument could not be read: it may well be a list of many.
  if (is.null(bound) || (bound$n < 2L && bound$unread == 0L)) return(NULL)
  known <- Filter(Negate(is.null), bound$known)
  diag <- list(n_inputs = bound$n,
               rows = vapply(known, function(k) as.integer(k$nrow), integer(1L)))
  # Inputs written as expressions that could not be matched to a step.
  if (bound$unread > 0L) diag$unread <- bound$unread
  if (identical(spec$fn, "bind_rows")) {
    # Rows that came from somewhere the audit did not see.
    gap <- .pl_nrow(value) - sum(diag$rows)
    if (gap != 0L) diag$unaccounted <- gap
    all_cols <- unique(unlist(lapply(known, `[[`, "names")))
    lacking <- vapply(all_cols, function(col) {
      sum(!vapply(known, function(k) col %in% k$names, logical(1L)))
    }, integer(1L), USE.NAMES = FALSE)
    # By position: nothing can be looked up by the name of a column without one.
    partial <- which(lacking > 0L)
    if (length(partial)) {
      diag$partial <- lapply(partial, function(i) {
        list(column = all_cols[[i]], missing_from = lacking[[i]])
      })
    }
  }
  diag
}


# -- Reading files ------------------------------------------------------------

# Arguments a finished call actually used. Unused ones are left out, which
# makes a repeated call fall back to the same defaults.
.pl_frame_args <- function(frame, fn) {
  out <- list()
  for (nm in setdiff(names(formals(fn)), "...")) {
    if (!exists(nm, envir = frame, inherits = FALSE) || !.pl_readable(frame, nm)) next
    val <- tryCatch(get(nm, envir = frame, inherits = FALSE),
                    error = function(e) .pl_missing)
    if (.pl_is_missing(val)) next
    # One that is not in memory is handed back as the marker for that.
    out[nm] <- list(.pl_taken(val, nm))
  }
  out
}

.pl_diag_read <- function(s, spec, node, value, frame, rec, orig) {
  path <- if (is.list(rec$path)) rec$path[[1L]] else .pl_io_path(rec, spec, frame, orig)
  diag <- list()
  if ((identical(spec$pkg, "readr") && !identical(spec$fn, "read_rds")) ||
      identical(spec$key, "vroom::vroom")) {
    # Only whether it was given.
    diag$types_declared <- !is.null(.pl_frame_get(frame, "col_types", raw = TRUE))
    # Asking the reader for all of its parsing problems makes it parse the
    # whole file. That is done only for a table whose columns are all in
    # memory, where there is nothing left to parse: the count is the count.
    # Of a table read lazily the count is not taken. What the reader left on
    # it to be asked through is kept, and the reader is asked later what it
    # has met so far, which reads nothing; see .pl_met_problems().
    probs <- attr(value, "problems")
    left <- .pl_names(value)[!.pl_cols_ok(value)]
    if (!is.null(probs) && length(left)) {
      diag$problems <- .pl_unexamined(
        "the file was read lazily, and what nothing has read has not been parsed"
      )
      s$probs[[node$id]] <- probs
    } else {
      diag$problems <- tryCatch({
        if (is.null(probs)) 0L else nrow(get("problems", asNamespace(spec$pkg))(value))
      }, error = function(e) 0L)
    }
  } else if (identical(spec$pkg, "utils")) {
    # read.table() takes `colClasses` itself. read.csv() and its like pass it
    # on in `...`, and one written as an expression is still one that was given.
    dots <- .pl_dots_values(rec)
    given <- .pl_frame_get(frame, "colClasses") %||% dots$values[["colClasses"]]
    gone <- .pl_gone(given)
    # One with a class is asked nothing: is.na() of it is a method, and a
    # script can write that method. One that is not in memory may leave every
    # type to be guessed: NA.
    diag$types_declared <- if (length(gone)) NA else {
      "colClasses" %in% dots$unread ||
        (!is.null(given) && (!.pl_inert(given) || !all(is.na(given))))
    }
    .pl_away(gone, "types_guessed")
  }
  text_reader <- (identical(spec$pkg, "readr") &&
                    spec$fn %in% c("read_csv", "read_csv2", "read_tsv", "read_delim")) ||
    identical(spec$pkg, "utils")
  # The text of the file says more of a column that was made a number, for
  # which it has to be read a second time. `unsaid` puts on record what kept
  # that from being done, for all of them but the ones that were found there.
  # Where the types were guessed, the columns that is said of are not known then
  # either: one that lost its zeros is not among them.
  unsaid <- function(gone, but = character()) {
    number <- function(col) .pl_numeric_column(.pl_col_prof(s, node, col))
    cols <- Filter(number, setdiff(node$col_names, but))
    .pl_away(gone, c("leading_zeros", "big_int"), cols)
    .pl_away(gone, "types_guessed", cols)
  }
  if (!text_reader || node$nrow == 0L || isTRUE(diag$types_declared)) {
    # Not wanted.
  } else if (is.na(diag$types_declared)) {
    unsaid(gone)
  } else if (.pl_is_away(path)) {
    unsaid(path$what)
  } else if (identical(.pl_path_info(path)$kind, "file") && .pl_regular_file(path)) {
    # Only a file that stays where it is can be read a second time: what came
    # down a pipe is gone, and opening one again waits for somebody to write.
    raw <- tryCatch(
      suppressWarnings(suppressMessages(
        .pl_peek_text(spec, frame, rec, orig, path, rows = node$nrow, unsaid = unsaid)
      )),
      error = function(e) {
        .pl_note(s, paste0("could not read the input of ", spec$fn, "() a second time"), e)
        NULL
      }
    )
    if (is.data.frame(raw)) {
      found <- .pl_compare_raw(s, node, raw)
      diag <- c(diag, found)
    }
  }
  if (length(diag)) diag else NULL
}

# The first rows of a delimited file exactly as written, read with the same
# options but with every column kept as text. NULL when that cannot be done
# without running code or without guessing at an option.
#
# The file is read no further than it was read the first time: at most `rows`
# rows, the number the reader returned. What lies beyond them is not in the
# table, and has no place in what is said about it.
#
# Every option is handed back as the value it was, never as an expression: a
# call held in a variable is data to the reader that was given it, and would
# be run if it were put into a call again. An option whose value is more than
# plain data (a function, a call, an object with methods) is not handed back
# at all, and neither is one that could not be read: the file is then left
# alone, because reading it with one option missing is reading another file.
# When all that is in the way is an option that is not in memory, `unsaid` is
# told what it is called.
.pl_peek_text <- function(spec, frame, rec, orig, path, rows, unsaid) {
  limit <- min(2000, rows)
  repair <- NULL
  # TRUE when these options, some of which are known to be `fine`, can be
  # handed back.
  plain <- function(args, fine = character()) {
    gone <- lapply(args, .pl_gone)
    known <- args[!lengths(gone) & !names(args) %in% fine]
    if (!all(vapply(known, .pl_inert, logical(1L)))) return(FALSE)
    unsaid(unlist(gone))
    !any(lengths(gone))
  }
  if (identical(spec$pkg, "readr")) {
    args <- .pl_frame_args(frame, orig)
    # Set below, whatever the call said.
    args[c("col_types", "col_select", "n_max", "show_col_types", "progress", "lazy")] <- NULL
    # A function that repairs names is the user's code, and only the names
    # depend on it: the file is read without it.
    repair <- args$name_repair
    if (!.pl_inert(repair)) args$name_repair <- NULL
    # readr's own description of a locale, as locale() returns it.
    if (!plain(args, if (identical(oldClass(args$locale), "locale")) "locale")) return(NULL)
    ns <- asNamespace("readr")
    args$col_types <- get("cols", ns)(.default = get("col_character", ns)())
    args$n_max <- limit
    args$show_col_types <- FALSE
    args$progress <- FALSE
    args$lazy <- FALSE
    args <- args[intersect(names(args), names(formals(orig)))]
  } else {
    if (identical(spec$fn, "read.table")) {
      # read.table() works on its own arguments as it goes: `file` becomes a
      # connection, `row.names` the names themselves. Its frame no longer
      # holds what it was given, so that is read from the call.
      args <- .pl_call_values(rec, orig, skip = spec$path)
      if (is.null(args)) return(NULL)
    } else {
      args <- .pl_frame_args(frame, orig)
      extra <- .pl_dots_values(rec)
      if (length(extra$unread) || !all(nzchar(names(extra$values)))) return(NULL)
      args <- c(args, extra$values)
      args <- args[!duplicated(names(args))]
    }
    args[c("colClasses", "nrows")] <- NULL
    if (!plain(args)) return(NULL)
    args$colClasses <- "character"
    args$nrows <- limit
  }
  args[[spec$path]] <- path
  raw <- do.call(orig, args, quote = TRUE)
  # A column that goes by another name there is not found.
  unsaid(.pl_gone(repair), but = names(raw))
  raw
}

# TRUE for a value that is data and nothing else: using it cannot run code.
# NULL, a vector without a class, or a plain list of such.
.pl_inert <- function(value) {
  if (is.null(value)) return(TRUE)
  # Nor is a value used, by the audit, while it is not in memory.
  if (!.pl_in_memory(value)) return(FALSE)
  if (isS4(value) || !is.null(oldClass(value))) return(FALSE)
  if (is.atomic(value)) return(TRUE)
  is.list(value) && all(vapply(value, .pl_inert, logical(1L)))
}

# The arguments of a finished call as they were written, each one that can be
# had for free: a constant, or a variable that already holds a value, or the
# marker for one that is not in memory. NULL as soon as one of them is
# anything else, so that a call is never repeated with an argument missing.
# `skip` names arguments the caller supplies itself.
.pl_call_values <- function(rec, fn, skip = character()) {
  matched <- .pl_match_call(fn, rec$call)
  if (is.null(matched)) return(NULL)
  args <- as.list(matched)[-1L]
  nms <- names(args) %||% rep("", length(args))
  out <- list()
  for (i in seq_along(args)) {
    if (nms[[i]] %in% skip) next
    if (!nzchar(nms[[i]])) return(NULL)
    value <- .pl_safe_value(args[[i]], rec$caller)
    if (.pl_is_missing(value) && !.pl_is_away(value)) return(NULL)
    out[nms[[i]]] <- list(value)
  }
  out
}

# TRUE for the profile of a column of numbers, examined or not: the type of a
# column is known without reading it.
.pl_numeric_column <- function(p) {
  identical(p$kind, "num") ||
    (.pl_is_unexamined(p) && isTRUE(p$type %in% c("numeric", "integer")))
}

# A reader that parses lazily has met only some of the values it cannot parse
# when the call that read the file returns: usually none, since nothing has
# been read. It can be asked what it has met so far without reading anything,
# through what it left on the table for the purpose, which outlives the table:
# a file read and used inside one expression is gone when the statement ends.
# The audit asks at the end of the statement that read the file, and when it
# ends. (A reader that has let go of it all by then, as the session closes,
# answers with an error.) What it learns is one-sided: `n` problems met are at
# least `n`, and none met says nothing of what nobody read. So only a count
# above zero is kept (`met_problems`), next to the count that was not taken
# (`problems`).
.pl_met_problems <- function(s, id) {
  node <- s$nodes[[id]]
  if (is.null(node) || !.pl_is_unexamined(node$diag$problems)) return(invisible(NULL))
  n <- .pl_reader_problems(s$probs[[id]])
  if (is.null(n) || !isTRUE(n > 0L) || identical(node$diag$met_problems, n)) {
    return(invisible(NULL))
  }
  node$diag$met_problems <- n
  s$nodes[[id]] <- node
  invisible(NULL)
}

# How many values the reader has met so far that it could not parse, asked of
# what it left on a table for the purpose. NULL when it cannot be asked.
.pl_reader_problems <- function(left) {
  if (is.null(left) || !isNamespaceLoaded("vroom")) return(NULL)
  # problems() takes a table of the reader's and looks at nothing else of it.
  table <- structure(list(), class = c("tbl_df", "tbl", "data.frame"),
                     row.names = integer(), problems = left)
  tryCatch(as.integer(nrow(get("problems", asNamespace("vroom"))(table, lazy = TRUE))),
           error = function(e) NULL)
}

# What type guessing cost: leading zeros and digits beyond double precision.
.pl_compare_raw <- function(s, node, raw) {
  zeros <- list()
  big <- list()
  for (col in intersect(names(raw), node$col_names)) {
    p <- .pl_col_prof(s, node, col)
    # A column that was not read was made a number if that is its type.
    if (!.pl_numeric_column(p)) next
    txt <- raw[[col]]
    txt <- txt[!is.na(txt)]
    if (!length(txt)) next
    lead <- grepl("^0[0-9]+$", txt)
    if (any(lead)) {
      zeros[[length(zeros) + 1L]] <- list(
        column = col, share = mean(lead),
        examples = if (isTRUE(s$opts$values)) utils::head(unique(txt[lead]), 3L)
      )
    }
    long <- grepl("^[0-9]{16,}$", txt)
    if (any(long)) {
      big[[length(big) + 1L]] <- list(
        column = col, share = mean(long),
        examples = if (isTRUE(s$opts$values)) utils::head(unique(txt[long]), 2L)
      )
    }
  }
  out <- list()
  if (length(zeros)) out$lost_zeros <- zeros
  if (length(big)) out$big_ints <- big
  out
}
