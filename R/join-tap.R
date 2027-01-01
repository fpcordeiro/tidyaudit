#' Operation-Aware Join Taps
#'
#' @description
#' Deprecated since tidyaudit 0.3.0. Please use [audit_pipeline()] instead, or
#' [validate_join()] to check a single join.
#'
#' Each function does the dplyr join of the same name and adds a snapshot of the
#' result to the trail. For a join on equal keys, with `by` given by name, the
#' snapshot also has the match rates, the relationship between the tables and
#' whether keys repeat.
#'
#' @inheritParams audit_tap
#' @param .data,y Data frames to join.
#' @param ... Passed on to the dplyr join, such as `by`, `multiple` or `suffix`.
#' @param .trail An audit trail made by [audit_trail()]. Without one, only the
#'   join is done.
#' @param .label Name of the snapshot, which must be new in the trail. Defaults
#'   to the join and the number of the snapshot, such as `"left_join_2"`.
#' @param .stat Unquoted name of a numeric column that both tables have. It is
#'   added up over the matched and the unmatched rows, as in [validate_join()].
#'   Without a trail, this prints the result of [validate_join()].
#'
#' @returns The joined table.
#'
#' @examples
#' orders <- data.frame(id = 1:4, amount = c(100, 200, 300, 400))
#' customers <- data.frame(id = c(2, 3, 5), name = c("A", "B", "C"))
#'
#' trail <- audit_trail("example")
#' orders |>
#'   audit_tap(trail, "raw") |>
#'   left_join_tap(customers, by = "id", .trail = trail, .label = "joined")
#' trail
#'
#' @family operation taps
#' @name join_tap
NULL

#' @rdname join_tap
#' @export
left_join_tap <- function(.data, y, ..., .trail = NULL, .label = NULL,
                          .stat = NULL, .numeric_summary = TRUE,
                          .cols_include = NULL, .cols_exclude = NULL) {
  data_expr <- substitute(.data)
  y_name <- deparse1(substitute(y))
  stat_name <- .join_stat_name(rlang::enquo(.stat))

  .join_tap_impl(
    .data, y, ..., .trail = .trail, .label = .label, .stat = stat_name,
    .join_fn = dplyr::left_join, .join_type = "left_join",
    .data_expr = data_expr, .y_name = y_name,
    .numeric_summary = .numeric_summary,
    .cols_include = .cols_include, .cols_exclude = .cols_exclude
  )
}

#' @rdname join_tap
#' @export
right_join_tap <- function(.data, y, ..., .trail = NULL, .label = NULL,
                           .stat = NULL, .numeric_summary = TRUE,
                           .cols_include = NULL, .cols_exclude = NULL) {
  data_expr <- substitute(.data)
  y_name <- deparse1(substitute(y))
  stat_name <- .join_stat_name(rlang::enquo(.stat))

  .join_tap_impl(
    .data, y, ..., .trail = .trail, .label = .label, .stat = stat_name,
    .join_fn = dplyr::right_join, .join_type = "right_join",
    .data_expr = data_expr, .y_name = y_name,
    .numeric_summary = .numeric_summary,
    .cols_include = .cols_include, .cols_exclude = .cols_exclude
  )
}

#' @rdname join_tap
#' @export
inner_join_tap <- function(.data, y, ..., .trail = NULL, .label = NULL,
                           .stat = NULL, .numeric_summary = TRUE,
                           .cols_include = NULL, .cols_exclude = NULL) {
  data_expr <- substitute(.data)
  y_name <- deparse1(substitute(y))
  stat_name <- .join_stat_name(rlang::enquo(.stat))

  .join_tap_impl(
    .data, y, ..., .trail = .trail, .label = .label, .stat = stat_name,
    .join_fn = dplyr::inner_join, .join_type = "inner_join",
    .data_expr = data_expr, .y_name = y_name,
    .numeric_summary = .numeric_summary,
    .cols_include = .cols_include, .cols_exclude = .cols_exclude
  )
}

#' @rdname join_tap
#' @export
full_join_tap <- function(.data, y, ..., .trail = NULL, .label = NULL,
                          .stat = NULL, .numeric_summary = TRUE,
                          .cols_include = NULL, .cols_exclude = NULL) {
  data_expr <- substitute(.data)
  y_name <- deparse1(substitute(y))
  stat_name <- .join_stat_name(rlang::enquo(.stat))

  .join_tap_impl(
    .data, y, ..., .trail = .trail, .label = .label, .stat = stat_name,
    .join_fn = dplyr::full_join, .join_type = "full_join",
    .data_expr = data_expr, .y_name = y_name,
    .numeric_summary = .numeric_summary,
    .cols_include = .cols_include, .cols_exclude = .cols_exclude
  )
}

#' @rdname join_tap
#' @export
anti_join_tap <- function(.data, y, ..., .trail = NULL, .label = NULL,
                          .stat = NULL, .numeric_summary = TRUE,
                          .cols_include = NULL, .cols_exclude = NULL) {
  data_expr <- substitute(.data)
  y_name <- deparse1(substitute(y))
  stat_name <- .join_stat_name(rlang::enquo(.stat))

  .join_tap_impl(
    .data, y, ..., .trail = .trail, .label = .label, .stat = stat_name,
    .join_fn = dplyr::anti_join, .join_type = "anti_join",
    .data_expr = data_expr, .y_name = y_name,
    .numeric_summary = .numeric_summary,
    .cols_include = .cols_include, .cols_exclude = .cols_exclude
  )
}

#' @rdname join_tap
#' @export
semi_join_tap <- function(.data, y, ..., .trail = NULL, .label = NULL,
                          .stat = NULL, .numeric_summary = TRUE,
                          .cols_include = NULL, .cols_exclude = NULL) {
  data_expr <- substitute(.data)
  y_name <- deparse1(substitute(y))
  stat_name <- .join_stat_name(rlang::enquo(.stat))

  .join_tap_impl(
    .data, y, ..., .trail = .trail, .label = .label, .stat = stat_name,
    .join_fn = dplyr::semi_join, .join_type = "semi_join",
    .data_expr = data_expr, .y_name = y_name,
    .numeric_summary = .numeric_summary,
    .cols_include = .cols_include, .cols_exclude = .cols_exclude
  )
}

# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------

# Capture a shared column name without evaluating a bare name in the caller.
.join_stat_name <- function(stat) {
  if (rlang::quo_is_null(stat)) return(NULL)
  expr <- rlang::quo_get_expr(stat)
  if (is.character(expr)) expr else rlang::as_label(stat)
}

#' Normalize `by` Into a Named Character Vector
#'
#' Converts `by` into a named character vector suitable for [validate_join()].
#' Returns `NULL` for non-equi join expressions or unrecognised types.
#'
#' @param by A character vector, named character vector, `dplyr_join_by`
#'   object, or `NULL`.
#'
#' @returns A named character vector, or `NULL`.
#'
#' @noRd
.normalize_by <- function(by) {
  if (is.null(by)) return(NULL)

  if (is.character(by)) return(by)

  if (inherits(by, "dplyr_join_by")) {
    return(tryCatch({
      if (all(by$condition == "==")) {
        setNames(by$y, by$x)
      } else {
        NULL
      }
    }, error = function(e) NULL))
  }

  NULL
}

# Both tap paths use the same equality keys and missing-value policy.
.validate_tap_join <- function(.data, y, args, stat, warn = FALSE) {
  by <- .normalize_by(args[["by"]])
  if (is.null(by)) return(NULL)

  # Only validation is best-effort. Do not retry a failed input expression.
  force(.data)
  force(y)
  tryCatch(
    validate_join(.data, y, by = by, stat = stat,
                  na_matches = args[["na_matches"]] %||% "na"),
    error = function(e) {
      if (warn) {
        err_msg <- conditionMessage(e)
        cli::cli_warn("validate_join() failed: {err_msg}")
      }
      NULL
    }
  )
}

#' Handle NULL-Trail Join Case
#'
#' When `.trail` is NULL, perform a plain join with optional validate_join
#' diagnostics.
#'
#' @noRd
.join_tap_no_trail <- function(.data, y, ..., .label, .stat, .join_fn) {
  if (!is.null(.label)) {
    cli::cli_warn("{.arg .label} is ignored when {.arg .trail} is NULL.")
  }
  if (!is.null(.stat)) {
    vj <- .validate_tap_join(.data, y, list(...), .stat, warn = TRUE)
    if (!is.null(vj)) print(vj)
  }
  .join_fn(.data, y, ...)
}

#' Shared Implementation for Join Taps
#'
#' Internal helper used by all six `*_join_tap()` functions. Handles
#' diagnostics, snapshot creation, and trail recording.
#'
#' @param .data Left table.
#' @param y Right table.
#' @param ... Forwarded dplyr join arguments.
#' @param .trail An audit_trail or NULL.
#' @param .label Label or NULL.
#' @param .stat Stat column name or NULL.
#' @param .join_fn The dplyr join function.
#' @param .join_type Character name of the join type.
#' @param .data_expr Unevaluated expression for pipeline capture.
#' @param .y_name Deparsed name of `y`.
#'
#' @returns The join result.
#'
#' @noRd
.join_tap_impl <- function(.data, y, ..., .trail, .label, .stat,
                           .join_fn, .join_type, .data_expr, .y_name,
                           .numeric_summary = TRUE,
                           .cols_include = NULL, .cols_exclude = NULL) {
  .deprecate_trail()
  if (is.null(.trail)) {
    return(.join_tap_no_trail(.data, y, ..., .label = .label, .stat = .stat,
                              .join_fn = .join_fn))
  }
  if (!inherits(.trail, "audit_trail")) {
    cli::cli_abort("{.arg .trail} must be an {.cls audit_trail} object.",
                   call = rlang::caller_env())
  }

  # Finish earlier taps in a nested pipe before reading any trail state.
  force(.data)
  if (!is.data.frame(.data)) {
    cli::cli_abort(
      "{.arg .data} must be a data.frame or tibble, not {.cls {class(.data)}}."
    )
  }

  # Validate .label
  if (!is.null(.label)) {
    if (!is.character(.label) || length(.label) != 1L || is.na(.label)) {
      cli::cli_abort("{.arg .label} must be a single character string or NULL.")
    }
  }

  vj <- .validate_tap_join(.data, y, list(...), .stat)

  # Perform the actual join
  result <- .join_fn(.data, y, ...)

  # Auto-generate label if not provided
  index <- length(.trail$snapshots) + 1L
  if (is.null(.label)) {
    .label <- paste0(.join_type, "_", index)
  }

  # Check label uniqueness
  if (.label %in% .trail$labels) {
    trail_name <- .trail$name
    label_val <- .label
    cli::cli_abort(
      "Label {.val {label_val}} already exists in trail {.val {trail_name}}."
    )
  }

  # Build snapshot of the join result
  snap <- .build_snapshot(result, label = .label, index = index,
                          .numeric_summary = .numeric_summary,
                          .cols_include = .cols_include,
                          .cols_exclude = .cols_exclude)

  # Capture pipeline (best-effort)
  snap$pipeline <- tryCatch(.capture_pipeline(.data_expr), error = function(e) NULL)

  # Enrich the snapshot
  snap$type <- "join"

  if (!is.null(vj)) {
    snap$diagnostics <- list(
      join_type  = .join_type,
      relation   = vj$relation,
      match_rate = list(x = vj$counts$match_rate_x, y = vj$counts$match_rate_y),
      n_only_x   = vj$counts$n_only_x,
      n_only_y   = vj$counts$n_only_y,
      x_has_dups = vj$duplicates$x_has_dups,
      y_has_dups = vj$duplicates$y_has_dups,
      stat       = vj$stat,
      y_name     = .y_name,
      na_matches = vj$na_matches
    )
  } else {
    snap$diagnostics <- list(
      join_type = .join_type,
      y_name    = .y_name
    )
  }

  # Compute changes vs previous snapshot
  if (index > 1L) {
    prev <- .trail$snapshots[[index - 1L]]
    snap$changes <- .detect_changes(prev, snap)
  }

  # Append to trail (reference semantics)
  .trail$snapshots[[index]] <- snap
  .trail$labels <- c(.trail$labels, .label)

  result
}
