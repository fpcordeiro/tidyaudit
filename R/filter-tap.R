#' Operation-Aware Filter Taps
#'
#' @description
#' Deprecated since tidyaudit 0.3.0. Please use [audit_pipeline()] instead, or
#' [filter_keep()] and [filter_drop()] to check a single filter.
#'
#' `filter_tap()` keeps the rows that meet the conditions and `filter_out_tap()`
#' drops them. Both print how many rows were dropped and add a snapshot of the
#' result to the trail. Without conditions, both return the input unchanged,
#' while [dplyr::filter_out()] drops every row.
#'
#' @inheritParams audit_tap
#' @inheritParams filter_keep
#' @param .trail An audit trail made by [audit_trail()]. Without one, the rows
#'   are only filtered, by [filter_keep()] or [filter_drop()] if `.stat`,
#'   `.quiet` or `.warn_threshold` is given.
#' @param .label Name of the snapshot, which must be new in the trail. Defaults
#'   to the filter and the number of the snapshot, such as `"filter_2"`.
#' @param .stat Numeric column or expression to add up over the dropped rows, as
#'   in [filter_keep()].
#' @param .quiet If `TRUE`, print nothing.
#'
#' @returns The filtered table.
#'
#' @examples
#' orders <- data.frame(id = 1:4, amount = c(100, 200, 300, 400))
#'
#' trail <- audit_trail("example")
#' orders |>
#'   audit_tap(trail, "raw") |>
#'   filter_tap(amount > 150, .trail = trail, .label = "large", .stat = amount)
#' trail
#'
#' @family operation taps
#' @name filter_tap
NULL

#' @rdname filter_tap
#' @export
filter_tap <- function(.data, ..., .by = NULL, .preserve = FALSE,
                        .trail = NULL, .label = NULL, .stat = NULL,
                        .quiet = FALSE, .warn_threshold = NULL,
                        .numeric_summary = TRUE,
                        .cols_include = NULL, .cols_exclude = NULL) {
  .deprecate_trail()
  data_expr <- substitute(.data)
  .validate_warn_threshold(.warn_threshold)
  stat_quo <- rlang::enquo(.stat)
  have_stat <- !rlang::quo_is_null(stat_quo)

  # NULL trail handling
  if (is.null(.trail)) {
    if (!is.null(.label)) {
      cli::cli_warn("{.arg .label} is ignored when {.arg .trail} is NULL.")
    }
    has_diag_args <- have_stat || !is.null(.warn_threshold) || .quiet
    if (has_diag_args) {
      return(filter_keep(.data, ..., .by = {{ .by }}, .preserve = .preserve,
                          .stat = !!stat_quo, .quiet = .quiet,
                          .warn_threshold = .warn_threshold))
    }
    dots <- rlang::enquos(..., .ignore_empty = "all")
    return(.apply_filter(.data, dots, dplyr::filter, {{ .by }}, .preserve))
  }

  # Validate trail
  if (!inherits(.trail, "audit_trail")) {
    cli::cli_abort("{.arg .trail} must be an {.cls audit_trail} object.")
  }

  # Force .data before reading trail state
  force(.data)

  dots <- rlang::enquos(..., .ignore_empty = "all")
  .filter_tap_impl(.data, dots, .by = {{ .by }}, .preserve = .preserve,
                    .trail = .trail, .label = .label,
                    .stat_quo = stat_quo,
                    .quiet = .quiet, .warn_threshold = .warn_threshold,
                    .filter_fn = dplyr::filter, .filter_type = "keep",
                    .label_prefix = "filter_", .tap_name = "filter_tap",
                    .action = "Dropped", .data_expr = data_expr,
                    .numeric_summary = .numeric_summary,
                    .cols_include = .cols_include,
                    .cols_exclude = .cols_exclude)
}

#' @rdname filter_tap
#' @export
filter_out_tap <- function(.data, ..., .by = NULL, .preserve = FALSE,
                            .trail = NULL, .label = NULL,
                            .stat = NULL, .quiet = FALSE,
                            .warn_threshold = NULL,
                            .numeric_summary = TRUE,
                            .cols_include = NULL, .cols_exclude = NULL) {
  .deprecate_trail()
  data_expr <- substitute(.data)
  .validate_warn_threshold(.warn_threshold)
  stat_quo <- rlang::enquo(.stat)
  have_stat <- !rlang::quo_is_null(stat_quo)

  # NULL trail handling
  if (is.null(.trail)) {
    if (!is.null(.label)) {
      cli::cli_warn("{.arg .label} is ignored when {.arg .trail} is NULL.")
    }
    has_diag_args <- have_stat || !is.null(.warn_threshold) || .quiet
    if (has_diag_args) {
      return(filter_drop(.data, ..., .by = {{ .by }}, .preserve = .preserve,
                          .stat = !!stat_quo, .quiet = .quiet,
                          .warn_threshold = .warn_threshold))
    }
    dots <- rlang::enquos(..., .ignore_empty = "all")
    return(.apply_filter(.data, dots, dplyr::filter_out, {{ .by }}, .preserve))
  }

  # Validate trail
  if (!inherits(.trail, "audit_trail")) {
    cli::cli_abort("{.arg .trail} must be an {.cls audit_trail} object.")
  }

  # Force .data before reading trail state
  force(.data)

  dots <- rlang::enquos(..., .ignore_empty = "all")
  .filter_tap_impl(.data, dots, .by = {{ .by }}, .preserve = .preserve,
                    .trail = .trail, .label = .label,
                    .stat_quo = stat_quo,
                    .quiet = .quiet, .warn_threshold = .warn_threshold,
                    .filter_fn = dplyr::filter_out, .filter_type = "drop",
                    .label_prefix = "filter_out_", .tap_name = "filter_out_tap",
                    .action = "Removed", .data_expr = data_expr,
                    .numeric_summary = .numeric_summary,
                    .cols_include = .cols_include,
                    .cols_exclude = .cols_exclude)
}

# ---------------------------------------------------------------------------
# Internal helper
# ---------------------------------------------------------------------------

# Observe predicate results in dplyr's own mask, one group at a time.
.filter_with_na_count <- function(.data, dots, filter_fn, .by, .preserve, stat_quo) {
  n_na <- 0L
  combined <- TRUE
  observe <- function(value, last) {
    force(value)
    if (!is.logical(value) || is.object(value) || !is.null(dim(value))) {
      n_na <<- NA_integer_
    }
    if (!is.na(n_na)) {
      combined <<- combined & value
      if (last) {
        missing <- if (length(combined) == 1L && is.na(combined)) {
          dplyr::n()
        } else {
          sum(is.na(combined))
        }
        n_na <<- n_na + missing
        combined <<- TRUE
      }
    }
    value
  }

  # dplyr validates named conditions and expands top-level if_any/if_all
  # before iterating over groups. Wrapping them would change that behavior.
  if (any(nzchar(names(dots))) ||
      any(vapply(dots, rlang::quo_is_call, logical(1),
                 name = c("if_any", "if_all"), ns = c("", "dplyr")))) {
    n_na <- NA_integer_
  } else {
    for (i in seq_along(dots)) {
      # Keep each predicate's original environment and expression for errors.
      dots[[i]] <- rlang::quo(.env$observe(!!dots[[i]], !!(i == length(dots))))
    }
  }

  filtered <- .filter_diagnostics(.data, dots, filter_fn, {{ .by }}, .preserve, stat_quo)
  filtered$n_na <- n_na
  filtered
}

#' Shared Implementation for Filter Taps
#'
#' Internal helper used by both `filter_tap()` and `filter_out_tap()`.
#' Handles diagnostics, snapshot creation, and trail recording.
#'
#' @param .data Data.frame (already forced by the caller).
#' @param dots Quosure list of filter conditions (from `rlang::enquos()`).
#' @param .trail An audit_trail (validated by the caller).
#' @param .label Label or NULL.
#' @param .stat_quo Quosure for the stat column.
#' @param .quiet Logical for suppressing output.
#' @param .warn_threshold Numeric threshold or NULL.
#' @param .filter_fn The dplyr filter function (`dplyr::filter` or
#'   `dplyr::filter_out`).
#' @param .filter_type Character: `"keep"` or `"drop"`.
#' @param .label_prefix Character prefix for auto-generated labels.
#' @param .tap_name Character name for diagnostic messages.
#' @param .action Character verb for diagnostic messages (`"Dropped"` or
#'   `"Removed"`).
#' @param .data_expr Unevaluated expression for pipeline capture.
#'
#' @returns The filtered result.
#'
#' @noRd
.filter_tap_impl <- function(.data, dots, .by, .preserve, .trail, .label,
                              .stat_quo,
                              .quiet, .warn_threshold, .filter_fn, .filter_type,
                              .label_prefix, .tap_name, .action, .data_expr,
                              .numeric_summary = TRUE,
                              .cols_include = NULL, .cols_exclude = NULL) {
  # Validate .data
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

  # Format expression label
  expr_lab <- paste(vapply(dots, rlang::as_label, character(1)), collapse = " & ")

  filtered <- .filter_with_na_count(.data, dots, .filter_fn, {{ .by }}, .preserve,
                                    .stat_quo)
  result <- filtered$result

  # Build snapshot
  index <- length(.trail$snapshots) + 1L
  if (is.null(.label)) {
    .label <- paste0(.label_prefix, index)
  }
  if (.label %in% .trail$labels) {
    trail_name <- .trail$name
    label_val <- .label
    cli::cli_abort(
      "Label {.val {label_val}} already exists in trail {.val {trail_name}}."
    )
  }

  snap <- .build_snapshot(result, label = .label, index = index,
                          .numeric_summary = .numeric_summary,
                          .cols_include = .cols_include,
                          .cols_exclude = .cols_exclude)
  snap$pipeline <- tryCatch(.capture_pipeline(.data_expr), error = function(e) NULL)

  # Enrich snapshot
  snap$type <- "filter"
  snap$diagnostics <- list(
    filter_type    = .filter_type,
    expr_label     = expr_lab,
    n_dropped      = filtered$n_dropped,
    n_total        = filtered$n_total,
    pct_dropped    = filtered$pct_dropped,
    stat_dropped   = filtered$stat_dropped,
    stat_total     = filtered$stat_total,
    stat_col       = filtered$stat_col,
    n_na_in_filter = filtered$n_na
  )

  # Compute changes vs previous
  if (index > 1L) {
    prev <- .trail$snapshots[[index - 1L]]
    snap$changes <- .detect_changes(prev, snap)
  }

  # Print diagnostics (unless quiet)
  if (!.quiet) {
    tap_name_local <- .tap_name
    action_local <- .action
    cli::cli_alert_info(
      "{tap_name_local}: {expr_lab}"
    )
    cli::cli_text(paste0(
      "  {action_local} {format(filtered$n_dropped, big.mark = ',')} of ",
      "{format(filtered$n_total, big.mark = ',')} rows ",
      "({sprintf('%.1f%%', filtered$pct_dropped)})"
    ))
    if (!is.null(filtered$stat_col)) {
      cli::cli_text(paste0(
        "  Stat {filtered$stat_col}: {tolower(action_local)} ",
        "{format(filtered$stat_dropped, big.mark = ',', scientific = FALSE)} ",
        "of {format(filtered$stat_total, big.mark = ',', scientific = FALSE)}"
      ))
    }
  }
  .warn_filter_threshold(filtered, .warn_threshold, .action)

  # Append to trail
  .trail$snapshots[[index]] <- snap
  .trail$labels <- c(.trail$labels, .label)

  result
}
