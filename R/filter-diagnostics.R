#' Filter Data with Diagnostic Statistics (Keep)
#'
#' Filters a data.frame or tibble while reporting statistics about dropped rows
#' and optionally the sum of a statistic column that was dropped. Keeps rows
#' where the conditions are TRUE (same as [dplyr::filter()]).
#'
#' @param .data A data.frame, tibble, or other object.
#' @param ... Arguments passed to methods.
#'
#' @returns The filtered data.frame or tibble.
#'
#' @family filter diagnostics
#' @export
filter_keep <- function(.data, ...) UseMethod("filter_keep")

#' @describeIn filter_keep Method for data.frame objects
#'
#' @param ... Filter conditions, evaluated in the context of `.data` using
#'   tidy evaluation (same as [dplyr::filter()]).
#' @param .by Optional tidy selection of columns to group by for this filter
#'   only, as in [dplyr::filter()].
#' @param .preserve Keep existing groups even when a group has no rows left.
#'   Cannot be `TRUE` with `.by`.
#' @param .stat An unquoted numeric column or expression giving each input
#'   row's contribution, e.g., `amount` or `price * qty`. Evaluated once on
#'   the original rows after the filter conditions, separately for each group
#'   (including `.by`). Supply a numeric vector with one value per row or a
#'   scalar to repeat within the group. Missing contributions are omitted.
#'   A zero total gives an unavailable dropped percentage.
#' @param .quiet Logical. If `TRUE`, suppress printing diagnostics.
#' @param .warn_threshold Numeric between 0 and 1. If set and the proportion of
#'   dropped rows exceeds this threshold, a warning is issued.
#'
#' @examples
#' df <- data.frame(
#'   id = 1:6,
#'   keep = c(TRUE, FALSE, TRUE, NA, TRUE, FALSE),
#'   sales = c(100, 50, 200, 25, NA, 75)
#' )
#' filter_keep(df, keep == TRUE)
#' filter_keep(df, keep == TRUE, .stat = sales)
#'
#' @export
filter_keep.data.frame <- function(.data, ..., .by = NULL, .preserve = FALSE,
                                    .stat = NULL,
                                    .quiet = FALSE, .warn_threshold = NULL) {
  data_name <- deparse(substitute(.data))
  .validate_warn_threshold(.warn_threshold)
  dots <- rlang::enquos(..., .ignore_empty = "all")
  stat_quo <- rlang::enquo(.stat)

  expr_lab <- paste(vapply(dots, rlang::as_label, character(1)), collapse = ", ")

  filtered <- .filter_diagnostics(.data, dots, dplyr::filter, {{ .by }},
                                  .preserve, stat_quo)

  if (!.quiet) {
    .print_filter_diagnostic(filtered, data_name, expr_lab, "filter_keep")
  }
  .warn_filter_threshold(filtered, .warn_threshold)

  filtered$result
}

#' Filter Data with Diagnostic Statistics (Drop)
#'
#' Filters a data.frame or tibble by DROPPING rows where the conditions are
#' TRUE, while reporting statistics about dropped rows and optionally the sum
#' of a statistic column that was dropped. With no conditions, including an
#' empty spliced list, this returns the input unchanged. The underlying
#' [dplyr::filter_out()] drops all rows when called without conditions.
#'
#' @param .data A data.frame, tibble, or other object.
#' @param ... Arguments passed to methods.
#'
#' @returns The filtered data.frame or tibble.
#'
#' @family filter diagnostics
#' @export
filter_drop <- function(.data, ...) UseMethod("filter_drop")

#' @describeIn filter_drop Method for data.frame objects
#'
#' @param ... Filter conditions specifying rows to DROP, evaluated in the
#'   context of `.data` using tidy evaluation.
#' @inheritParams filter_keep
#' @param .quiet Logical. If `TRUE`, suppress printing diagnostics.
#' @param .warn_threshold Numeric between 0 and 1. If set and the proportion of
#'   dropped rows exceeds this threshold, a warning is issued.
#'
#' @examples
#' df <- data.frame(
#'   id = 1:5,
#'   bad = c(FALSE, TRUE, FALSE, TRUE, FALSE),
#'   sales = 10:14
#' )
#' filter_drop(df, bad == TRUE)
#' filter_drop(df, bad == TRUE, .stat = sales)
#'
#' @export
filter_drop.data.frame <- function(.data, ..., .by = NULL, .preserve = FALSE,
                                    .stat = NULL,
                                    .quiet = FALSE, .warn_threshold = NULL) {
  data_name <- deparse(substitute(.data))
  .validate_warn_threshold(.warn_threshold)
  dots <- rlang::enquos(..., .ignore_empty = "all")
  stat_quo <- rlang::enquo(.stat)

  expr_lab <- paste(vapply(dots, rlang::as_label, character(1)), collapse = ", ")

  filtered <- .filter_diagnostics(.data, dots, dplyr::filter_out, {{ .by }},
                                  .preserve, stat_quo)

  if (!.quiet) {
    .print_filter_diagnostic(filtered, data_name, expr_lab, "filter_drop")
  }
  .warn_filter_threshold(filtered, .warn_threshold)

  filtered$result
}

# Keep the empty-condition behavior independent of the diagnostic options.
.apply_filter <- function(.data, dots, filter_fn, .by, .preserve) {
  if (!length(dots)) return(.data)
  filter_fn(.data, !!!dots, .by = {{ .by }}, .preserve = .preserve)
}

# Capture dplyr's actual selection, even for identical rows and predicates
# expanded by dplyr. A temporary subclass keeps row IDs out of the data mask.
#' @exportS3Method dplyr::dplyr_row_slice
dplyr_row_slice.tidyaudit_filter_input <- function(data, i, ...) {
  slice <- attr(data, "tidyaudit_slice", exact = TRUE)
  slice(i, ...)
}

# Compute filter metrics once for both console diagnostics and snapshots.
.filter_diagnostics <- function(.data, dots, filter_fn, .by, .preserve,
                                stat_quo) {
  if (rlang::quo_is_null(stat_quo)) {
    result <- .apply_filter(.data, dots, filter_fn, {{ .by }}, .preserve)
    filtered <- list(result = result)
  } else {
    filtered <- .filter_with_stat(
      .data, dots, filter_fn, {{ .by }}, .preserve, stat_quo
    )
    total <- filtered$stat_total
    filtered$stat_share <- if (isTRUE(total != 0)) {
      filtered$stat_dropped / total
    } else {
      NA_real_
    }
  }

  n_total <- nrow(.data)
  dropped <- n_total - nrow(filtered$result)
  filtered$n_total <- n_total
  filtered$n_dropped <- dropped
  # The console reports N/A on empty input. Snapshots have always recorded 0%.
  filtered$share_dropped <- if (n_total) dropped / n_total else NA_real_
  filtered$pct_dropped <- if (n_total) 100 * dropped / n_total else 0
  filtered
}

.filter_with_stat <- function(.data, dots, filter_fn, .by, .preserve,
                              stat_quo) {
  by <- rlang::enquo(.by)
  if (length(dots)) {
    if (!rlang::quo_is_null(by)) {
      # Remember dplyr's selection once, even if .by has side effects. TRUE
      # leaves the conjunction of the original filter conditions unchanged.
      columns <- NULL
      record_by <- function() {
        if (is.null(columns)) columns <<- names(dplyr::cur_group())
        TRUE
      }
      dots <- c(dots, list(rlang::quo(.env$record_by())))
    }
    # Slice the original input so no temporary class or attributes escape.
    selected <- NULL
    slice <- function(i, ...) {
      selected <<- i
      dplyr::dplyr_row_slice(.data, i, ...)
    }
    input <- structure(.data, class = c("tidyaudit_filter_input", class(.data)),
                       tidyaudit_slice = slice)
    result <- filter_fn(input, !!!dots, .by = !!by, .preserve = .preserve)
    if (is.null(selected)) {
      cli::cli_abort(
        "This filter method does not support {.arg .stat} because it does not expose the selected rows."
      )
    }
    dropped <- rep.int(TRUE, nrow(.data))
    dropped[selected] <- FALSE
    if (!rlang::quo_is_null(by)) by <- rlang::quo(dplyr::all_of(!!columns))
  } else {
    result <- .data
    dropped <- integer()
  }

  # Let mutate recycle scalars and align groups to their original positions.
  # Evaluate after filtering so a random statistic cannot change the selection.
  contribution <- function(value) {
    if (!is.numeric(value) || !is.null(dim(value))) {
      cli::cli_abort("{.arg .stat} must return a numeric vector.")
    }
    as.double(value)
  }
  values <- dplyr::mutate(
    .data, .stat = .env$contribution(!!stat_quo), .by = !!by, .keep = "none"
  )[[".stat"]]
  list(
    result = result, stat_col = rlang::as_label(stat_quo),
    stat_total = sum(values, na.rm = TRUE),
    stat_dropped = sum(values[dropped], na.rm = TRUE)
  )
}

.print_filter_diagnostic <- function(filtered, data_name, expr_lab, func_name) {
  share_drop <- filtered$share_dropped
  pct_lab <- if (is.na(share_drop)) {
    "N/A"
  } else {
    sprintf("%.2f%%", 100 * share_drop)
  }
  cli::cli_text("{func_name}({data_name}, {expr_lab})")
  cli::cli_text(paste0(
    "  Dropped {format(filtered$n_dropped, big.mark = ',')} of ",
    "{format(filtered$n_total, big.mark = ',')} rows ({pct_lab})."
  ))
  if (!is.null(filtered$stat_col)) {
    share_val <- filtered$stat_share
    pct_val_lab <- if (is.na(share_val)) {
      "N/A"
    } else {
      sprintf("%.2f%%", 100 * share_val)
    }
    cli::cli_text(paste0(
      "  Dropped {format(filtered$stat_dropped, big.mark = ',', ",
      "scientific = FALSE)} of {format(filtered$stat_total, big.mark = ',', ",
      "scientific = FALSE)} for {filtered$stat_col} ({pct_val_lab})."
    ))
  }
}

# Warn after printing and before a tap appends its snapshot, even when quiet.
.warn_filter_threshold <- function(filtered, threshold, action = "Dropped") {
  share <- filtered$share_dropped
  if (!is.null(threshold) && !is.na(share) && share > threshold) {
    cli::cli_warn(paste0(
      "{action} {sprintf('%.1f%%', 100 * share)} of rows exceeds threshold ",
      "({sprintf('%.1f%%', 100 * threshold)})."
    ))
  }
}

#' Validate .warn_threshold argument
#'
#' Checks that .warn_threshold is NULL or a single finite numeric in \[0, 1\].
#' Emits a cli_abort() if the value is invalid.
#'
#' @param x The value to validate.
#'
#' @noRd
.validate_warn_threshold <- function(x) {
  if (is.null(x)) return(invisible(NULL))
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || x < 0 || x > 1) {
    cli::cli_abort(
      "{.arg .warn_threshold} must be a single number between 0 and 1, or NULL."
    )
  }
  invisible(NULL)
}
