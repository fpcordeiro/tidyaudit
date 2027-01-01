#' Record a Tabulation Snapshot in a Pipeline
#'
#' @description
#' Deprecated since tidyaudit 0.3.0. Please use [audit_pipeline()] instead, or
#' [tab()] for a single table.
#'
#' Works like [audit_tap()], and the snapshot also keeps the result of [tab()].
#'
#' @inheritParams audit_tap
#' @param ...,.wt,.sort,.cutoff,.na,.display Passed on to [tab()].
#'
#' @returns `.data`, invisibly.
#'
#' @examples
#' trail <- audit_trail("example")
#' mtcars |>
#'   tab_tap(cyl, .trail = trail, .label = "raw") |>
#'   dplyr::filter(mpg > 20) |>
#'   tab_tap(cyl, .trail = trail, .label = "filtered")
#' audit_report(trail)
#'
#' @family audit trail
#' @export
tab_tap <- function(.data, ..., .trail, .label = NULL, .wt = NULL,
                    .sort = c("value_asc", "value_desc", "freq_desc", "freq_asc"),
                    .cutoff = NULL, .na = c("include", "exclude", "only"),
                    .display = c("count", "row_pct", "col_pct", "total_pct"),
                    .numeric_summary = TRUE,
                    .cols_include = NULL, .cols_exclude = NULL) {
  .deprecate_trail()
  data_expr <- substitute(.data)

  # Capture quosures before force() for consistency with other taps
  dots <- rlang::enquos(...)
  wt_quo <- rlang::enquo(.wt)

  # Validate arguments that don't require .data evaluation
  if (!inherits(.trail, "audit_trail")) {
    cli::cli_abort("{.arg .trail} must be an {.cls audit_trail} object.")
  }
  if (!is.null(.label)) {
    if (!is.character(.label) || length(.label) != 1L || is.na(.label)) {
      cli::cli_abort("{.arg .label} must be a single character string or NULL.")
    }
  }

  .sort <- match.arg(.sort)
  .na <- match.arg(.na)
  .display <- match.arg(.display)

  force(.data)

  if (!is.data.frame(.data)) {
    cli::cli_abort("{.arg .data} must be a data.frame or tibble, not {.cls {class(.data)}}.")
  }

  # Build tab result as a custom diagnostic
  tab_result <- tab(.data, !!!dots, .wt = !!wt_quo,
                    .sort = .sort, .cutoff = .cutoff, .na = .na,
                    .display = .display)

  # Build a descriptive name for the tab diagnostic
  var_names <- vapply(dots, rlang::as_label, character(1))
  tab_name <- paste0("tab(", paste(var_names, collapse = ", "), ")")

  .record_tap(.data, .trail, .label, data_expr, .numeric_summary,
              .cols_include, .cols_exclude,
              custom = setNames(list(tab_result), tab_name))
}
