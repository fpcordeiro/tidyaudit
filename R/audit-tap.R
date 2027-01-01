#' Record a Pipeline Snapshot
#'
#' @description
#' Deprecated since tidyaudit 0.3.0. Please use [audit_pipeline()] instead.
#'
#' Adds a snapshot of `.data` to the trail and returns `.data` unchanged.
#'
#' @param .data A data frame.
#' @param .trail An audit trail made by [audit_trail()].
#' @param .label Name of the snapshot, which must be new in the trail. Defaults
#'   to `"step_1"`, `"step_2"` and so on.
#' @param .fns Named list of functions or formulas to run on `.data`. The
#'   snapshot keeps their results.
#' @param .numeric_summary If `FALSE`, do not summarize the numeric columns.
#' @param .cols_include,.cols_exclude Names of the columns to describe, or to
#'   leave out. Only one of the two can be given. By default, every column is
#'   described.
#'
#' @returns `.data`, invisibly.
#'
#' @examples
#' trail <- audit_trail("example")
#' mtcars |>
#'   audit_tap(trail, "raw", .fns = list(cars = nrow)) |>
#'   dplyr::filter(mpg > 20) |>
#'   audit_tap(trail, "filtered")
#' trail
#'
#' @family audit trail
#' @export
audit_tap <- function(.data, .trail, .label = NULL, .fns = NULL,
                      .numeric_summary = TRUE,
                      .cols_include = NULL, .cols_exclude = NULL) {
  .deprecate_trail()
  data_expr <- substitute(.data)

  # Validate arguments that don't require .data evaluation
  if (!inherits(.trail, "audit_trail")) {
    cli::cli_abort("{.arg .trail} must be an {.cls audit_trail} object.")
  }
  if (!is.null(.label)) {
    if (!is.character(.label) || length(.label) != 1L || is.na(.label)) {
      cli::cli_abort("{.arg .label} must be a single character string or NULL.")
    }
  }
  if (!is.null(.fns) && !is.list(.fns)) {
    cli::cli_abort("{.arg .fns} must be a named list of functions or formulas.")
  }

  # Force .data evaluation — with nested |> pipes, inner audit_tap()
  # calls execute as a side effect of forcing .data. We must force before
  # computing index or checking labels so that the trail state reflects
  # all inner taps.
  force(.data)

  if (!is.data.frame(.data)) {
    cli::cli_abort("{.arg .data} must be a data.frame or tibble, not {.cls {class(.data)}}.")
  }

  .record_tap(.data, .trail, .label, data_expr, .numeric_summary,
              .cols_include, .cols_exclude, .fns = .fns)
}

# The caller must capture the original expression and force .data before
# recording, so a nested pipe has already appended its upstream snapshots.
.record_tap <- function(.data, .trail, .label, data_expr, .numeric_summary,
                        .cols_include, .cols_exclude, .fns = NULL, custom = NULL) {
  # Auto-generate label if not provided
  if (is.null(.label)) {
    .label <- paste0("step_", length(.trail$snapshots) + 1L)
  }

  # Check label uniqueness
  if (.label %in% .trail$labels) {
    trail_name <- .trail$name
    label_val <- .label
    cli::cli_abort("Label {.val {label_val}} already exists in trail {.val {trail_name}}.")
  }

  # Build snapshot (index computed after forcing .data)
  index <- length(.trail$snapshots) + 1L
  snap <- .build_snapshot(.data, label = .label, index = index,
                          .numeric_summary = .numeric_summary,
                          .cols_include = .cols_include,
                          .cols_exclude = .cols_exclude)

  # Capture pipeline (best-effort)
  snap$pipeline <- tryCatch(.capture_pipeline(data_expr), error = function(e) NULL)

  # Run custom diagnostic functions if provided
  if (!is.null(custom)) snap$custom <- custom
  if (!is.null(.fns)) {
    # Auto-name unnamed entries so they appear in report output
    if (is.null(names(.fns))) {
      names(.fns) <- paste0("fn_", seq_along(.fns))
    } else {
      empty <- is.na(names(.fns)) | names(.fns) == ""
      if (any(empty)) {
        names(.fns)[empty] <- paste0("fn_", which(empty))
      }
    }
    snap$custom <- lapply(.fns, function(fn) {
      fn <- rlang::as_function(fn)
      fn(.data)
    })
  }

  # Smart change detection (compare to previous snapshot)
  if (index > 1L) {
    prev <- .trail$snapshots[[index - 1L]]
    snap$changes <- .detect_changes(prev, snap)
  }

  # Mutate trail (reference semantics — side effect)
  .trail$snapshots[[index]] <- snap
  .trail$labels <- c(.trail$labels, .label)

  # Return data unchanged, invisibly (side-effect-only function)
  invisible(.data)
}

#' Detect Changes Between Two Consecutive Snapshots
#'
#' Computes row, column, and NA deltas between two snapshots.
#'
#' @param prev Previous `audit_snap`.
#' @param curr Current `audit_snap`.
#'
#' @returns A list of change metrics.
#'
#' @noRd
.detect_changes <- function(prev, curr) {
  list(
    row_delta    = curr$nrow - prev$nrow,
    col_delta    = curr$ncol - prev$ncol,
    na_delta     = curr$total_nas - prev$total_nas,
    cols_added   = setdiff(curr$all_columns, prev$all_columns),
    cols_removed = setdiff(prev$all_columns, curr$all_columns),
    type_changes = .detect_type_changes(prev$schema, curr$schema)
  )
}

#' Detect Column Type Changes Between Snapshots
#'
#' @param prev_schema Schema data.frame from previous snapshot.
#' @param curr_schema Schema data.frame from current snapshot.
#'
#' @returns A data.frame of type changes, or `NULL` if none.
#'
#' @noRd
.detect_type_changes <- function(prev_schema, curr_schema) {
  common <- intersect(prev_schema$column, curr_schema$column)
  if (length(common) == 0L) return(NULL)

  prev_types <- setNames(prev_schema$type, prev_schema$column)[common]
  curr_types <- setNames(curr_schema$type, curr_schema$column)[common]

  changed <- common[prev_types != curr_types]
  if (length(changed) == 0L) return(NULL)

  data.frame(
    column = changed,
    from   = prev_types[changed],
    to     = curr_types[changed],
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}
