#' Build a Metadata Snapshot
#'
#' Internal function that captures a metadata-only snapshot of the data at one
#' point in the pipeline. Does NOT store the data itself.
#'
#' @param .data A data.frame or tibble.
#' @param label Character label for this snapshot.
#' @param index Integer position in the trail.
#' @param .numeric_summary Logical. If `FALSE`, skip numeric summary
#'   computation.
#' @param .cols_include Character vector of column names to include in the
#'   schema, or `NULL` (the default) to include all columns.
#' @param .cols_exclude Character vector of column names to exclude from the
#'   schema, or `NULL` (the default) to exclude none.
#' @param lineage Optional named list of versioned-lineage fields populated by
#'   the audited-execution engine (`audit_record()` / `audit_source()` /
#'   `audit_start()`). Recognised names: `snapshot_id`, `object_id`,
#'   `object_name`, `version`, `step_id`, `event`, `source`, `srcref`,
#'   `parent_snapshot_ids`, `level`, `evidence`. `NULL` (the default) leaves every field
#'   `NULL`, which is how the explicit taps call this — preserving the original
#'   flat-trail behaviour.
#'
#' @returns An `audit_snap` object (S3 list).
#'
#' @noRd
.build_snapshot <- function(.data, label, index,
                            .numeric_summary = TRUE,
                            .cols_include = NULL,
                            .cols_exclude = NULL,
                            lineage = NULL) {
  # --- Validate snapshot controls ---
  if (!is.logical(.numeric_summary) || length(.numeric_summary) != 1L ||
      is.na(.numeric_summary)) {
    cli::cli_abort("{.arg .numeric_summary} must be {.val TRUE} or {.val FALSE}.")
  }
  if (!is.null(.cols_include) && !is.character(.cols_include)) {
    cli::cli_abort("{.arg .cols_include} must be a character vector or {.val NULL}.")
  }
  if (!is.null(.cols_exclude) && !is.character(.cols_exclude)) {
    cli::cli_abort("{.arg .cols_exclude} must be a character vector or {.val NULL}.")
  }
  if (!is.null(.cols_include) && !is.null(.cols_exclude)) {
    cli::cli_abort(
      "Supply {.arg .cols_include} or {.arg .cols_exclude}, not both."
    )
  }

  # Diagnostic aggregates on ungrouped data for deterministic results
  ungrouped <- dplyr::ungroup(.data)

  # Count missing observations once per row in each column, including
  # structured columns. The total always covers the full input schema.
  full_schema <- data.frame(
    column = names(ungrouped),
    type   = vapply(ungrouped, function(x) class(x)[[1L]], character(1)),
    n_na   = vapply(ungrouped, .column_na_count, integer(1)),
    stringsAsFactors = FALSE
  )
  total_nas <- as.integer(sum(full_schema$n_na))

  # Apply column filter for the stored schema
  if (!is.null(.cols_include)) {
    if (length(.cols_include) == 0L) {
      cli::cli_warn("{.arg .cols_include} is empty; snapshot schema will have no columns.")
    }
    unmatched <- setdiff(.cols_include, names(ungrouped))
    if (length(unmatched) > 0L) {
      cli::cli_warn(
        "{.arg .cols_include} column{?s} not found in data: {.val {unmatched}}."
      )
    }
    schema <- full_schema[full_schema$column %in% .cols_include, , drop = FALSE]
  } else if (!is.null(.cols_exclude)) {
    schema <- full_schema[!full_schema$column %in% .cols_exclude, , drop = FALSE]
  } else {
    schema <- full_schema
  }
  row.names(schema) <- NULL

  # Numeric summaries (gated on .numeric_summary; scoped to filtered schema)
  numeric_summary <- NULL
  if (.numeric_summary) {
    numeric_cols <- schema$column[schema$type %in% c("numeric", "integer")]
    if (length(numeric_cols) > 0L) {
      summaries <- lapply(numeric_cols, function(col) {
        vals <- ungrouped[[col]]
        vals_clean <- vals[!is.na(vals)]
        if (length(vals_clean) == 0L) {
          data.frame(
            column = col, min = NA_real_, q25 = NA_real_, median = NA_real_,
            mean = NA_real_, q75 = NA_real_, max = NA_real_,
            stringsAsFactors = FALSE
          )
        } else {
          qs <- quantile(vals_clean, probs = c(0.25, 0.75), names = FALSE)
          data.frame(
            column = col,
            min    = min(vals_clean),
            q25    = qs[1L],
            median = median(vals_clean),
            mean   = mean(vals_clean),
            q75    = qs[2L],
            max    = max(vals_clean),
            stringsAsFactors = FALSE
          )
        }
      })
      numeric_summary <- do.call(rbind, summaries)
    }
  }

  # Store controls metadata when non-default
  has_controls <- !isTRUE(.numeric_summary) || !is.null(.cols_include) ||
    !is.null(.cols_exclude)
  controls <- if (has_controls) {
    list(
      numeric_summary = .numeric_summary,
      cols_include    = .cols_include,
      cols_exclude    = .cols_exclude
    )
  }

  lineage <- lineage %||% list()

  snap <- list(
    label           = label,
    index           = index,
    timestamp       = Sys.time(),
    type            = "tap",
    nrow            = as.integer(nrow(ungrouped)),
    ncol            = as.integer(ncol(ungrouped)),
    all_columns     = names(ungrouped),
    schema          = schema,
    total_nas       = total_nas,
    numeric_summary = numeric_summary,
    diagnostics     = NULL,
    pipeline        = NULL,
    changes         = NULL,
    custom          = NULL,
    controls        = controls,
    # Versioned-lineage fields (audited execution); NULL for explicit taps.
    snapshot_id         = lineage$snapshot_id,
    object_id           = lineage$object_id,
    object_name         = lineage$object_name,
    version             = lineage$version,
    step_id             = lineage$step_id,
    event               = lineage$event,
    source              = lineage$source,
    srcref              = lineage$srcref,
    parent_snapshot_ids = lineage$parent_snapshot_ids,
    level               = lineage$level,
    evidence            = lineage$evidence
  )
  structure(snap, class = c("audit_snap", "list"))
}

#' @rdname audit_trail
#' @details Snapshot NA counts follow [diagnose_nas()]. Each column counts
#'   at most one missing observation per row, including for matrix columns.
#'   The snapshot total includes every column, even when the stored schema
#'   is filtered.
#' @export
print.audit_snap <- function(x, ...) {
  cli::cli_h2("Snapshot: {.val {x$label}} ({format(x$nrow, big.mark = ',')} rows x {x$ncol} cols)")
  cli::cli_text("Index: {x$index} | Type: {x$type} | Time: {format(x$timestamp, '%H:%M:%S')}")

  # Pipeline
  if (!is.null(x$pipeline) && length(x$pipeline) > 0L) {
    cli::cli_text("")
    cli::cli_text("{.strong Pipeline:}")
    n <- length(x$pipeline)
    lines <- character(n)
    for (i in seq_along(x$pipeline)) {
      step <- x$pipeline[[i]]
      if (i == 1L) {
        lines[i] <- paste0("  ", step, if (n > 1L) " |>" else "")
      } else if (i == n) {
        lines[i] <- paste0("    ", step)
      } else {
        lines[i] <- paste0("    ", step, " |>")
      }
    }
    cli::cli_verbatim(paste(lines, collapse = "\n"))
  }

  # Schema — grouped by type
  cli::cli_text("")
  n_shown <- nrow(x$schema)
  n_total <- x$ncol
  if (n_shown < n_total) {
    cli::cli_text("{.strong Columns ({n_shown} of {n_total}):}")
  } else {
    cli::cli_text("{.strong Columns ({n_total}):}")
  }
  schema <- x$schema
  types <- unique(schema$type)
  for (tp in types) {
    cols_of_type <- schema$column[schema$type == tp]
    na_of_type <- schema$n_na[schema$type == tp]
    n_type <- length(cols_of_type)

    # Build column list with NA annotations
    col_labels <- vapply(seq_along(cols_of_type), function(j) {
      if (na_of_type[j] > 0L) {
        paste0(cols_of_type[j], " [", na_of_type[j], " NA]")
      } else {
        cols_of_type[j]
      }
    }, character(1))

    col_str <- paste(col_labels, collapse = ", ")
    cli::cli_text("  {.emph {tp}} ({n_type}): {col_str}")
  }

  # Total NAs (terminal delete/retire snapshots may carry NA)
  if (isTRUE(x$total_nas > 0L)) {
    cli::cli_text("")
    cli::cli_alert_warning("Total NAs: {format(x$total_nas, big.mark = ',')}")
  }

  # Changes from previous
  if (!is.null(x$changes)) {
    cli::cli_text("")
    cli::cli_text("{.strong Changes from previous:}")
    summary <- .format_change_summary(x$changes)
    cli::cli_text("  {summary}")
  }

  invisible(x)
}

#' Capture Pipeline Call Chain
#'
#' Reverse-engineers the pipe chain from an unevaluated expression captured via
#' `substitute(.data)`. Only works with the base R `|>` pipe.
#'
#' @param data_expr An unevaluated expression from `substitute(.data)`.
#' @param .max_steps Maximum number of steps to keep (default 5).
#'
#' @returns A character vector of pipeline steps, or `NULL` on failure.
#'
#' @noRd
.capture_pipeline <- function(data_expr, .max_steps = 5L) {
  steps <- .decompose_pipe(data_expr)
  if (length(steps) > .max_steps + 1L) {
    steps <- c("...", steps[(length(steps) - .max_steps + 1L):length(steps)])
  }
  steps
}

#' Decompose a Nested Pipe Expression
#'
#' Recursively walks nested call expressions to extract individual pipe steps.
#'
#' @param expr An unevaluated R expression.
#'
#' @returns A character vector of deparsed steps.
#'
#' @noRd
.decompose_pipe <- function(expr) {
  if (is.call(expr) && length(expr) >= 2L) {
    inner <- .decompose_pipe(expr[[2L]])
    step <- expr
    step[[2L]] <- quote(.)
    c(inner, deparse(step, width.cutoff = 500L))
  } else {
    deparse(expr)
  }
}
