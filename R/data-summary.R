# Observation-level missingness, shared by summaries and audit snapshots.
# Each column contributes at most one missing value per row.
.column_missing <- function(x) {
  if (is.data.frame(x)) {
    return(Reduce(`|`, lapply(x, .column_missing), init = logical(nrow(x))))
  }

  missing <- is.na(x)
  if (is.list(x) && !inherits(x, "POSIXlt")) {
    # is.na() detects scalar NA/NaN elements in lists, but not NULL.
    missing <- missing | vapply(x, is.null, logical(1L))
  }
  if (length(dim(x)) > 1L) rowSums(missing) > 0L else missing
}

.column_na_count <- function(x) sum(.column_missing(x))

.summary_scalar_type <- function(x) {
  if (is.numeric(x)) return("numeric")
  if (is.factor(x)) return("factor")
  if (is.character(x)) return("character")
  if (is.logical(x)) return("logical")
  if (inherits(x, "Date")) return("Date")
  class(x)[1L]
}

.summary_stat_names <- c(
  "type", "n_unique", "missing", "missing_share", "most_frequent",
  "mean", "sd", "min", "q25", "q50", "q75", "max",
  "example1", "example2", "example3"
)
.summary_template <- setNames(rep(NA_character_, length(.summary_stat_names)),
                              .summary_stat_names)

#' Summarize a Single Column
#'
#' Computes summary statistics for a column. Missing shares are zero for empty
#' columns. Distinct counts exclude missing observations.
#'
#' For matrices, arrays and nested data frames, an observation is a whole row
#' along the first dimension. A row is missing if any component is missing.
#' For list columns, each element is one observation. A `NULL` or scalar
#' `NA` or `NaN` is missing. Longer elements, including those containing
#' missing values, and empty vectors are treated as whole, nonmissing values.
#' These structured columns report only the type, distinct count, missing
#' count and missing share. Other statistics and examples are `NA`.
#'
#' @param x A vector or structured column to summarize.
#'
#' @returns A named character vector with summary statistics including:
#'   type, unique count, missing count, missing share (proportion from 0 to 1),
#'   most frequent value (for non-numeric), mean, sd, min, quartiles (q25, q50,
#'   q75), max, and three example values.
#'
#' @examples
#' summarize_column(c(1, 2, 3, NA, 5))
#' summarize_column(c("a", "b", "a", "c"))
#' summarize_column(list(1:2, NULL, 1:2, 3:5))
#'
#' @family data quality
#' @export
summarize_column <- function(x) {
  missing <- .column_missing(x)
  out <- .summary_template
  out["missing"] <- as.character(sum(missing))
  out["missing_share"] <- if (length(missing)) as.character(mean(missing)) else "0"

  if (is.array(x) || (is.list(x) && !inherits(x, "POSIXlt"))) {
    if (is.data.frame(x)) {
      out["type"] <- "data.frame"
      valid <- x[!missing, , drop = FALSE]
    } else if (is.array(x)) {
      out["type"] <- if (is.matrix(x)) "matrix" else "array"
      # Preserve the first dimension when slicing higher-dimensional arrays.
      if (!is.matrix(x)) dim(x) <- c(nrow(x), prod(dim(x)[-1L]))
      valid <- x[!missing, , drop = FALSE]
    } else {
      out["type"] <- "list"
      valid <- x[!missing]
    }
    out["n_unique"] <- as.character(dplyr::n_distinct(valid))
    return(out)
  }

  valid <- x[!missing]
  n_valid <- length(valid)
  type <- .summary_scalar_type(x)
  out["type"] <- type
  out["n_unique"] <- as.character(length(unique(valid)))
  if (!n_valid) return(out)

  examples <- seq_len(min(3L, n_valid))
  out[paste0("example", examples)] <- as.character(valid[examples])
  if (type != "numeric") {
    # POSIXlt is stored as a list of time components. Tabulate instants.
    if (inherits(valid, "POSIXlt")) valid <- as.POSIXct(valid)
    if (is.raw(valid)) valid <- as.character(valid)
    freq <- table(valid)
    out["most_frequent"] <- names(freq)[which.max(freq)]
  }

  if (type %in% c("numeric", "logical")) {
    out["mean"] <- as.character(mean(valid))
    if (n_valid > 1L) out["sd"] <- as.character(stats::sd(valid))
  }
  if (type == "numeric") {
    qs <- quantile(valid, c(0.25, 0.5, 0.75), names = FALSE)
    out[c("q25", "q50", "q75")] <- as.character(qs)
  }
  if (type %in% c("numeric", "factor", "character", "Date")) {
    if (type == "factor") valid <- as.character(valid)
    out["min"] <- as.character(min(valid))
    out["max"] <- as.character(max(valid))
  }
  out
}

#' Generate Summary Table for a Data Frame
#'
#' Creates a comprehensive summary of all columns in a data.frame, including
#' type, missing values, descriptive statistics, and example values. See
#' [summarize_column()] for the treatment of structured and empty columns.
#'
#' @param .data A data.frame or tibble to summarize.
#' @param cols Optional character vector of column names to summarize. If
#'   `NULL` (the default), all columns are summarized.
#'
#' @returns A data.frame with a `variable` column and all the character fields
#'   returned by [summarize_column()]. There is one row per selected column.
#'   With no columns the same fields are returned with zero rows.
#'
#' @examples
#' df <- data.frame(
#'   id = 1:100,
#'   value = rnorm(100),
#'   category = sample(letters[1:5], 100, replace = TRUE)
#' )
#' get_summary_table(df)
#'
#' @family data quality
#' @export
get_summary_table <- function(.data, cols = NULL) {
  if (!is.data.frame(.data)) {
    cli::cli_abort("{.arg .data} must be a data.frame or tibble.")
  }

  if (!is.null(cols)) {
    miss <- setdiff(cols, names(.data))
    if (length(miss) > 0L) {
      cli::cli_abort("Column{?s} not found in {.arg .data}: {.field {miss}}")
    }
    .data <- as.list(.data)[cols]
  }

  # The template also supplies field names for the zero-column case.
  summaries <- vapply(.data, summarize_column, .summary_template)
  data.frame(
    variable = names(.data),
    t(summaries),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}

#' Diagnose Missing Values
#'
#' Reports NA counts and percentages for each column in a data.frame, sorted
#' by missing percentage in descending order. Each column contributes at most
#' one missing value per row. A matrix, array or nested data frame row is
#' missing if any component is missing. In list columns, `NULL` and scalar
#' `NA` or `NaN` elements are missing. Empty columns have zero percent
#' missing. See [summarize_column()] for details.
#'
#' @param .data A data.frame or tibble to diagnose.
#'
#' @returns An S3 object of class `diagnose_na` containing:
#' \describe{
#'   \item{table}{A data.frame with columns `variable`, `n_na`, `pct_na`, and
#'     `n_valid`, sorted by `pct_na` descending.}
#'   \item{n_cols}{Total number of columns in the input.}
#'   \item{n_with_na}{Number of columns that have at least one NA.}
#' }
#'
#' @examples
#' df <- data.frame(
#'   a = c(1, NA, 3),
#'   b = c(NA, NA, "x"),
#'   c = c(TRUE, FALSE, TRUE)
#' )
#' diagnose_nas(df)
#'
#' @family data quality
#' @export
diagnose_nas <- function(.data) {
  if (!is.data.frame(.data)) {
    cli::cli_abort("{.arg .data} must be a data.frame or tibble.")
  }

  n_rows <- nrow(.data)
  na_counts <- vapply(.data, .column_na_count, integer(1L))

  tbl <- data.frame(
    variable = names(na_counts),
    n_na     = as.integer(na_counts),
    pct_na   = if (n_rows > 0L) round(100 * na_counts / n_rows, 1) else rep(0, length(na_counts)),
    n_valid  = as.integer(n_rows - na_counts),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
  # Sort by pct_na descending
  tbl <- tbl[order(-tbl$pct_na), , drop = FALSE]
  row.names(tbl) <- NULL

  structure(
    list(
      table = tbl,
      n_cols = ncol(.data),
      n_with_na = sum(tbl$n_na > 0L)
    ),
    class = c("diagnose_na", "list")
  )
}

#' @rdname diagnose_nas
#' @param x An object to print.
#' @param ... Additional arguments (currently unused).
#' @export
print.diagnose_na <- function(x, ...) {
  cli::cli_h1("Missing Value Diagnosis")
  cli::cli_text("{x$n_with_na} of {x$n_cols} columns have missing values")

  if (x$n_with_na > 0L) {
    cols_with_na <- x$table[x$table$n_na > 0L, , drop = FALSE]
    display_tbl <- data.frame(
      Variable = cols_with_na$variable,
      `N NA`   = format(cols_with_na$n_na, big.mark = ",", trim = TRUE),
      `Pct NA` = sprintf("%.1f%%", cols_with_na$pct_na),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
    cli::cli_text("")
    .cli_table(display_tbl, right_align = c("N NA", "Pct NA"))
  }

  invisible(x)
}
