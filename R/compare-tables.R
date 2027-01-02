# Bind a list of data.frames, dropping NULLs. Returns NULL if nothing remains.
.rbind_compact <- function(xs) {
  xs <- Filter(Negate(is.null), xs)
  if (!length(xs)) return(NULL)
  # Detail rows carry their keys explicitly. Skip building unique row names
  # across columns only to discard them again.
  do.call(rbind, c(xs, list(make.row.names = FALSE)))
}

# Select only the requested differences before constructing any detail rows.
# Partial sorting gives the cutoff. Break ties in original matched-row order.
.top_differences <- function(changed, delta, top_n) {
  distance <- delta[changed]
  if (length(changed) <= top_n) {
    return(changed[order(distance, decreasing = TRUE, na.last = TRUE)])
  }

  n <- as.integer(top_n)
  if (!n) return(integer())
  distance[is.na(distance)] <- -Inf
  position <- length(distance) - n + 1L
  cutoff <- sort.int(distance, partial = position)[position]
  above <- which(distance > cutoff)
  tied <- head(which(distance == cutoff), n - length(above))
  changed[c(above[order(distance[above], decreasing = TRUE)], tied)]
}

.compare_numeric_column <- function(nm, a, b, tol, top_n, key_fn) {
  delta <- .absolute_delta(a, b)
  na_mismatch <- is.na(a) != is.na(b)
  changed <- which(delta > tol | na_mismatch)
  n <- length(delta) - sum(is.na(delta))
  if (!n && !length(changed)) return(NULL)

  qs <- quantile(delta, probs = c(0, 0.25, 0.5, 0.75, 1),
                 na.rm = TRUE, names = FALSE)
  summary <- data.frame(
    column = nm, n = n, min = qs[1L], q25 = qs[2L], median = qs[3L],
    q75 = qs[4L], max = qs[5L], n_over_tol = length(changed),
    stringsAsFactors = FALSE
  )

  details <- NULL
  if (length(changed)) {
    keep <- .top_differences(changed, delta, top_n)
    value_x <- a[keep]
    value_y <- b[keep]
    abs_diff <- delta[keep]
    # A selected nonmissing pair has a nonzero denominator. Keep percentages
    # plain doubles even for matrix columns wrapped in I().
    pct_diff <- as.double(abs_diff / pmax(abs(value_x), abs(value_y)))
    pct_diff[is.na(abs_diff)] <- NA_real_
    details <- cbind(
      key_fn(keep),
      data.frame(column = rep.int(nm, length(keep)), value_x, value_y,
                 abs_diff, pct_diff, stringsAsFactors = FALSE)
    )
  }
  list(summary = summary, details = details, changed = changed)
}

# Build a match_summary list from disc counts and unmatched counts
.build_match_summary <- function(n_with_disc, n_matched, n_only_x, n_only_y) {
  n_no_disc <- n_matched - n_with_disc
  pct_no <- if (n_matched > 0L) n_no_disc / n_matched else NA_real_
  pct_with <- if (n_matched > 0L) n_with_disc / n_matched else NA_real_
  list(
    only_x = n_only_x,
    only_y = n_only_y,
    matched_no_disc = n_no_disc,
    matched_with_disc = n_with_disc,
    pct_no_disc = pct_no,
    pct_with_disc = pct_with
  )
}

.compare_categorical_column <- function(nm, a, b, top_n, key_fn) {
  instants <- inherits(a, "POSIXct") && inherits(b, "POSIXct")
  if (instants) {
    different <- as.double(a) != as.double(b)
  } else {
    a <- as.character(a)
    b <- as.character(b)
    different <- a != b
  }
  na_x <- is.na(a)
  na_y <- is.na(b)
  n <- sum(!na_x | !na_y)
  if (!n) return(NULL)
  na_mismatch <- na_x != na_y
  changed <- which(different | na_mismatch)
  summary <- data.frame(
    column = nm, n_compared = n, n_mismatched = length(changed),
    pct_mismatched = length(changed) / n, n_na_mismatch = sum(na_mismatch),
    stringsAsFactors = FALSE
  )

  details <- NULL
  if (length(changed)) {
    keep <- head(changed, top_n)
    value_x <- a[keep]
    value_y <- b[keep]
    if (instants) {
      # Format only the retained timestamps. Calendar text has at most six
      # fractional digits, so use epoch seconds when a change would be hidden.
      value_x <- .format_instants(value_x)
      value_y <- .format_instants(value_y)
      hidden <- which(value_x == value_y)
      if (length(hidden)) {
        rows <- keep[hidden]
        value_x[hidden] <- sprintf("%.17g s since epoch", as.double(a[rows]))
        value_y[hidden] <- sprintf("%.17g s since epoch", as.double(b[rows]))
      }
    }
    details <- cbind(
      key_fn(keep),
      data.frame(column = rep.int(nm, length(keep)), value_x, value_y,
                 stringsAsFactors = FALSE)
    )
  }
  list(summary = summary, details = details, changed = changed)
}

# Shared with audit_transform(). Promote before subtracting, so differences
# between two valid integer values can exceed the signed integer range.
.absolute_delta <- function(x, y) {
  if (is.integer(x) && is.integer(y)) x <- as.double(x)
  delta <- abs(x - y)
  # Equal infinities have zero distance. Leave missing pairs missing.
  delta[is.infinite(x) & x == y] <- 0
  delta
}

# Preserve missingness and distinguish repeated local times during DST changes.
.format_instants <- function(x) {
  labels <- format(x, "%Y-%m-%d %H:%M:%OS6 UTC", tz = "UTC")
  missing <- is.na(x)
  labels[missing] <- NA_character_
  # Some instants are outside R's calendar conversion range.
  fallback <- which(!missing & is.na(labels))
  if (length(fallback)) {
    labels[fallback] <- sprintf("%.17g s since epoch", as.double(x[fallback]))
  }
  labels
}

# Slice matrix-valued columns along the row axis. A single subscript would
# silently ignore changes beyond the first column of a matrix.
.aligned_values <- function(column, rows) {
  if (is.matrix(column)) column[rows, , drop = FALSE] else column[rows]
}

# which() returns linear indices. Each successive matrix column addresses
# the same set of matched rows.
.matched_rows <- function(indices, n) {
  if (!length(indices) || max(indices) <= n) return(indices)
  (indices - 1L) %% n + 1L
}

# The count tables have one row per key. Multiply as doubles because a single
# key can produce more pairs than fit in an R integer.
.matched_pair_count <- function(profile_x, profile_y, key_summary, idx_names) {
  if (!profile_x$n_dup_combos && !profile_y$n_dup_combos) {
    return(key_summary$matches)
  }
  counts <- dplyr::inner_join(profile_x$counts, profile_y$counts,
                              by = key_summary$keys)
  sum(as.double(counts[[idx_names[1L]]]) * counts[[idx_names[2L]]])
}

.check_pair_limit <- function(pairs, max_pairs) {
  if (pairs > max_pairs) {
    sizes <- format(c(pairs, max_pairs), big.mark = ",", scientific = FALSE,
                    trim = TRUE)
    cli::cli_abort(
      paste0("Matched row pairs exceed {.arg max_pairs} (",
             sizes[1L], " > ", sizes[2L], ")."),
      call = rlang::caller_env()
    )
  }
}

# Keep just the summaries, selected details, and the running union of rows
# with discrepancies. No list of full-length deltas is retained across columns.
.compare_values <- function(num_cols, cat_cols, get_v1, get_v2, n_rows,
                            key_fn, tol, top_n) {
  columns <- c(num_cols, cat_cols)
  numeric_col <- seq_along(columns) <= length(num_cols)
  summaries <- details <- vector("list", length(columns))
  flags <- logical(n_rows)
  for (i in seq_along(columns)) {
    nm <- columns[i]
    column <- if (numeric_col[i]) {
      .compare_numeric_column(nm, get_v1(nm), get_v2(nm), tol, top_n, key_fn)
    } else {
      .compare_categorical_column(nm, get_v1(nm), get_v2(nm), top_n, key_fn)
    }
    if (is.null(column)) next
    summaries[[i]] <- column$summary
    if (!is.null(column$details)) details[[i]] <- column$details
    flags[.matched_rows(column$changed, n_rows)] <- TRUE
  }

  list(
    numeric_summary = .rbind_compact(summaries[numeric_col]),
    discrepancies = .rbind_compact(details[numeric_col]),
    categorical_summary = .rbind_compact(summaries[!numeric_col]),
    categorical_discrepancies = .rbind_compact(details[!numeric_col]),
    n_with_disc = sum(flags)
  )
}

#' Compare Two Tables
#'
#' Compares two data.frames or tibbles by examining column names, row counts,
#' key overlap, numeric discrepancies, and categorical discrepancies. Useful for
#' validating data processing pipelines.
#'
#' @param x First data.frame or tibble to compare, with unique column names.
#' @param y Second data.frame or tibble to compare, with unique column names.
#' @param key_cols Character vector of column names to use as keys for matching
#'   rows. If `NULL` (default), automatically detects character, factor, and
#'   integer vectors as keys. Matrix columns cannot be keys.
#'   A key must have the same type in both tables, except that integer and
#'   double keys are matched by value.
#'   Supply `character(0)` to compare by row index.
#'   Existing grouping is ignored for the comparison.
#' @param tol Numeric tolerance for comparing numeric columns. Differences
#'   less than or equal to `tol` are considered equal. Defaults to
#'   [`.Machine$double.eps`][.Machine] (machine double-precision).
#' @param top_n Maximum number of row-level discrepancies to store **per
#'   column** (numeric and categorical), and maximum unmatched keys to store.
#'   Defaults to `Inf` (all). Unmatched keys are stored in arbitrary order.
#'   Summaries and counts always cover all compared rows.
#' @param compare_cols Character vector of column names to compare. If `NULL`
#'   (default), all common non-key columns are compared. Matrix values are
#'   compared by position within each matched row and must have the same
#'   width. Exclude nested data frames and higher-dimensional arrays.
#'   Mutually exclusive with `exclude_cols`.
#' @param exclude_cols Character vector of column names to exclude from
#'   comparison. If `NULL` (default), no columns are excluded. Mutually
#'   exclusive with `compare_cols`.
#' @param on_non_unique What to do when the chosen `key_cols` do not form a
#'   primary key (rows are duplicated on the key, or a key column contains
#'   `NA`) in `x` or `y`. `"warn"` (default) issues a warning and proceeds —
#'   note that comparisons will be inflated by cartesian row expansion at the
#'   merge. `"stop"` aborts with the same message.
#' @param file Optional path for a plain UTF-8 text report. With `NULL`
#'   (the default), no file is written. A top-level call to `compare_tables()`
#'   prints the report and writes it to `file`. Assigning the result saves
#'   the report without printing it. Calling `print(result, file = path)`
#'   writes only to the file and returns the comparison invisibly.
#' @param append If `TRUE`, add the report to the end of `file`. By default
#'   an existing file is overwritten.
#' @param show_n Maximum rows shown in each discrepancy or unmatched-key
#'   section. Use `Inf` for all rows stored by `top_n`. Defaults to `5L`.
#'   The comparison remembers this display limit for subsequent printing.
#'   Supply `show_n` to `print()` to override it for one report.
#' @param max_pairs Maximum number of matched row pairs to compare. Use a
#'   non-negative whole number or `Inf` (the default, unlimited). If this
#'   limit would be exceeded, comparison stops before expanding duplicate
#'   keys or writing a report. By position, the number of pairs is the
#'   smaller row count. The limit applies only when comparing values.
#'
#' @returns An S3 object of class `compare_tbl` containing:
#' \describe{
#'   \item{name_x, name_y}{Names of the compared objects}
#'   \item{common_columns}{Column names present in both tables}
#'   \item{only_x}{Column names only in x}
#'   \item{only_y}{Column names only in y}
#'   \item{type_mismatches}{Data.frame of columns with different types, or NULL}
#'   \item{nrow_x}{Number of rows in x}
#'   \item{nrow_y}{Number of rows in y}
#'   \item{key_summary}{List summarising the chosen keys and their overlap, or
#'     `NULL` if no keys could be determined. Fields: `keys`, `auto` (logical),
#'     `x_unique`, `y_unique`, `matches`, `only_x`, `only_y`, `is_pk_x`,
#'     `is_pk_y` (logical: do `keys` uniquely identify rows in each table),
#'     `n_dup_combos_x`, `n_dup_combos_y` (number of key combinations appearing
#'     more than once), `has_na_keys_x`, `has_na_keys_y` (NA values present in
#'     any key column).}
#'   \item{numeric_summary}{Data.frame of numeric discrepancy quantiles (with
#'     `n_over_tol` count), or NULL}
#'   \item{comparison_method}{How columns were compared (`"keys"`,
#'     `"row_index"`, or `NA`)}
#'   \item{rows_matched}{Number of rows matched on keys}
#'   \item{key_template}{Zero-row data.frame with the key names and types
#'     used in discrepancy tables.}
#'   \item{tol}{The tolerance used}
#'   \item{top_n}{The top_n used}
#'   \item{discrepancies}{Data.frame of row-level numeric discrepancies
#'     exceeding `tol` (or where one side is `NA`), with key columns (or
#'     `row_index`), `column`, `value_x`, `value_y`, `abs_diff`, and
#'     `pct_diff` (relative difference as a proportion). NULL if none.}
#'   \item{categorical_summary}{Data.frame with `column`, `n_compared`,
#'     `n_mismatched`, `pct_mismatched` (proportion, 0--1), `n_na_mismatch`,
#'     or NULL}
#'   \item{categorical_discrepancies}{Data.frame of row-level categorical
#'     discrepancies with key columns (or `row_index`), `column`, `value_x`,
#'     `value_y`. NULL if none.}
#'   \item{total_discrepancies}{Total number of cell-level discrepancies
#'     across all column types (not limited by `top_n`)}
#'   \item{only_x_keys}{Data.frame of key combinations only in x (up to
#'     `top_n` rows), or NULL}
#'   \item{only_y_keys}{Data.frame of key combinations only in y (up to
#'     `top_n` rows), or NULL}
#'   \item{match_summary}{List with `only_x`, `only_y`, `matched_no_disc`,
#'     `matched_with_disc`, `pct_no_disc` (proportion, 0--1),
#'     `pct_with_disc` (proportion, 0--1)}
#' }
#'
#' Use [as.data.frame()] to extract the stored numeric and categorical
#' discrepancies as a single tidy data.frame, including key columns even
#' when there are no discrepancies. Keys that conflict with `column`, `type`,
#' `value_x`, `value_y`, `abs_diff`, or `pct_diff` receive a unique numeric
#' suffix in discrepancy tables. Original names remain in `key_summary$keys`.
#' POSIXct columns are compared as instants. Timestamps are displayed in UTC,
#' with seconds since the epoch for sub-microsecond changes. Printed tables
#' use `<NA>` for missing keys and quote the literal string `"<NA>"`.
#'
#' @examples
#' x <- data.frame(id = 1:3, value = c(10.0, 20.0, 30.0))
#' y <- data.frame(id = 1:3, value = c(10.1, 20.0, 30.5))
#' compare_tables(x, y)
#'
#' # With tolerance — differences <= 0.15 are considered equal
#' compare_tables(x, y, tol = 0.15)
#'
#' # Print and save, or assign the result to save quietly
#' path <- tempfile(fileext = ".txt")
#' compare_tables(x, y, key_cols = "id", file = path, show_n = Inf)
#' result <- compare_tables(x, y, key_cols = "id", file = path, append = TRUE)
#' print(result, show_n = 1L)
#'
#' # Categorical columns are also compared
#' a <- data.frame(id = 1:3, status = c("ok", "warn", "fail"),
#'                  stringsAsFactors = FALSE)
#' b <- data.frame(id = 1:3, status = c("ok", "warn", "error"),
#'                  stringsAsFactors = FALSE)
#' compare_tables(a, b, key_cols = "id")
#'
#' @family join validation
#' @export
compare_tables <- function(x, y, key_cols = NULL, tol = .Machine$double.eps,
                           top_n = Inf, compare_cols = NULL,
                           exclude_cols = NULL,
                           on_non_unique = c("warn", "stop"),
                           file = NULL, append = FALSE, show_n = 5L,
                           max_pairs = Inf) {
  name_x <- deparse1(substitute(x))
  name_y <- deparse1(substitute(y))
  on_non_unique <- match.arg(on_non_unique)
  .validate_comparison_output(file, append, show_n)

  if (!is.data.frame(x)) {
    cli::cli_abort("{.arg x} must be a data.frame or tibble.")
  }
  if (!is.data.frame(y)) {
    cli::cli_abort("{.arg y} must be a data.frame or tibble.")
  }
  if (!is.numeric(tol) || length(tol) != 1L || is.na(tol) || tol < 0) {
    cli::cli_abort("{.arg tol} must be a single non-negative number.")
  }
  if (!is.numeric(top_n) || length(top_n) != 1L || is.na(top_n) || top_n <= 0) {
    cli::cli_abort("{.arg top_n} must be a single positive number or {.code Inf}.")
  }
  if (!is.numeric(max_pairs) || length(max_pairs) != 1L ||
        !is.null(dim(max_pairs)) || is.na(max_pairs) || max_pairs < 0 ||
        max_pairs != trunc(max_pairs)) {
    cli::cli_abort(
      "{.arg max_pairs} must be a non-negative integer or {.code Inf}."
    )
  }
  if (!is.null(compare_cols) && !is.null(exclude_cols)) {
    cli::cli_abort("{.arg compare_cols} and {.arg exclude_cols} cannot both be specified.")
  }
  if (!is.null(compare_cols) && (!is.character(compare_cols) || length(compare_cols) == 0L)) {
    cli::cli_abort("{.arg compare_cols} must be a character vector.")
  }
  if (!is.null(exclude_cols) && (!is.character(exclude_cols) || length(exclude_cols) == 0L)) {
    cli::cli_abort("{.arg exclude_cols} must be a character vector.")
  }

  n1 <- nrow(x)
  n2 <- nrow(y)

  names1 <- names(x)
  names2 <- names(y)
  if (anyDuplicated(names1) || anyDuplicated(names2)) {
    cli::cli_abort("Column names in {.arg x} and {.arg y} must be unique.")
  }

  common_cols <- intersect(names1, names2)
  only_x <- setdiff(names1, names2)
  only_y <- setdiff(names2, names1)

  # Type mismatches in common columns
  type_mismatches <- NULL
  if (length(common_cols) > 0L) {
    type_list <- lapply(common_cols, function(nm) {
      type1 <- class(x[[nm]])[1L]
      type2 <- class(y[[nm]])[1L]
      if (type1 != type2) {
        data.frame(column = nm, type_x = type1, type_y = type2,
                   stringsAsFactors = FALSE)
      } else {
        NULL
      }
    })
    type_mismatches <- .rbind_compact(type_list)
  }

  if (length(common_cols) == 0L) {
    cli::cli_abort("No matching column names between {.arg x} and {.arg y}.")
  }

  # Determine keys
  mismatched_cols <- if (!is.null(type_mismatches)) type_mismatches$column else character(0L)
  auto_keys <- FALSE

  if (is.null(key_cols)) {
    key_cols <- common_cols[vapply(common_cols, function(nm) {
      if (nm %in% mismatched_cols) return(FALSE)
      is_key_type <- function(col) {
        is.null(dim(col)) && (is.integer(col) || is.factor(col) || is.character(col))
      }
      is_key_type(x[[nm]]) && is_key_type(y[[nm]])
    }, logical(1L))]
    auto_keys <- TRUE
  } else {
    if (!is.character(key_cols) || anyNA(key_cols) || anyDuplicated(key_cols)) {
      cli::cli_abort("{.arg key_cols} must be a character vector of unique column names.")
    }
    key_cols <- unname(key_cols)
    miss1 <- setdiff(key_cols, names1)
    miss2 <- setdiff(key_cols, names2)
    if (length(miss1) > 0L || length(miss2) > 0L) {
      cli::cli_abort(c(
        "Some {.arg key_cols} not present in both tables.",
        if (length(miss1)) paste0("Missing from x: ", paste(miss1, collapse = ", ")),
        if (length(miss2)) paste0("Missing from y: ", paste(miss2, collapse = ", "))
      ))
    }
    for (nm in key_cols) {
      if (!is.null(dim(x[[nm]])) || !is.null(dim(y[[nm]]))) {
        cli::cli_abort("Key column {.field {nm}} must be a vector without dimensions.")
      }
    }
    # User-supplied keys must have the same class in x and y. Integer and double
    # keys match by value: read.csv() reads whole numbers as integers, read_csv()
    # as doubles.
    key_type_diffs <- vapply(key_cols, function(nm) {
      a <- x[[nm]]
      b <- y[[nm]]
      plain_numbers <- is.numeric(a) && is.numeric(b) && !is.object(a) && !is.object(b)
      !plain_numbers && class(a)[1L] != class(b)[1L]
    }, logical(1L))
    if (any(key_type_diffs)) {
      bad <- key_cols[key_type_diffs]
      details <- vapply(bad, function(nm) {
        paste0(nm, ": ", class(x[[nm]])[1L], " (x) vs ", class(y[[nm]])[1L], " (y)")
      }, character(1L))
      cli::cli_abort(c(
        "Key column{?s} {.field {bad}} {?has/have} different classes in {.arg x} and {.arg y}.",
        setNames(details, rep("x", length(details)))
      ))
    }
  }

  # Key overlap
  key_summary <- NULL
  key_template <- data.frame(row_index = integer())
  only_x_keys_df <- NULL
  only_y_keys_df <- NULL
  if (length(key_cols) > 0L) {
    x <- dplyr::ungroup(x)
    y <- dplyr::ungroup(y)
    idx_names <- utils::tail(make.unique(c(key_cols, ".row_x", ".row_y")), 2L)
    profile_x <- .key_profile(x, key_cols, count_name = idx_names[1L])
    profile_y <- .key_profile(y, key_cols, count_name = idx_names[2L])
    u1 <- profile_x$unique_keys
    u2 <- profile_y$unique_keys
    match_keys <- dplyr::intersect(u1, u2)
    only_x_keys_full <- dplyr::setdiff(u1, u2)
    only_y_keys_full <- dplyr::setdiff(u2, u1)

    # Reserve result fields before binding keys to discrepancy columns.
    fields <- c("column", "type", "value_x", "value_y", "abs_diff", "pct_diff")
    key_template <- as.data.frame(match_keys[0, , drop = FALSE])
    names(key_template) <- make.unique(c(fields, key_cols))[-seq_along(fields)]

    has_na_keys_x <- any(profile_x$na_in_keys)
    has_na_keys_y <- any(profile_y$na_in_keys)
    is_pk_x <- profile_x$is_pk
    is_pk_y <- profile_y$is_pk
    n_dup_combos_x <- profile_x$n_dup_combos
    n_dup_combos_y <- profile_y$n_dup_combos

    key_summary <- list(
      keys = key_cols,
      auto = auto_keys,
      x_unique = nrow(u1),
      y_unique = nrow(u2),
      matches = nrow(match_keys),
      only_x = nrow(only_x_keys_full),
      only_y = nrow(only_y_keys_full),
      is_pk_x = is_pk_x,
      is_pk_y = is_pk_y,
      n_dup_combos_x = n_dup_combos_x,
      n_dup_combos_y = n_dup_combos_y,
      has_na_keys_x = has_na_keys_x,
      has_na_keys_y = has_na_keys_y
    )

    if (nrow(only_x_keys_full) > 0L) {
      only_x_keys_df <- as.data.frame(head(only_x_keys_full, top_n),
                                       stringsAsFactors = FALSE)
    }
    if (nrow(only_y_keys_full) > 0L) {
      only_y_keys_df <- as.data.frame(head(only_y_keys_full, top_n),
                                       stringsAsFactors = FALSE)
    }

    # Surface non-PK status: warn (default) or stop. Reasons: row duplication
    # causes cartesian expansion at merge; NA keys yield ambiguous matches.
    if (!is_pk_x || !is_pk_y) {
      bad_tbls <- c(if (!is_pk_x) name_x, if (!is_pk_y) name_y)
      reason_bits <- c(
        if (!is_pk_x && n_dup_combos_x > 0L)
          paste0(name_x, ": ", n_dup_combos_x, " duplicate key combination(s)"),
        if (!is_pk_y && n_dup_combos_y > 0L)
          paste0(name_y, ": ", n_dup_combos_y, " duplicate key combination(s)"),
        if (!is_pk_x && has_na_keys_x) paste0(name_x, ": NA in key column(s)"),
        if (!is_pk_y && has_na_keys_y) paste0(name_y, ": NA in key column(s)")
      )
      msg <- c(
        "Key columns are not a primary key in {bad_tbls}; comparison rows may be inflated by cartesian expansion.",
        setNames(reason_bits, rep("x", length(reason_bits)))
      )
      if (on_non_unique == "stop") {
        cli::cli_abort(msg)
      } else {
        cli::cli_warn(msg)
      }
    }
  }

  # Determine value columns to compare (non-key common columns)
  value_cols <- setdiff(common_cols, key_cols)
  if (!is.null(compare_cols)) {
    bad <- setdiff(compare_cols, value_cols)
    if (length(bad) > 0L) {
      cli::cli_abort(c(
        "Some {.arg compare_cols} not found among common non-key columns.",
        paste0("Not found: ", paste(bad, collapse = ", "))
      ))
    }
    value_cols <- intersect(value_cols, compare_cols)
  }
  if (!is.null(exclude_cols)) {
    unknown <- setdiff(exclude_cols, value_cols)
    if (length(unknown) > 0L) {
      cli::cli_warn(
        "Some {.arg exclude_cols} not found among common non-key columns and will be ignored: {.field {unknown}}."
      )
    }
    value_cols <- setdiff(value_cols, exclude_cols)
  }

  # A single subscript silently flattens arrays and selects columns from
  # nested data frames. Only rectangular matrices have a row mapping here.
  for (nm in value_cols) {
    a <- x[[nm]]
    b <- y[[nm]]
    if (is.null(dim(a)) && is.null(dim(b))) next
    if (!is.matrix(a) || !is.matrix(b) || ncol(a) != ncol(b)) {
      cli::cli_abort(c(
        "Column {.field {nm}} must contain vectors or matrices of equal width.",
        "i" = "Use {.arg exclude_cols} to skip this column."
      ))
    }
  }

  # Split value columns into numeric and categorical
  num_cols <- value_cols[vapply(value_cols, function(nm) {
    if (nm %in% mismatched_cols) return(FALSE)
    is.numeric(x[[nm]]) && is.numeric(y[[nm]])
  }, logical(1L))]
  cat_cols <- setdiff(value_cols, c(mismatched_cols, num_cols))

  num_summary <- NULL
  cat_summary <- NULL
  comparison_method <- NA_character_
  rows_matched <- NA_integer_
  discrepancies <- NULL
  cat_discrepancies <- NULL
  match_summary <- NULL

  has_num <- length(num_cols) > 0L
  has_cat <- length(cat_cols) > 0L

  if (has_num || has_cat) {
    if (length(key_cols) == 0L) {
      comparison_method <- "row_index"
      maxn <- min(n1, n2)
      .check_pair_limit(maxn, max_pairs)
      idx <- seq_len(maxn)

      get_v1 <- function(nm) .aligned_values(x[[nm]], idx)
      get_v2 <- function(nm) .aligned_values(y[[nm]], idx)
      key_fn <- function(keep) {
        data.frame(row_index = .matched_rows(keep, maxn), stringsAsFactors = FALSE)
      }

      n_rows <- maxn
      n_only_x <- n1 - maxn
      n_only_y <- n2 - maxn

      # Unmatched row indices for row-index mode
      if (n_only_x > 0L) {
        only_x_keys_df <- data.frame(
          row_index = head(seq.int(maxn + 1L, n1), top_n),
          stringsAsFactors = FALSE
        )
      }
      if (n_only_y > 0L) {
        only_y_keys_df <- data.frame(
          row_index = head(seq.int(maxn + 1L, n2), top_n),
          stringsAsFactors = FALSE
        )
      }
    } else {
      comparison_method <- "keys"
      if (is.finite(max_pairs)) {
        pairs <- .matched_pair_count(
          profile_x, profile_y, key_summary, idx_names
        )
        .check_pair_limit(pairs, max_pairs)
      }
      # Align row positions only. Existing .x/.y suffixes on value columns
      # cannot affect the mapping, even for cartesian matches.
      lhs <- x[key_cols]
      rhs <- y[key_cols]
      lhs[[idx_names[1L]]] <- seq_len(n1)
      rhs[[idx_names[2L]]] <- seq_len(n2)
      merged <- dplyr::inner_join(lhs, rhs, by = key_cols)
      rows_matched <- nrow(merged)

      get_v1 <- function(nm) .aligned_values(x[[nm]], merged[[idx_names[1L]]])
      get_v2 <- function(nm) .aligned_values(y[[nm]], merged[[idx_names[2L]]])
      key_fn <- function(keep) {
        rows <- .matched_rows(keep, rows_matched)
        keys <- as.data.frame(merged[rows, key_cols, drop = FALSE])
        row.names(keys) <- NULL
        names(keys) <- names(key_template)
        keys
      }

      n_rows <- rows_matched
      n_only_x <- key_summary$only_x
      n_only_y <- key_summary$only_y
    }

    analysis <- .compare_values(num_cols, cat_cols, get_v1, get_v2, n_rows,
                                key_fn, tol, top_n)
    num_summary <- analysis$numeric_summary
    discrepancies <- analysis$discrepancies
    cat_summary <- analysis$categorical_summary
    cat_discrepancies <- analysis$categorical_discrepancies
    match_summary <- .build_match_summary(
      analysis$n_with_disc, n_rows, n_only_x, n_only_y
    )
  } else if (length(key_cols) > 0L) {
    # Keys exist but no value columns to compare
    match_summary <- list(
      only_x = key_summary$only_x,
      only_y = key_summary$only_y,
      matched_no_disc = key_summary$matches,
      matched_with_disc = 0L,
      pct_no_disc = if (key_summary$matches > 0L) 1 else NA_real_,
      pct_with_disc = if (key_summary$matches > 0L) 0 else NA_real_
    )
  }

  # Total discrepancies (true count from summaries, not limited by top_n)
  n_num_total <- if (!is.null(num_summary)) sum(num_summary$n_over_tol) else 0L
  n_cat_total <- if (!is.null(cat_summary)) sum(cat_summary$n_mismatched) else 0L
  total_discrepancies <- n_num_total + n_cat_total

  result <- list(
    name_x = name_x,
    name_y = name_y,
    common_columns = common_cols,
    only_x = only_x,
    only_y = only_y,
    type_mismatches = type_mismatches,
    nrow_x = n1,
    nrow_y = n2,
    key_summary = key_summary,
    key_template = key_template,
    numeric_summary = num_summary,
    comparison_method = comparison_method,
    rows_matched = rows_matched,
    tol = tol,
    top_n = top_n,
    discrepancies = discrepancies,
    categorical_summary = cat_summary,
    categorical_discrepancies = cat_discrepancies,
    total_discrepancies = total_discrepancies,
    only_x_keys = only_x_keys_df,
    only_y_keys = only_y_keys_df,
    match_summary = match_summary
  )
  class(result) <- c("compare_tbl", "list")
  # Only the display limit persists. Auto-printing must never write again.
  if (show_n != 5L) attr(result, "show_n") <- show_n
  if (!is.null(file)) .write_comparison(result, file, append, show_n)
  result
}

# Print "... and N more" with an optional note when top_n truncated storage
.print_remaining <- function(total, n_displayed, n_stored) {
  remaining <- total - n_displayed
  if (remaining <= 0L) return(invisible())
  msg <- format(remaining, big.mark = ",")
  if (n_stored < total) {
    cli::cli_text("    {.emph ... and {msg} more ({format(n_stored, big.mark = ',')} stored)}")
  } else {
    cli::cli_text("    {.emph ... and {msg} more}")
  }
}

.validate_comparison_output <- function(file, append, show_n) {
  if (!is.numeric(show_n) || length(show_n) != 1L || is.na(show_n) ||
      show_n < 0 || show_n != trunc(show_n)) {
    cli::cli_abort("{.arg show_n} must be a single non-negative integer or {.code Inf}.")
  }
  if (!is.logical(append) || length(append) != 1L || is.na(append)) {
    cli::cli_abort("{.arg append} must be TRUE or FALSE.")
  }
  if (!is.null(file)) {
    if (!is.character(file) || length(file) != 1L || is.na(file) ||
        !nzchar(file) || dir.exists(file)) {
      cli::cli_abort("{.arg file} must be a single non-empty file path.")
    }
    directory <- dirname(file)
    if (!dir.exists(directory)) {
      cli::cli_abort("The directory {.path {directory}} for {.arg file} does not exist.")
    }
  }
}

.write_comparison <- function(x, file, append, show_n) {
  # Finish rendering before opening the destination for replacement.
  report <- cli::ansi_strip(cli::cli_fmt(.render_comparison(x, show_n)))
  con <- base::file(file, open = if (append) "ab" else "wb")
  on.exit(close(con), add = TRUE)
  writeLines(enc2utf8(report), con, useBytes = TRUE)
}

#' @rdname compare_tables
#' @param ... Additional arguments (currently unused).
#' @export
print.compare_tbl <- function(x, show_n = attr(x, "show_n", exact = TRUE) %||% 5L,
                              ..., file = NULL, append = FALSE) {
  .validate_comparison_output(file, append, show_n)
  if (is.null(file)) {
    .render_comparison(x, show_n)
  } else {
    .write_comparison(x, file, append, show_n)
  }
  invisible(x)
}

.render_comparison <- function(x, show_n) {
  cli::cli_h1("Table Comparison: {x$name_x} vs {x$name_y}")
  sec <- 0L

  # Row counts
  sec <- sec + 1L
  cli::cli_text("{.strong {sec}. Row counts}")
  row_diff <- x$nrow_x - x$nrow_y
  cli::cli_text("  {x$name_x}: {format(x$nrow_x, big.mark = ',')} rows")
  cli::cli_text("  {x$name_y}: {format(x$nrow_y, big.mark = ',')} rows")
  diff_str <- .format_delta(row_diff)
  cli::cli_text("  Difference: {diff_str}")

  # Column names
  cli::cli_text("")
  sec <- sec + 1L
  cli::cli_text("{.strong {sec}. Column names}")
  cli::cli_text("  Matching columns: {length(x$common_columns)}")
  if (length(x$only_x) > 0L) {
    cli::cli_text("  Only in {x$name_x}: {length(x$only_x)} ({.field {x$only_x}})")
  } else {
    cli::cli_text("  Only in {x$name_x}: 0")
  }
  if (length(x$only_y) > 0L) {
    cli::cli_text("  Only in {x$name_y}: {length(x$only_y)} ({.field {x$only_y}})")
  } else {
    cli::cli_text("  Only in {x$name_y}: 0")
  }

  n_mismatches <- if (is.null(x$type_mismatches)) 0L else nrow(x$type_mismatches)
  cli::cli_text("  Type mismatches: {n_mismatches}")
  if (n_mismatches > 0L) {
    .cli_table(x$type_mismatches, indent = 4L)
  }

  # Key summary
  cli::cli_text("")
  sec <- sec + 1L
  cli::cli_text("{.strong {sec}. Key columns}")
  ks <- x$key_summary
  if (is.null(ks)) {
    if (is.na(x$comparison_method) || x$comparison_method != "row_index") {
      cli::cli_text("  No common character/factor/integer columns found.")
    } else {
      cli::cli_text("  No key columns; comparing by row index.")
    }
  } else {
    auto_lbl <- if (ks$auto) " (auto-detected)" else ""
    cli::cli_text("  Key columns: {.field {ks$keys}}{auto_lbl}")
    cli::cli_text("  Distinct combos in {x$name_x}: {format(ks$x_unique, big.mark = ',')}")
    cli::cli_text("  Distinct combos in {x$name_y}: {format(ks$y_unique, big.mark = ',')}")
    pk_lbl <- function(is_pk, n_dup, has_na) {
      if (isTRUE(is_pk)) return("yes")
      bits <- c(
        if (isTRUE(n_dup > 0L)) paste0(format(n_dup, big.mark = ","), " duplicate combo(s)"),
        if (isTRUE(has_na)) "NA in key column(s)"
      )
      paste0("no (", paste(bits, collapse = "; "), ")")
    }
    cli::cli_text("  Primary key in {x$name_x}: {pk_lbl(ks$is_pk_x, ks$n_dup_combos_x, ks$has_na_keys_x)}")
    cli::cli_text("  Primary key in {x$name_y}: {pk_lbl(ks$is_pk_y, ks$n_dup_combos_y, ks$has_na_keys_y)}")
  }

  # Row matching (only shown when match_summary exists)
  ms <- x$match_summary
  if (!is.null(ms)) {
    cli::cli_text("")
    sec <- sec + 1L
    tol_val <- x$tol
    tol_lbl <- if (!is.null(tol_val) && tol_val > .Machine$double.eps) {
      paste0(" (tol = ", format(tol_val, scientific = FALSE), ")")
    } else {
      ""
    }
    cli::cli_text("{.strong {sec}. Row matching}{tol_lbl}")
    cli::cli_text("  Only in {x$name_x}: {format(ms$only_x, big.mark = ',')}")
    cli::cli_text("  Only in {x$name_y}: {format(ms$only_y, big.mark = ',')}")
    if (!is.na(ms$pct_no_disc)) {
      pct_no_lbl <- round(ms$pct_no_disc * 100, 1)
      pct_with_lbl <- round(ms$pct_with_disc * 100, 1)
      cli::cli_text("  Matched, no discrepancies: {format(ms$matched_no_disc, big.mark = ',')} ({pct_no_lbl}%)")
      cli::cli_text("  Matched, with discrepancies: {format(ms$matched_with_disc, big.mark = ',')} ({pct_with_lbl}%)")
    } else {
      cli::cli_text("  Matched, no discrepancies: {format(ms$matched_no_disc, big.mark = ',')}")
      cli::cli_text("  Matched, with discrepancies: {format(ms$matched_with_disc, big.mark = ',')}")
    }

    # Total cell discrepancies
    td <- x$total_discrepancies
    if (!is.null(td) && td > 0L) {
      n_num_d <- if (!is.null(x$numeric_summary)) sum(x$numeric_summary$n_over_tol) else 0L
      n_cat_d <- if (!is.null(x$categorical_summary)) sum(x$categorical_summary$n_mismatched) else 0L
      cli::cli_text("  Total cell discrepancies: {format(td, big.mark = ',')} ({format(n_num_d, big.mark = ',')} numeric, {format(n_cat_d, big.mark = ',')} categorical)")
    }

    # Show unmatched keys
    if (!is.null(x$only_x_keys) && nrow(x$only_x_keys) > 0L) {
      cli::cli_text("")
      cli::cli_text("  Unmatched keys in {x$name_x}:")
      display_keys <- head(x$only_x_keys, show_n)
      .cli_table(display_keys, indent = 4L)
      .print_remaining(ms$only_x, nrow(display_keys), nrow(x$only_x_keys))
    }
    if (!is.null(x$only_y_keys) && nrow(x$only_y_keys) > 0L) {
      cli::cli_text("")
      cli::cli_text("  Unmatched keys in {x$name_y}:")
      display_keys <- head(x$only_y_keys, show_n)
      .cli_table(display_keys, indent = 4L)
      .print_remaining(ms$only_y, nrow(display_keys), nrow(x$only_y_keys))
    }
  }

  # Numeric discrepancies
  cli::cli_text("")
  sec <- sec + 1L
  cli::cli_text("{.strong {sec}. Numeric discrepancies (absolute differences)}")
  if (is.na(x$comparison_method)) {
    cli::cli_text("  No common numeric columns found.")
  } else {
    if (x$comparison_method == "row_index") {
      cli::cli_text("  Compared by row index.")
    } else {
      cli::cli_text("  Compared after merging on keys.")
      cli::cli_text("  Rows matched: {format(x$rows_matched, big.mark = ',')}")
    }

    if (!is.null(x$numeric_summary) && nrow(x$numeric_summary) > 0L) {
      ns <- x$numeric_summary
      display_tbl <- data.frame(
        Column     = ns$column,
        N          = format(ns$n, big.mark = ",", trim = TRUE),
        Min        = format(round(ns$min, 4), trim = TRUE),
        Q25        = format(round(ns$q25, 4), trim = TRUE),
        Median     = format(round(ns$median, 4), trim = TRUE),
        Q75        = format(round(ns$q75, 4), trim = TRUE),
        Max        = format(round(ns$max, 4), trim = TRUE),
        `>tol`     = format(ns$n_over_tol, big.mark = ",", trim = TRUE),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
      cli::cli_text("")
      .cli_table(display_tbl, right_align = c("N", "Min", "Q25", "Median", "Q75", "Max", ">tol"), indent = 4L)
    }

    # Show top discrepancies
    if (!is.null(x$discrepancies) && nrow(x$discrepancies) > 0L) {
      cli::cli_text("")
      cli::cli_text("  Top discrepancies:")
      disc_show <- head(x$discrepancies, show_n)
      # Format numeric columns for display (handle NA values)
      disc_display <- disc_show
      disc_display$value_x <- ifelse(is.na(disc_display$value_x), "NA",
        format(round(disc_display$value_x, 4), trim = TRUE))
      disc_display$value_y <- ifelse(is.na(disc_display$value_y), "NA",
        format(round(disc_display$value_y, 4), trim = TRUE))
      disc_display$abs_diff <- ifelse(is.na(disc_display$abs_diff), "NA",
        format(round(disc_display$abs_diff, 4), trim = TRUE))
      disc_display$pct_diff <- ifelse(is.na(disc_display$pct_diff), "NA",
        paste0(format(round(disc_display$pct_diff * 100, 1), trim = TRUE), "%"))
      # Determine which columns to right-align
      ralign <- intersect(c("row_index", "value_x", "value_y", "abs_diff", "pct_diff"), names(disc_display))
      .cli_table(disc_display, right_align = ralign, indent = 4L)
      .print_remaining(sum(x$numeric_summary$n_over_tol), nrow(disc_show),
                       nrow(x$discrepancies))
    }
  }

  # Categorical discrepancies
  cli::cli_text("")
  sec <- sec + 1L
  cli::cli_text("{.strong {sec}. Categorical discrepancies}")
  has_comparison <- !is.na(x$comparison_method)
  if (!has_comparison) {
    cli::cli_text("  No value columns compared.")
  } else if (is.null(x$categorical_summary) || nrow(x$categorical_summary) == 0L) {
    cli::cli_text("  No categorical discrepancies found.")
  } else {
    cs <- x$categorical_summary
    display_tbl <- data.frame(
      Column     = cs$column,
      N          = format(cs$n_compared, big.mark = ",", trim = TRUE),
      Mismatched = format(cs$n_mismatched, big.mark = ",", trim = TRUE),
      `%Mismatch` = ifelse(is.na(cs$pct_mismatched), "NA",
        paste0(format(round(cs$pct_mismatched * 100, 1), trim = TRUE), "%")),
      `NA mismatch` = format(cs$n_na_mismatch, big.mark = ",", trim = TRUE),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
    cli::cli_text("")
    .cli_table(display_tbl, right_align = c("N", "Mismatched", "%Mismatch", "NA mismatch"), indent = 4L)

    n_total_na <- sum(cs$n_na_mismatch)
    if (n_total_na > 0L) {
      cli::cli_text("  {.emph Note: {format(n_total_na, big.mark = ',')} NA-vs-value mismatch(es) are included in the mismatch counts.}")
    }

    if (!is.null(x$categorical_discrepancies) && nrow(x$categorical_discrepancies) > 0L) {
      cli::cli_text("")
      cli::cli_text("  Top discrepancies:")
      disc_show <- head(x$categorical_discrepancies, show_n)
      disc_display <- disc_show
      ralign <- intersect(c("row_index"), names(disc_display))
      .cli_table(disc_display, right_align = ralign, indent = 4L)
      .print_remaining(sum(cs$n_mismatched), nrow(disc_show),
                       nrow(x$categorical_discrepancies))
    }
  }

  invisible(x)
}

# -- as.data.frame method ----------------------------------------------------

#' @rdname compare_tables
#' @param row.names Passed to [as.data.frame()]. Default `NULL`.
#' @param optional Passed to [as.data.frame()]. Default `FALSE`.
#' @export
as.data.frame.compare_tbl <- function(x, row.names = NULL, optional = FALSE, ...) {
  # Older saved comparisons have no template.
  key_nms <- names(x$key_template) %||% x$key_summary$keys %||% "row_index"

  num_part <- NULL
  if (!is.null(x$discrepancies) && nrow(x$discrepancies) > 0L) {
    d <- x$discrepancies
    d$value_x <- as.character(d$value_x)
    d$value_y <- as.character(d$value_y)
    d$type <- "numeric"
    num_part <- d[c(key_nms, "column", "type", "value_x", "value_y", "abs_diff", "pct_diff")]
  }

  cat_part <- NULL
  if (!is.null(x$categorical_discrepancies) && nrow(x$categorical_discrepancies) > 0L) {
    d <- x$categorical_discrepancies
    d$type <- "categorical"
    d$abs_diff <- NA_real_
    d$pct_diff <- NA_real_
    cat_part <- d[c(key_nms, "column", "type", "value_x", "value_y", "abs_diff", "pct_diff")]
  }

  out <- .rbind_compact(list(num_part, cat_part))
  if (is.null(out)) {
    # Return empty data.frame with correctly typed columns
    out <- data.frame(
      column = character(0L), type = character(0L),
      value_x = character(0L), value_y = character(0L),
      abs_diff = numeric(0L), pct_diff = numeric(0L),
      stringsAsFactors = FALSE
    )
    if (!is.null(x$key_template)) out <- cbind(x$key_template, out)
  }
  row.names(out) <- row.names
  out
}
