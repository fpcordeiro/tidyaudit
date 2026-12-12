#' Tabulate Variables
#'
#' Produces one-way frequency tables or two-way crosstabulations. One variable
#' gives counts, percentages, and cumulative percentages; two variables give a
#' crosstabulation matrix with row/column totals.
#'
#' @param .data A data.frame or tibble.
#' @param ... One or two unquoted column names to tabulate. One variable
#'   produces a one-way frequency table; two produce a two-way crosstabulation.
#' @param .wt Optional unquoted column to use as frequency weights.
#'   When supplied, frequencies are weighted sums instead of row counts.
#' @param .sort How to order the rows (and columns in two-way tables).
#'   `"value_asc"` (default) sorts alphabetically (or by factor levels),
#'   `"value_desc"` sorts in reverse, `"freq_desc"` sorts by frequency
#'   descending, `"freq_asc"` sorts by frequency ascending.
#' @param .cutoff Controls how many values to display.
#'   An integer >= 1 keeps the top-N values by frequency.
#'   A number in (0, 1) keeps values that cumulatively account for that
#'   proportion of the total. Remaining values are grouped under `"(Other)"`.
#'   For two-way tables, the cutoff applies to the row variable only.
#' @param .na How to handle `NA` values. `"include"` (default) treats `NA` as a
#'   category, `"exclude"` drops `NA` rows before tabulation, `"only"` shows
#'   only `NA` rows. For two-way tables either variable can be missing.
#'   Rows with a missing column category contribute to the row cutoff.
#'   A missing row category stays separate from the cutoff.
#' @param .display Cell contents for two-way crosstabulations. One of
#'   `"count"` (default), `"row_pct"`, `"col_pct"`, or `"total_pct"`.
#'   Ignored for one-way tables.
#'
#' @returns An S3 object of class `tidyaudit_tab`. Use [as.data.frame()] to
#'   extract the underlying table without the margins. In a two-way table,
#'   `counts` holds the unformatted cell counts. If labels collide, numeric
#'   suffixes distinguish them. Empty column names become `"(empty)"`.
#'   When labels need repair, `label_map$rows` or `label_map$columns` records
#'   each output label, original value and kind (`"value"`, `"missing"`,
#'   `"other"` or `"total"`) for the affected axis.
#'
#' @examples
#' tab(mtcars, cyl)
#' tab(mtcars, cyl, .sort = "freq_desc")
#' tab(mtcars, cyl, gear)
#' tab(mtcars, cyl, gear, .display = "row_pct")
#' tab(mtcars, cyl, .wt = mpg)
#' tab(mtcars, cyl, .cutoff = 2)
#'
#' @family data quality
#' @export
tab <- function(.data, ..., .wt = NULL,
                .sort = c("value_asc", "value_desc", "freq_desc", "freq_asc"),
                .cutoff = NULL,
                .na = c("include", "exclude", "only"),
                .display = c("count", "row_pct", "col_pct", "total_pct")) {

  if (!is.data.frame(.data)) {
    cli::cli_abort("{.arg .data} must be a data.frame or tibble.")
  }

  .sort <- match.arg(.sort)
  .na <- match.arg(.na)
  .display <- match.arg(.display)

  # Validate .cutoff
  if (!is.null(.cutoff)) {
    if (!is.numeric(.cutoff) || length(.cutoff) != 1L || is.na(.cutoff) ||
        .cutoff <= 0) {
      cli::cli_abort(
        "{.arg .cutoff} must be a positive number (integer >= 1 for top-N, or a proportion in (0, 1))."
      )
    }
  }

  # Capture variable names via NSE
  dots <- rlang::enquos(...)
  n_vars <- length(dots)

  if (n_vars == 0L) {
    cli::cli_abort("At least one variable must be supplied to {.fn tab}.")
  }
  if (n_vars > 2L) {
    cli::cli_abort("{.fn tab} supports at most 2 variables, not {n_vars}.")
  }

  var_names <- unname(vapply(dots, rlang::as_label, character(1)))

  # Validate columns exist
  missing_cols <- setdiff(var_names, names(.data))
  if (length(missing_cols) > 0L) {
    cli::cli_abort("Column{?s} not found in {.arg .data}: {.field {missing_cols}}")
  }

  # Capture weight
  wt_quo <- rlang::enquo(.wt)
  have_wt <- !rlang::quo_is_null(wt_quo)
  wt_name <- if (have_wt) rlang::as_label(wt_quo) else NULL

  if (have_wt && !wt_name %in% names(.data)) {
    cli::cli_abort("Weight column {.field {wt_name}} not found in {.arg .data}.")
  }

  # Extract vectors
  n_obs <- nrow(.data)
  var1 <- .data[[var_names[1L]]]
  var2 <- if (n_vars == 2L) .data[[var_names[2L]]] else NULL
  wt_vec <- if (have_wt) .data[[wt_name]] else NULL

  # Count NAs: number of rows where any tabulation variable is NA
  has_any_na <- is.na(var1)
  if (!is.null(var2)) has_any_na <- has_any_na | is.na(var2)
  n_missing <- sum(has_any_na)

  # Use the same retained rows for both margins, the cutoff and every cell.
  keep <- switch(.na, include = rep(TRUE, n_obs), exclude = !has_any_na,
                 only = has_any_na)
  if (have_wt) keep <- keep & !is.na(wt_vec)
  if (!all(keep)) {
    var1 <- var1[keep]
    if (!is.null(var2)) var2 <- var2[keep]
    if (have_wt) wt_vec <- wt_vec[keep]
  }

  if (n_vars == 1L) {
    .tab_oneway(var1, wt_vec, var_names[1L], n_obs, n_missing,
                .na, .sort, .cutoff, have_wt, wt_name)
  } else {
    .tab_twoway(var1, var2, wt_vec, var_names, n_obs, n_missing,
                .na, .sort, .cutoff, .display, have_wt, wt_name)
  }
}

# -- Internal helpers ---------------------------------------------------------

#' One-way tabulation
#' @noRd
.tab_oneway <- function(var, wt, var_name, n_obs, n_missing,
                         na_mode, sort, cutoff, weighted, wt_name) {
  # Weighted one-way tables omit unobserved factor levels.
  if (weighted && is.factor(var)) var <- droplevels(var)
  rows <- .tab_axis(var, wt, sort, cutoff)
  if (length(rows$freq) > 50L && is.null(cutoff)) {
    cli::cli_warn(
      c("{.field {var_name}} has {length(rows$freq)} unique values.",
        "i" = "Consider using {.arg .cutoff} to limit the display.")
    )
  }
  freq <- data.frame(Value = rows$labels, Freq = as.numeric(rows$freq),
                     stringsAsFactors = FALSE)

  # Compute percentages
  total <- sum(freq$Freq)
  if (nrow(freq) > 0L) {
    freq$Percent <- if (total > 0) round(100 * freq$Freq / total, 1) else rep(0, nrow(freq))
    freq$Cum_Percent <- pmin(cumsum(freq$Percent), 100.0)
  } else {
    freq$Percent <- numeric()
    freq$Cum_Percent <- numeric()
  }

  # Add total row
  total_row <- data.frame(
    Value = rows$total_label,
    Freq = total,
    Percent = 100.0,
    Cum_Percent = NA_real_,
    stringsAsFactors = FALSE
  )
  tbl <- rbind(freq, total_row)
  row.names(tbl) <- NULL

  out <- structure(
    list(
      type        = "oneway",
      var_name    = var_name,
      n_obs       = n_obs,
      n_missing   = n_missing,
      na_mode     = na_mode,
      sort        = sort,
      cutoff      = cutoff,
      n_other     = rows$n_other,
      weighted    = weighted,
      wt_name     = wt_name,
      table       = tbl
    ),
    class = c("tidyaudit_tab", "list")
  )
  if (!is.null(rows$map)) out$label_map <- list(rows = rows$map)
  out
}

#' Two-way crosstabulation
#' @noRd
.tab_twoway <- function(var1, var2, wt, var_names, n_obs, n_missing,
                         na_mode, sort, cutoff, display, weighted, wt_name) {
  rows <- .tab_axis(var1, wt, sort, cutoff, keep_missing = TRUE)
  cols <- .tab_axis(var2, wt, sort, header = var_names[1L])
  nr <- length(rows$labels)
  nc <- length(cols$labels)
  if ((nr > 50L || nc > 50L) && is.null(cutoff)) {
    cli::cli_warn(
      c("Variables have many unique values ({nr} x {nc}).",
        "i" = "Consider using {.arg .cutoff} to limit the display.")
    )
  }

  # Integer IDs include the missing buckets and any collapsed row category.
  # Linear indices follow R's column-major matrix layout.
  cell <- rows$id + (cols$id - 1) * nr
  ct_mat <- matrix(.tab_counts(cell, as.double(nr) * nc, wt), nr, nc,
                   dimnames = list(rows$labels, cols$labels))

  # Build output data.frame with totals
  row_totals <- rowSums(ct_mat)
  col_totals <- colSums(ct_mat)
  grand_total <- sum(ct_mat)

  # Format cells according to .display
  ct_display <- .format_crosstab(ct_mat, row_totals, col_totals,
                                  grand_total, display)

  # Assemble matrix data.frame
  mat_df <- data.frame(
    V1 = c(rows$labels, rows$total_label),
    stringsAsFactors = FALSE
  )
  names(mat_df)[1L] <- var_names[1L]

  for (j in seq_len(ncol(ct_display))) {
    col_total_cell <- .format_crosstab_total(col_totals[j])
    mat_df[[colnames(ct_display)[j]]] <- c(ct_display[, j], col_total_cell)
  }

  # Total column
  total_col <- c(
    vapply(seq_len(nrow(ct_mat)), function(i) {
      .format_crosstab_total(row_totals[i])
    }, character(1)),
    .format_number(grand_total)
  )
  mat_df[[cols$total_label]] <- total_col

  out <- structure(
    list(
      type        = "twoway",
      var1_name   = var_names[1L],
      var2_name   = var_names[2L],
      n_obs       = n_obs,
      n_missing   = n_missing,
      na_mode     = na_mode,
      sort        = sort,
      cutoff      = cutoff,
      n_other     = rows$n_other,
      weighted    = weighted,
      wt_name     = wt_name,
      display     = display,
      matrix      = mat_df,
      counts      = ct_mat,
      row_totals  = row_totals,
      col_totals  = col_totals,
      grand_total = grand_total
    ),
    class = c("tidyaudit_tab", "list")
  )
  if (!is.null(rows$map)) out$label_map$rows <- rows$map
  if (!is.null(cols$map)) out$label_map$columns <- cols$map
  out
}

# Count by integer ID, preserving empty bins for unused levels and empty cells.
.tab_counts <- function(id, size, wt) {
  if (is.null(wt)) return(tabulate(id, nbins = size))
  groups <- factor(id, levels = seq_len(size))
  as.numeric(tapply(wt, groups, sum, default = 0))
}

# Encode one axis before formatting. Literal values, missing observations and
# collapsed groups have separate IDs even when their printed labels coincide.
.tab_axis <- function(var, wt, sort, cutoff = NULL, keep_missing = FALSE,
                      header = NULL) {
  if (is.factor(var) && length(var)) {
    values <- levels(var)
    id <- as.integer(var)
  } else {
    values <- base::sort(unique(var), na.last = NA)
    id <- match(var, values)
  }

  # Keep exact values for the label map when formatting loses precision.
  original <- values
  values <- as.character(values)
  kind <- rep("value", length(values))
  if (anyNA(id)) {
    values <- c(values, NA_character_)
    kind <- c(kind, "missing")
    id[is.na(id)] <- length(values)
  }
  freq <- .tab_counts(id, length(values), wt)

  # Rank the original groups, then remap every observation in a collapsed
  # group, including ones paired with a missing value on the opposite axis.
  collapsed <- integer()
  if (!is.null(cutoff)) {
    eligible <- if (keep_missing) which(kind == "value") else seq_along(freq)
    ranked <- eligible[order(-freq[eligible])]
    if (cutoff >= 1) {
      n_keep <- min(as.integer(cutoff), length(ranked))
    } else {
      counts <- freq[ranked]
      n_keep <- which(cumsum(counts) / sum(counts) >= cutoff)[1L]
      if (is.na(n_keep)) n_keep <- length(ranked)
    }
    if (n_keep < length(ranked)) {
      collapsed <- ranked[-seq_len(n_keep)]
      values <- c(values, NA_character_)
      kind <- c(kind, "other")
      freq <- c(freq, sum(freq[collapsed]))
      id[id %in% collapsed] <- length(values)
    }
  }

  # Ordinary IDs already follow the original sort order, including numeric
  # order and factor levels. Generated buckets always follow the data.
  remaining <- setdiff(seq_along(freq), collapsed)
  ordinary <- remaining[kind[remaining] == "value"]
  ordered <- switch(sort,
    value_asc  = ordinary,
    value_desc = rev(ordinary),
    freq_desc  = ordinary[order(-freq[ordinary])],
    freq_asc   = ordinary[order(freq[ordinary])]
  )
  special <- remaining[kind[remaining] != "value"]
  if (keep_missing) special <- rev(special)  # two-way missing margin comes last
  ordered <- c(ordered, special)
  id <- match(id, ordered)
  values <- values[ordered]
  kind <- kind[ordered]

  # Preserve literal labels first. Reserve the row-variable name when forming
  # data.frame column names, and include the footer in the same repair pass.
  raw <- values
  raw[is.na(raw)] <- "<NA>"
  raw[kind == "other"] <- "(Other)"
  if (!is.null(header)) raw[raw == ""] <- "(empty)"
  labels <- make.unique(c(header, raw, "Total"))
  if (!is.null(header)) labels <- labels[-1L]
  total_label <- labels[length(labels)]
  map <- NULL
  if (!identical(labels, c(raw, "Total")) ||
      (!is.null(header) && any(values == "", na.rm = TRUE))) {
    # Generated buckets have IDs beyond the original levels and map to NA.
    map <- data.frame(label = labels, value = original[c(ordered, NA_integer_)],
                      kind = c(kind, "total"), stringsAsFactors = FALSE)
  }

  list(id = id, freq = freq[ordered], labels = labels[seq_along(values)],
       total_label = total_label, map = map, n_other = length(collapsed))
}

#' Format crosstab cells according to display mode
#' @noRd
.format_crosstab <- function(ct_mat, row_totals, col_totals,
                              grand_total, display) {
  out <- matrix("", nrow = nrow(ct_mat), ncol = ncol(ct_mat))
  rownames(out) <- rownames(ct_mat)
  colnames(out) <- colnames(ct_mat)

  for (i in seq_len(nrow(ct_mat))) {
    for (j in seq_len(ncol(ct_mat))) {
      val <- ct_mat[i, j]
      out[i, j] <- switch(display,
        "count"     = .format_number(val),
        "row_pct"   = .format_pct_val(val, row_totals[i]),
        "col_pct"   = .format_pct_val(val, col_totals[j]),
        "total_pct" = .format_pct_val(val, grand_total)
      )
    }
  }
  out
}

#' Format a total cell in crosstab (always shows count regardless of display)
#' @noRd
.format_crosstab_total <- function(value) {
  .format_number(value)
}

#' Format a number for display
#' @noRd
.format_number <- function(x) {
  format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
}

#' Format a percentage value
#' @noRd
.format_pct_val <- function(num, denom) {
  if (denom == 0) return("0.0%")
  sprintf("%.1f%%", 100 * num / denom)
}

# -- Print method -------------------------------------------------------------

#' @rdname tab
#' @param x A `tidyaudit_tab` object.
#' @param ... Additional arguments (currently unused).
#' @export
print.tidyaudit_tab <- function(x, ...) {
  if (x$type == "oneway") {
    .print_tab_oneway(x)
  } else {
    .print_tab_twoway(x)
  }

  # Identify generated categories when literal input values claim their labels.
  for (axis in names(x$label_map)) {
    map <- x$label_map[[axis]]
    missing_label <- map$label[map$kind == "missing"]
    if (length(missing_label) && missing_label != "<NA>") {
      cli::cli_text("  {missing_label} marks missing values in the {axis}.")
    }
    total_label <- map$label[map$kind == "total"]
    if (total_label != "Total") {
      cli::cli_text("  {total_label} marks the total in the {axis}.")
    }
  }
  if (x$n_other > 0L) {
    map <- x$label_map$rows
    other <- if (is.null(map)) "(Other)" else map$label[map$kind == "other"]
    cli::cli_text("")
    cli::cli_text(
      "  {.emph {other} collapses {x$n_other} value{?s} below cutoff}"
    )
  }
  invisible(x)
}

#' Print one-way tabulation
#' @noRd
.print_tab_oneway <- function(x) {
  header <- if (x$weighted) {
    glue::glue("Tabulation: {x$var_name} (weighted by {x$wt_name})")
  } else {
    glue::glue("Tabulation: {x$var_name}")
  }
  cli::cli_h1(header)

  # Observation line
  na_note <- switch(x$na_mode,
    "include" = if (x$n_missing > 0L) {
      glue::glue(" ({format(x$n_missing, big.mark = ',')} missing \u2014 included as category)")
    } else {
      ""
    },
    "exclude" = if (x$n_missing > 0L) {
      glue::glue(" ({format(x$n_missing, big.mark = ',')} missing \u2014 excluded)")
    } else {
      ""
    },
    "only" = " (showing only missing rows)"
  )
  cli::cli_text("{format(x$n_obs, big.mark = ',')} observations{na_note}")
  cli::cli_text("")

  # Build display table (without the Total row for .cli_table, add separator)
  tbl <- x$table
  n_data <- nrow(tbl) - 1L  # exclude Total row

  if (n_data == 0L) {
    cli::cli_alert_info("No values to tabulate.")
    return(invisible(NULL))
  }

  data_rows <- tbl[seq_len(n_data), , drop = FALSE]
  total_row <- tbl[nrow(tbl), , drop = FALSE]

  # Format for display
  display_tbl <- data.frame(
    Value   = c(data_rows$Value, total_row$Value),
    Freq    = c(
      .format_number(data_rows$Freq),
      .format_number(total_row$Freq)
    ),
    Percent = c(
      sprintf("%.1f%%", data_rows$Percent),
      sprintf("%.1f%%", total_row$Percent)
    ),
    Cum.    = c(
      sprintf("%.1f%%", data_rows$Cum_Percent),
      ""
    ),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  .cli_table_with_footer(display_tbl, n_data,
                          right_align = c("Freq", "Percent", "Cum."))
}

#' Print two-way crosstabulation
#' @noRd
.print_tab_twoway <- function(x) {
  header <- if (x$weighted) {
    glue::glue("Crosstabulation: {x$var1_name} \u00d7 {x$var2_name} (weighted by {x$wt_name})")
  } else {
    glue::glue("Crosstabulation: {x$var1_name} \u00d7 {x$var2_name}")
  }
  cli::cli_h1(header)

  display_label <- switch(x$display,
    "count"     = "count",
    "row_pct"   = "row %",
    "col_pct"   = "column %",
    "total_pct" = "total %"
  )

  na_note <- switch(x$na_mode,
    "include" = if (x$n_missing > 0L) {
      glue::glue(" ({format(x$n_missing, big.mark = ',')} missing \u2014 included)")
    } else {
      ""
    },
    "exclude" = if (x$n_missing > 0L) {
      glue::glue(" ({format(x$n_missing, big.mark = ',')} missing \u2014 excluded)")
    } else {
      ""
    },
    "only" = " (showing only missing rows)"
  )

  cli::cli_text(
    "{format(x$n_obs, big.mark = ',')} observations{na_note} | Cell contents: {display_label}"
  )
  cli::cli_text("")

  mat <- x$matrix
  n_data <- nrow(mat) - 1L  # exclude Total row

  if (n_data == 0L) {
    cli::cli_alert_info("No values to tabulate.")
    return(invisible(NULL))
  }

  # All columns except the first (var1 name) are numeric-display
  right_cols <- names(mat)[-1L]
  .cli_table_with_footer(mat, n_data, right_align = right_cols)
}

#' Render a table with a separator before the last (Total) row
#'
#' @param tbl data.frame to display (last row is the footer/Total row).
#' @param n_data Number of data rows (everything except Total).
#' @param right_align Character vector of column names to right-align.
#' @noRd
.cli_table_with_footer <- function(tbl, n_data, right_align = character()) {
  nms <- names(tbl)

  # All values as character
  for (j in seq_along(tbl)) {
    tbl[[j]] <- as.character(tbl[[j]])
  }

  # Column widths. Seed with 0L so an all-NA column doesn't trip
  # `max(numeric(0), na.rm = TRUE)` returning -Inf with a warning.
  col_widths <- vapply(nms, function(nm) {
    data_width <- if (nrow(tbl) > 0L) max(c(0L, nchar(tbl[[nm]])), na.rm = TRUE) else 0L
    max(nchar(nm), data_width)
  }, integer(1))

  pad <- "  "
  gap <- "  "

  format_row <- function(values) {
    cells <- vapply(seq_along(nms), function(j) {
      w <- col_widths[j]
      if (nms[j] %in% right_align) {
        formatC(values[j], width = w)
      } else {
        formatC(values[j], width = w, flag = "-")
      }
    }, character(1))
    paste0(pad, paste(cells, collapse = gap))
  }

  header_line <- format_row(nms)
  sep_cells <- vapply(seq_along(nms), function(j) {
    strrep("\u2500", col_widths[j])
  }, character(1))
  sep_line <- paste0(pad, paste(sep_cells, collapse = gap))

  data_lines <- vapply(seq_len(n_data), function(i) {
    format_row(as.character(tbl[i, ]))
  }, character(1))

  total_line <- format_row(as.character(tbl[nrow(tbl), ]))

  all_lines <- c(header_line, sep_line, data_lines, sep_line, total_line)
  cli::cli_verbatim(paste(all_lines, collapse = "\n"))
}

# -- as.data.frame method ----------------------------------------------------

#' @rdname tab
#' @param row.names Passed to [as.data.frame()]. Default `NULL`.
#' @param optional Passed to [as.data.frame()]. Default `FALSE`.
#' @export
as.data.frame.tidyaudit_tab <- function(x, row.names = NULL,
                                         optional = FALSE, ...) {
  if (x$type == "oneway") {
    # Return data rows only (no Total row)
    tbl <- x$table
    tbl[-nrow(tbl), , drop = FALSE]
  } else {
    # Return numeric counts matrix (not the formatted display strings)
    ct <- x$counts
    df <- data.frame(
      V1 = as.character(rownames(ct)),
      stringsAsFactors = FALSE
    )
    names(df)[1L] <- x$var1_name
    for (j in seq_len(ncol(ct))) {
      df[[colnames(ct)[j]]] <- ct[, j]
    }
    row.names(df) <- NULL
    df
  }
}
