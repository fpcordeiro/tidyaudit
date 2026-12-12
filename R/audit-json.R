# JSON and the embedded HTML data share one schema. Keep trail_to_list()
# useful to R callers by applying JSON-specific boxing only at write time.
.trail_json <- function(trail, pretty = FALSE) {
  payload <- trail_to_list(trail)
  payload$snapshots <- lapply(payload$snapshots, function(s) {
    for (key in c("all_columns", "pipeline", "parent_snapshot_ids")) {
      if (!is.null(s[[key]])) s[[key]] <- I(s[[key]])
    }
    if (!is.null(s$changes)) {
      s$changes$cols_added <- I(s$changes$cols_added)
      s$changes$cols_removed <- I(s$changes$cols_removed)
    }
    if (!is.null(s$controls)) {
      for (key in c("cols_include", "cols_exclude")) {
        if (!is.null(s$controls[[key]])) s$controls[[key]] <- I(s$controls[[key]])
      }
    }
    s
  })
  as.character(jsonlite::toJSON(.encode_nonfinite(payload), auto_unbox = TRUE,
                                digits = I(17), pretty = pretty,
                                null = "null", na = "null"))
}

# Built-in numeric fields are scalar leaves of plain lists. jsonlite's
# na = "null" would otherwise turn all three special values into missing data.
.encode_nonfinite <- function(x) {
  if (is.list(x) && !is.object(x)) return(lapply(x, .encode_nonfinite))
  if (is.double(x) && length(x) == 1L && (is.nan(x) || is.infinite(x))) {
    return(as.character(x))
  }
  x
}

# Old files used "NA" even in numeric fields. Never apply this conversion
# to arbitrary strings such as column names or literal category labels.
.read_number <- function(x) {
  if (is.null(x) || identical(x, "NA")) return(NA_real_)
  as.double(x)
}

.read_count <- function(x) as.integer(.read_number(x))

.read_controls <- function(x) {
  for (key in c("cols_include", "cols_exclude")) {
    if (!is.null(x[[key]])) x[[key]] <- unlist(x[[key]]) %||% character()
  }
  x
}

.read_diagnostics <- function(x) {
  if (is.null(x)) return(NULL)
  for (key in intersect(names(x), c("n_only_x", "n_only_y", "n_total",
                                    "n_dropped", "n_na_in_filter"))) {
    x[[key]] <- .read_count(x[[key]])
  }
  if (!is.null(x$match_rate)) x$match_rate <- lapply(x$match_rate, .read_number)
  if (!is.null(x$pct_dropped)) x$pct_dropped <- .read_number(x$pct_dropped)
  if (!is.null(x$stat_col)) {
    x$stat_total <- .read_number(x$stat_total)
    x$stat_dropped <- .read_number(x$stat_dropped)
  }
  for (side in c("x", "y")) {
    group <- x[["stat"]][[side]]
    if (is.null(group)) next
    for (key in c("total", "matched", "only", "rate")) {
      group[[key]] <- .read_number(group[[key]])
    }
    group$n_na <- .read_count(group$n_na)
    x$stat[[side]] <- group
  }
  x
}

# Never ask jsonlite to guess the representation of an S3 table. Store
# numeric cells in row-major order with explicit axes, including 1x1 and
# empty tables, and keep the formatted display for non-R readers.
.custom_to_list <- function(x) {
  if (!inherits(x, "tidyaudit_tab")) return(x)
  x <- unclass(x)
  x$tidyaudit_tab <- 1L
  if (x$type == "oneway") {
    x$table <- .df_to_rows(x$table)
  } else {
    counts <- x$counts
    x$matrix <- .df_to_rows(x$matrix)
    x$row_labels <- as.list(rownames(counts) %||% character())
    x$column_labels <- as.list(colnames(counts) %||% character())
    x$counts <- lapply(seq_len(nrow(counts)), function(i) {
      as.list(unname(as.numeric(counts[i, ])))
    })
    x$row_totals <- as.list(unname(as.numeric(x$row_totals)))
    x$col_totals <- as.list(unname(as.numeric(x$col_totals)))
  }
  for (axis in names(x$label_map)) {
    map <- x$label_map[[axis]]
    # Distinct instants can share a local clock label, e.g. at the end of DST.
    if (inherits(map$value, c("POSIXct", "Date"))) {
      x$label_types[[axis]] <- list(type = class(map$value)[1L],
                                    tz = attr(map$value, "tzone"))
      map$value <- as.double(map$value)
    }
    x$label_map[[axis]] <- .df_to_rows(map)
  }
  x
}

.read_custom <- function(x) {
  if (!is.list(x)) return(x)
  # Recognize the complete older tab() structure as well as the tagged form.
  legacy <- all(c("type", "n_obs", "n_missing", "na_mode", "weighted",
                  "n_other", "sort") %in% names(x))
  if (!identical(x[["tidyaudit_tab"]], 1L) && !legacy) return(x)

  if (identical(x$type, "oneway") && length(x$table)) {
    x$table <- .rows_to_df(x$table, c("Value", "Freq", "Percent", "Cum_Percent"),
                           dbl_cols = c("Freq", "Percent", "Cum_Percent"))
  } else if (identical(x$type, "twoway") && length(x$matrix) && !is.null(x$counts)) {
    x$matrix <- .rows_to_df(x$matrix, names(x$matrix[[1L]]))
    # Older files stored the labels only in the formatted table.
    rows <- unlist(x$row_labels) %||% x$matrix[[1L]][-nrow(x$matrix)]
    cols <- unlist(x$column_labels) %||% names(x$matrix)[-c(1L, ncol(x$matrix))]
    values <- unlist(lapply(x$counts, function(row) {
      vapply(row, .read_number, numeric(1))
    }), use.names = FALSE) %||% numeric()
    if (length(values) != length(rows) * length(cols)) {
      cli::cli_abort("Tabulation counts do not match the stored labels.")
    }
    if (!isTRUE(x$weighted)) values <- as.integer(values)
    x$counts <- matrix(values, length(rows), length(cols), byrow = TRUE,
                       dimnames = list(rows, cols))
    x$row_totals <- rowSums(x$counts)
    x$col_totals <- colSums(x$counts)
    x$grand_total <- sum(x$counts)
    x$row_labels <- x$column_labels <- NULL
  } else {
    return(x)
  }
  for (axis in names(x$label_map)) {
    info <- x$label_types[[axis]]
    map <- .rows_to_df(x$label_map[[axis]], c("label", "value", "kind"),
                       dbl_cols = if (!is.null(info)) "value")
    if (identical(info$type, "POSIXct")) {
      map$value <- .POSIXct(map$value, tz = info$tz)
    } else if (identical(info$type, "Date")) {
      map$value <- .Date(map$value)
    }
    x$label_map[[axis]] <- map
  }
  x$label_types <- NULL
  x$tidyaudit_tab <- NULL
  structure(x, class = c("tidyaudit_tab", "list"))
}
