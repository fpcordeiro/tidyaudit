# ── Helpers: serialisation ──────────────────────────────────────────────────

#' @noRd
.fmt_posixct <- function(x) {
  if (is.null(x) || (length(x) == 1L && is.na(x))) return(NA_character_)
  format(x, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

#' @noRd
.parse_posixct <- function(x) {
  if (is.null(x) || (length(x) == 1L && is.na(x))) {
    return(as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC"))
  }
  as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

#' Convert a data.frame to a list of named rows
#' @noRd
.df_to_rows <- function(df) {
  if (is.null(df)) return(NULL)
  lapply(seq_len(nrow(df)), function(i) as.list(df[i, , drop = FALSE]))
}

#' Reconstruct a data.frame from a list of named rows
#'
#' @param rows   List of named lists (one per row). NULL or length-0 returns NULL.
#' @param cols   Character vector of expected column names.
#' @param int_cols Character vector of columns to coerce to integer.
#' @param dbl_cols Character vector of columns to coerce to double.
#' @noRd
.rows_to_df <- function(rows, cols, int_cols = character(), dbl_cols = character()) {
  if (is.null(rows) || length(rows) == 0L) return(NULL)
  out <- data.frame(
    lapply(cols, function(col) {
      if (col %in% dbl_cols) {
        return(vapply(rows, function(r) .read_number(r[[col]]), numeric(1)))
      }
      vals <- lapply(rows, function(r) {
        v <- r[[col]]
        if (is.null(v)) NA else v
      })
      vals <- unlist(vals, use.names = FALSE)
      if (col %in% int_cols) as.integer(vals) else vals
    }),
    stringsAsFactors = FALSE
  )
  names(out) <- cols
  out
}

#' @noRd
.changes_to_list <- function(ch) {
  if (is.null(ch)) return(NULL)
  ch$type_changes <- .df_to_rows(ch$type_changes)
  ch
}

#' @noRd
.list_to_changes <- function(ch) {
  if (is.null(ch)) return(NULL)
  # Coerce integer fields that jsonlite inflates to double
  ch$row_delta <- .read_count(ch$row_delta)
  ch$col_delta <- .read_count(ch$col_delta)
  ch$na_delta  <- .read_count(ch$na_delta)
  # Coerce empty lists back to character(0)
  ch$cols_added   <- unlist(ch$cols_added)   %||% character(0)
  ch$cols_removed <- unlist(ch$cols_removed) %||% character(0)
  # Reconstruct type_changes as data.frame
  if (!is.null(ch$type_changes) && is.list(ch$type_changes) &&
      !is.data.frame(ch$type_changes)) {
    ch$type_changes <- .rows_to_df(
      ch$type_changes,
      cols = c("column", "from", "to")
    )
  }
  ch
}


# ── Helpers: RDS form ────────────────────────────────────────────────────────

#' @noRd
.trail_to_rds_form <- function(.trail) {
  list(
    name      = .trail$name,
    created_at = .trail$created_at,
    labels    = .trail$labels,
    snapshots = lapply(.trail$snapshots, unclass)
  )
}

#' @noRd
.rds_form_to_trail <- function(lst) {
  trail <- audit_trail(lst$name)
  trail$created_at <- lst$created_at
  trail$labels     <- lst$labels
  trail$snapshots  <- lapply(lst$snapshots, function(snap) {
    structure(snap, class = c("audit_snap", "list"))
  })
  trail
}


# ── Helpers: JSON form ────────────────────────────────────────────────────────

#' @noRd
.detect_format <- function(file) {
  ext <- tolower(tools::file_ext(file))
  if (ext == "rds")  return("rds")
  if (ext == "json") return("json")
  cli::cli_abort(
    "Cannot infer file format from extension {.val {ext}}. Supply {.arg format} explicitly."
  )
}

#' @noRd
.list_to_trail <- function(lst) {
  trail <- audit_trail(lst$name)
  trail$created_at <- .parse_posixct(lst$created_at)

  # JSON object keys may have been repaired, especially an empty label.
  trail$labels <- vapply(lst$snapshots, `[[`, character(1L), "label", USE.NAMES = FALSE)

  trail$snapshots <- lapply(seq_along(lst$snapshots), function(i) {
    s <- lst$snapshots[[i]]

    schema <- .rows_to_df(
      s$schema,
      cols     = c("column", "type", "n_na"),
      int_cols = "n_na"
    ) %||% data.frame(column = character(), type = character(),
                      n_na = integer(), stringsAsFactors = FALSE)

    numeric_summary <- .rows_to_df(
      s$numeric_summary,
      cols     = c("column", "min", "q25", "median", "mean", "q75", "max"),
      dbl_cols = c("min", "q25", "median", "mean", "q75", "max")
    )

    snap <- list(
      label           = s$label,
      index           = as.integer(s$index),
      timestamp       = .parse_posixct(s$timestamp),
      type            = s$type,
      nrow            = .read_count(s$nrow),
      ncol            = .read_count(s$ncol),
      all_columns     = unlist(s$all_columns) %||% character(0),
      schema          = schema,
      total_nas       = .read_count(s$total_nas),
      numeric_summary = numeric_summary,
      diagnostics     = .read_diagnostics(s$diagnostics),
      pipeline        = unlist(s$pipeline),
      changes         = .list_to_changes(s$changes),
      custom          = if (!is.null(s$custom)) lapply(s$custom, .read_custom),
      controls        = .read_controls(s$controls)
    )
    structure(snap, class = c("audit_snap", "list"))
  })

  trail
}


# ── Exported: trail_to_list ──────────────────────────────────────────────────

#' Convert an Audit Trail to a Plain List
#'
#' @description
#' Deprecated since tidyaudit 0.3.0. Please use [audit_pipeline()] instead.
#'
#' Turns a trail into a list that can be written as JSON. Times become text and
#' data frames become lists of rows.
#'
#' @param .trail An audit trail made by [audit_trail()].
#'
#' @returns A list with `name`, `created_at`, `n_snapshots` and `snapshots`.
#'
#' @examples
#' trail <- audit_trail("example")
#' mtcars |> audit_tap(trail, "raw")
#' str(trail_to_list(trail), max.level = 2)
#'
#' @family audit export
#' @export
trail_to_list <- function(.trail) {
  .deprecate_trail()
  if (!inherits(.trail, "audit_trail")) {
    cli::cli_abort("{.arg .trail} must be an {.cls audit_trail} object.")
  }

  snap_list <- lapply(.trail$snapshots, function(snap) {
    list(
      label           = snap$label,
      index           = snap$index,
      timestamp       = .fmt_posixct(snap$timestamp),
      type            = snap$type,
      nrow            = snap$nrow,
      ncol            = snap$ncol,
      all_columns     = snap$all_columns,
      total_nas       = snap$total_nas,
      schema          = .df_to_rows(snap$schema),
      numeric_summary = .df_to_rows(snap$numeric_summary),
      diagnostics     = snap$diagnostics,
      pipeline        = snap$pipeline,
      changes         = .changes_to_list(snap$changes),
      custom          = if (!is.null(snap$custom)) lapply(snap$custom, .custom_to_list),
      controls        = snap$controls
    )
  })

  if (length(snap_list) > 0L) {
    names(snap_list) <- .trail$labels
  }

  list(
    name        = .trail$name,
    created_at  = .fmt_posixct(.trail$created_at),
    n_snapshots = length(.trail$snapshots),
    snapshots   = snap_list
  )
}


# ── Exported: trail_to_df ─────────────────────────────────────────────────────

#' Convert an Audit Trail to a Data Frame
#'
#' @description
#' Deprecated since tidyaudit 0.3.0. Please use [audit_pipeline()] instead.
#'
#' Turns a trail into a data frame with one row for each snapshot. Details such
#' as the schema are list columns.
#'
#' @param .trail An audit trail made by [audit_trail()].
#'
#' @returns A data frame. Its attributes `trail_name` and `created_at` hold the
#'   name of the trail and the time it was made.
#'
#' @examples
#' trail <- audit_trail("example")
#' mtcars |> audit_tap(trail, "raw")
#' trail_to_df(trail)[c("label", "type", "nrow", "ncol", "total_nas")]
#'
#' @family audit export
#' @export
trail_to_df <- function(.trail) {
  .deprecate_trail()
  if (!inherits(.trail, "audit_trail")) {
    cli::cli_abort("{.arg .trail} must be an {.cls audit_trail} object.")
  }

  n <- length(.trail$snapshots)

  if (n == 0L) {
    result <- data.frame(
      index           = integer(),
      label           = character(),
      type            = character(),
      timestamp       = as.POSIXct(character()),
      nrow            = integer(),
      ncol            = integer(),
      total_nas       = integer(),
      all_columns     = I(list()),
      schema          = I(list()),
      numeric_summary = I(list()),
      changes         = I(list()),
      diagnostics     = I(list()),
      custom          = I(list()),
      pipeline        = I(list()),
      controls        = I(list()),
      stringsAsFactors = FALSE
    )
  } else {
    ts_vec <- do.call(c, lapply(.trail$snapshots, `[[`, "timestamp"))

    result <- data.frame(
      index           = vapply(.trail$snapshots, `[[`, integer(1L), "index"),
      label           = vapply(.trail$snapshots, `[[`, character(1L), "label"),
      type            = vapply(.trail$snapshots, `[[`, character(1L), "type"),
      timestamp       = ts_vec,
      nrow            = vapply(.trail$snapshots, `[[`, integer(1L), "nrow"),
      ncol            = vapply(.trail$snapshots, `[[`, integer(1L), "ncol"),
      total_nas       = vapply(.trail$snapshots, `[[`, integer(1L), "total_nas"),
      all_columns     = I(lapply(.trail$snapshots, `[[`, "all_columns")),
      schema          = I(lapply(.trail$snapshots, `[[`, "schema")),
      numeric_summary = I(lapply(.trail$snapshots, `[[`, "numeric_summary")),
      changes         = I(lapply(.trail$snapshots, `[[`, "changes")),
      diagnostics     = I(lapply(.trail$snapshots, `[[`, "diagnostics")),
      custom          = I(lapply(.trail$snapshots, `[[`, "custom")),
      pipeline        = I(lapply(.trail$snapshots, `[[`, "pipeline")),
      controls        = I(lapply(.trail$snapshots, `[[`, "controls")),
      stringsAsFactors = FALSE
    )
  }

  attr(result, "trail_name") <- .trail$name
  attr(result, "created_at") <- .trail$created_at
  result
}


# ── Exported: write_trail ─────────────────────────────────────────────────────

#' Write an Audit Trail to a File
#'
#' @description
#' Deprecated since tidyaudit 0.3.0. Please use [audit_pipeline()] instead.
#'
#' Saves a trail for [read_trail()]. RDS keeps everything. JSON can be read by
#' other tools, but results of `.fns` may lose their R classes.
#'
#' @param .trail An audit trail made by [audit_trail()].
#' @param file Path of the file to write.
#' @param format `"rds"` or `"json"`. JSON needs the jsonlite package.
#'
#' @returns `.trail`, invisibly.
#'
#' @examples
#' trail <- audit_trail("example")
#' mtcars |> audit_tap(trail, "raw")
#' file <- tempfile(fileext = ".rds")
#' write_trail(trail, file)
#' read_trail(file)
#'
#' @family audit export
#' @export
write_trail <- function(.trail, file, format = c("rds", "json")) {
  .deprecate_trail()
  format <- match.arg(format)

  if (!inherits(.trail, "audit_trail")) {
    cli::cli_abort("{.arg .trail} must be an {.cls audit_trail} object.")
  }
  if (!is.character(file) || length(file) != 1L || is.na(file)) {
    cli::cli_abort("{.arg file} must be a single non-missing character string.")
  }

  if (format == "rds") {
    saveRDS(.trail_to_rds_form(.trail), file = file)
  } else {
    pkg <- "jsonlite"
    if (!requireNamespace(pkg, quietly = TRUE)) {
      cli::cli_abort(
        c(
          "Package {.pkg {pkg}} is required for JSON export.",
          "i" = "Install it with {.code install.packages(\"{pkg}\")}."
        )
      )
    }
    writeLines(.trail_json(.trail, pretty = TRUE), con = file, useBytes = TRUE)
  }

  invisible(.trail)
}


# ── Exported: read_trail ─────────────────────────────────────────────────────

#' Read an Audit Trail from a File
#'
#' @description
#' Deprecated since tidyaudit 0.3.0. Please use [audit_pipeline()] instead.
#'
#' Reads a trail that [write_trail()] saved, also with an earlier version of
#' tidyaudit.
#'
#' @param file Path of the file.
#' @param format `"rds"` or `"json"`. By default, the extension of the file
#'   decides.
#'
#' @returns An `audit_trail` object.
#'
#' @examples
#' trail <- audit_trail("example")
#' mtcars |> audit_tap(trail, "raw")
#' file <- tempfile(fileext = ".rds")
#' write_trail(trail, file)
#' read_trail(file)
#'
#' @family audit export
#' @export
read_trail <- function(file, format = NULL) {
  .deprecate_trail()
  if (!is.character(file) || length(file) != 1L || is.na(file)) {
    cli::cli_abort("{.arg file} must be a single non-missing character string.")
  }
  if (!file.exists(file)) {
    cli::cli_abort("File not found: {.path {file}}")
  }

  if (is.null(format)) {
    format <- .detect_format(file)
  } else {
    format <- match.arg(format, c("rds", "json"))
  }

  if (format == "rds") {
    lst <- readRDS(file)
    .rds_form_to_trail(lst)
  } else {
    pkg <- "jsonlite"
    if (!requireNamespace(pkg, quietly = TRUE)) {
      cli::cli_abort(
        c(
          "Package {.pkg {pkg}} is required for JSON import.",
          "i" = "Install it with {.code install.packages(\"{pkg}\")}."
        )
      )
    }
    lst <- jsonlite::fromJSON(file, simplifyVector = FALSE)
    .list_to_trail(lst)
  }
}


# ── Exported: audit_export ──────────────────────────────────────────────────

#' Export an Audit as an HTML File
#'
#' @description
#' Writes the report of a pipeline audit: one HTML file that opens in any
#' browser, also without an internet connection. [audit_pipeline()] and
#' [audit_on()] write it themselves when they are given a `report`. Needs the
#' jsonlite package.
#'
#' Exporting an audit trail is deprecated since tidyaudit 0.3.0. It still writes
#' the snapshots as a diagram.
#'
#' @param .trail The audit returned by [audit_pipeline()], [audit_off()] or
#'   [audit_last()], or an audit trail made by [audit_trail()].
#' @param file Path of the HTML file. By default, a temporary file that opens in
#'   the browser. A file that already exists is replaced only if it is empty or
#'   an earlier report. The diagram of a trail replaces any file.
#'
#' @returns The path of the file, invisibly.
#'
#' @examplesIf requireNamespace("jsonlite", quietly = TRUE)
#' audit <- audit_pipeline({
#'   cars <- dplyr::filter(mtcars, mpg > 20)
#' }, quiet = TRUE, open = FALSE)
#' audit_export(audit, tempfile(fileext = ".html"))
#'
#' @seealso [audit_pipeline()]
#' @export
audit_export <- function(.trail, file = NULL) {
  # A pipeline audit has its own report; see audit_pipeline().
  if (inherits(.trail, "pipeline_audit")) {
    return(invisible(.pl_export(.trail, file, open = is.null(file))))
  }
  if (!inherits(.trail, "audit_trail")) {
    cli::cli_abort("{.arg .trail} must be a {.cls pipeline_audit} or an {.cls audit_trail} object.")
  }
  .deprecate_trail()

  pkg <- "jsonlite"
  if (!requireNamespace(pkg, quietly = TRUE)) {
    cli::cli_abort(
      c(
        "Package {.pkg {pkg}} is required for HTML export.",
        "i" = "Install it with {.code install.packages(\"{pkg}\")}."
      )
    )
  }

  if (!is.null(file)) {
    if (!is.character(file) || length(file) != 1L || is.na(file)) {
      cli::cli_abort("{.arg file} must be a single non-missing character string.")
    }
  }

  # Serialise trail to JSON
  json_txt <- .trail_json(.trail)

  # Labels may contain a closing script tag in any letter case.
  json_txt <- gsub("<", "\\u003c", json_txt, fixed = TRUE)

  # Read template
  template_path <- system.file("templates", "audit_trail.html",
                               package = "tidyaudit")
  if (template_path == "") {
    cli::cli_abort("HTML template not found. Is the package installed correctly?")
  }
  template <- paste(readLines(template_path, warn = FALSE), collapse = "\n")

  # Inject JSON into template
  html <- sub("/*__TRAIL_DATA__*/null", json_txt, template, fixed = TRUE)

  # Write output
  if (is.null(file)) {
    file <- tempfile(fileext = ".html")
    writeLines(html, con = file)
    if (interactive()) utils::browseURL(file)
  } else {
    writeLines(html, con = file)
  }

  invisible(file)
}
