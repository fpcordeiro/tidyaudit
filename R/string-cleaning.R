#' Diagnose String Column Quality
#'
#' Audits a character vector for common data quality issues including missing
#' values, empty strings, whitespace problems, non-ASCII characters, and case
#' inconsistencies. Requires the stringi package (in Suggests).
#' Case comparisons use [stringi::stri_trans_tolower()] with stringi's
#' current locale. Whitespace is retained when comparing nonblank strings.
#'
#' @param x Character vector to diagnose.
#' @param name Optional name for the variable (used in output). If `NULL`,
#'   captures the variable name from the call.
#'
#' @returns An S3 object of class `diagnose_strings` containing:
#' \describe{
#'   \item{name}{Name of the variable}
#'   \item{n_total}{Total number of elements}
#'   \item{n_na}{Count of NA values}
#'   \item{n_empty}{Count of empty strings}
#'   \item{n_whitespace_only}{Count of whitespace-only strings}
#'   \item{n_leading_ws}{Count of strings with leading whitespace}
#'   \item{n_trailing_ws}{Count of strings with trailing whitespace}
#'   \item{n_non_ascii}{Count of strings with non-ASCII characters}
#'   \item{n_case_variants}{Number of unique values with case variants}
#'   \item{n_case_variant_groups}{Number of groups of case-insensitive duplicates}
#'   \item{case_variant_examples}{Data.frame with examples of case variants}
#' }
#'
#' @examplesIf requireNamespace("stringi", quietly = TRUE)
#' firms <- c("Apple", "APPLE", "apple", "  Microsoft ", "Google", NA, "")
#' diagnose_strings(firms)
#'
#' @family data quality
#' @export
diagnose_strings <- function(x, name = NULL) {
  rlang::check_installed("stringi", reason = "for string diagnostics")

  if (is.null(name)) {
    name <- deparse1(substitute(x))
  }

  x <- as.character(x)
  n_total <- length(x)
  n_na <- sum(is.na(x))

  non_na <- x[!is.na(x)]

  n_empty <- sum(non_na == "")
  whitespace_only <- stringi::stri_detect_regex(non_na, "^\\s+$")
  n_whitespace_only <- sum(whitespace_only)

  # Leading/trailing whitespace (excluding empty and whitespace-only)
  content_strings <- non_na[non_na != "" & !whitespace_only]
  n_leading_ws <- sum(stringi::stri_detect_regex(content_strings, "^\\s"))
  n_trailing_ws <- sum(stringi::stri_detect_regex(content_strings, "\\s$"))

  n_non_ascii <- sum(stringi::stri_detect_regex(non_na, "[^\\x00-\\x7F]"))

  # Keep group labels in a column so they never become argument names.
  originals <- unique(content_strings)
  groups <- split(originals, stringi::stri_trans_tolower(originals))
  groups <- groups[lengths(groups) > 1L]
  case_variant_examples <- data.frame(
    lower = names(groups),
    n_variants = unname(lengths(groups)),
    examples = vapply(groups, function(values) {
      paste(utils::head(values, 3L), collapse = ", ")
    }, character(1L), USE.NAMES = FALSE),
    stringsAsFactors = FALSE
  )

  out <- list(
    name = name,
    n_total = n_total,
    n_na = n_na,
    n_empty = n_empty,
    n_whitespace_only = n_whitespace_only,
    n_leading_ws = n_leading_ws,
    n_trailing_ws = n_trailing_ws,
    n_non_ascii = n_non_ascii,
    n_case_variants = sum(case_variant_examples$n_variants),
    n_case_variant_groups = nrow(case_variant_examples),
    case_variant_examples = case_variant_examples
  )
  structure(out, class = c("diagnose_strings", "list"))
}

#' @rdname diagnose_strings
#' @param ... Additional arguments (currently unused).
#' @export
print.diagnose_strings <- function(x, ...) {
  fmt_int <- function(z) format(z, big.mark = ",", scientific = FALSE, trim = TRUE)
  fmt_pct <- function(n, total) {
    if (total == 0L) return("0.0%")
    sprintf("%.1f%%", 100 * n / total)
  }

  cli::cli_h1("String Column Diagnosis: {x$name}")
  cli::cli_text("Total elements: {fmt_int(x$n_total)}")
  cli::cli_text("")

  cli::cli_text("{.strong Missing & Empty:}")
  cli::cli_bullets(c(
    "*" = "NA values: {fmt_int(x$n_na)} ({fmt_pct(x$n_na, x$n_total)})",
    "*" = "Empty strings: {fmt_int(x$n_empty)} ({fmt_pct(x$n_empty, x$n_total)})",
    "*" = "Whitespace-only: {fmt_int(x$n_whitespace_only)} ({fmt_pct(x$n_whitespace_only, x$n_total)})"
  ))

  cli::cli_text("")
  cli::cli_text("{.strong Whitespace Issues:}")
  cli::cli_bullets(c(
    "*" = "Leading whitespace: {fmt_int(x$n_leading_ws)}",
    "*" = "Trailing whitespace: {fmt_int(x$n_trailing_ws)}"
  ))

  cli::cli_text("")
  cli::cli_text("{.strong Encoding:}")
  cli::cli_bullets(c("*" = "Non-ASCII chars: {fmt_int(x$n_non_ascii)}"))

  cli::cli_text("")
  cli::cli_text("{.strong Case Inconsistencies:}")
  cli::cli_bullets(c(
    "*" = "Variant groups: {fmt_int(x$n_case_variant_groups)}",
    "*" = "Total variants: {fmt_int(x$n_case_variants)}"
  ))

  if (x$n_case_variant_groups > 0L) {
    cli::cli_text("")
    cli::cli_text("Case variant examples (up to 5 groups):")
    print(utils::head(x$case_variant_examples, 5L), row.names = FALSE)
  }

  invisible(x)
}
