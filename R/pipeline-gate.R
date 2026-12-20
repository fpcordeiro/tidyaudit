# Pipeline audit: the gate, and what stands where a value was not taken.
#
# A vector does not have to hold its values. readr with
# `lazy = TRUE` and vroom hand back columns that are parsed when something
# first reads them, and warn then, once, about what does not parse. arrow
# converts a column when it is first read. Reading such a column makes the
# work happen, and whether and when it happens is the script's business: an
# audited run has to be the run a plain script makes.
#
# So the audit reads a value of the script's only when it is in memory, and
# asks here before it reads anything. The asking is done in C (src/gate.c),
# reads no value and changes nothing. It goes by the form a vector is kept in,
# not by who made it or by what the run has met: there is no list of packages
# and no way to force a read.
#
# What the audit did not read it does not report as fine. Where a count or a
# verdict would stand there is a marker (.pl_unexamined()) that says why it
# was not taken, and that cannot be mistaken for a number: reckoning with it
# is an error.

# TRUE when everything in `x` can be read from memory: `x` itself, what it
# holds at any depth if it is a list or a table, and every attribute.
.pl_in_memory <- function(x) .Call(C_pl_in_memory, x)

# TRUE when the attributes of `x` can be read from memory: the names, the row
# names and the class of a table, whatever its columns are.
.pl_attributes_in_memory <- function(x) .Call(C_pl_attributes_in_memory, x)

# What the gate says of each column of the table `x` (or element of the list
# `x`). NULL when there is nothing to say, which is nearly always: every
# column is readable, none is or holds a vector some package deferred, and
# the table's own attributes are readable. Otherwise, for each column:
#   ok    TRUE when it can be read from memory;
#   why   why not, in words, and "" when it can;
#   form  the first deferred form met in it that is not one of R's own, as
#         "package::class", whether it is in memory or not, and "" if none;
# and `attrs`, TRUE when the attributes of `x` itself are readable.
#
# A list column is looked through to the last of its elements, which takes as
# long as it has elements. Knowing a table again does not need that: a list
# column is known by its class and its length. With `deep = FALSE` the
# elements of a list column are not entered, and `ok` and `form` speak of the
# column as far as that goes. Either way `top` and `top_form` say so too:
# `top` is TRUE for a column whose guard may be taken by reading it (see
# .pl_col_guard()), and `top_form` is the form that stands in for the guard
# of one that may not. They are the same in both kinds of look, so a table
# looked at one way is known again when looked at the other.
.pl_look <- function(x, deep = TRUE) {
  out <- .Call(C_pl_look, x, deep)
  if (is.null(out)) return(NULL)
  status <- out[[1L]]
  form <- out[[2L]]
  why <- character(length(status))
  away <- status == 1L
  why[away] <- paste0("not in memory when the audit looked (", form[away], ")")
  odd <- status == 2L
  why[odd] <- ifelse(nzchar(form[odd]),
                     paste0("kept in a form the audit does not know (", form[odd], ")"),
                     "nested too deep to look through")
  list(ok = status == 0L, why = why, form = form, attrs = out[[3L]] == 0L,
       top = out[[4L]] == 0L & !nzchar(out[[5L]]), top_form = out[[5L]])
}

# TRUE for each of the columns `cols` of the table `df` that can be read from
# memory, or for every column when none is named. A name that is not a column
# of the table is no column to read.
.pl_cols_ok <- function(df, cols = NULL) {
  look <- .pl_look(df)
  if (is.null(cols)) return(if (is.null(look)) rep(TRUE, length(df)) else look$ok)
  if (is.null(look)) return(rep(TRUE, length(cols)))
  ok <- look$ok[match(cols, names(df))]
  ok[is.na(ok)] <- TRUE
  ok
}

# Why something that takes the columns `cols` was not worked out, in words.
.pl_why_cols <- function(cols) {
  cols <- unique(cols)
  sprintf("%s %s not in memory when the audit looked", .pl_cols_text(.pl_valid_text(cols)),
          if (length(cols) == 1L) "was" else "were")
}

# What stands where a value was not taken, with the reason. Further fields
# say what is known all the same: the type of a column, the form it is in.
.pl_unexamined <- function(why, ...) {
  structure(list(kind = "unexamined", why = why, ...), class = "pl_unexamined")
}

.pl_is_unexamined <- function(x) inherits(x, "pl_unexamined")

# The count of missing values in a column profile, or NULL when the column
# was not examined or has no profile.
.pl_na_of <- function(p) if (is.null(p) || .pl_is_unexamined(p)) NULL else p$n_na

.pl_stop_unexamined <- function(x) {
  stop("This was not examined: ", .subset2(x, "why"), ".", call. = FALSE)
}

# Only what such a marker holds can be asked of it. Asking for anything else
# (`p$n_na`, say, of a column that was not read) is asking for a value that
# was never taken, and an answer of NULL would be read as none.
#' @export
`$.pl_unexamined` <- function(x, name) {
  if (name %in% names(x)) return(.subset2(x, name))
  .pl_stop_unexamined(x)
}

#' @export
Ops.pl_unexamined <- function(e1, e2) {
  .pl_stop_unexamined(if (.pl_is_unexamined(e1)) e1 else e2)
}

#' @export
Math.pl_unexamined <- function(x, ...) .pl_stop_unexamined(x)

#' @export
Summary.pl_unexamined <- function(..., na.rm = FALSE) {
  args <- list(...)
  .pl_stop_unexamined(Filter(.pl_is_unexamined, args)[[1L]])
}

#' @export
format.pl_unexamined <- function(x, ...) paste0("not examined: ", .subset2(x, "why"))

#' @export
print.pl_unexamined <- function(x, ...) {
  cat("<", format(x), ">\n", sep = "")
  invisible(x)
}

# Silence the warnings of code the audit runs on the script's data, but for
# the one kind that is the script's to hear; see .pl_own_code().
.pl_hush <- function(expr) {
  withCallingHandlers(expr, warning = function(w) {
    if (!.pl_put_off(w)) tryInvokeRestart("muffleWarning")
  })
}
