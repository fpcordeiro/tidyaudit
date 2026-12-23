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
# holds at any depth if it is a list or a table, every attribute, and what is
# written into a call, a formula or a function among them. That is all R goes
# through when it copies a value, compares two or takes a part of one, and
# the audit does nothing else with a value of the script's: in particular it
# never serialises one, which would go into the environments it holds, and
# the gate does not.
.pl_in_memory <- function(x) .Call(C_pl_in_memory, x)

# What stands for a value of the script's that the audit found in a variable
# or was handed as an argument, and did not take because it is not in memory.
# It counts as a value that cannot be had (`tidyaudit_missing`), so that
# nothing is worked out from it, and it is not NULL, so that an argument that
# was given is not taken for one that was not.
.pl_not_taken <- function(value) {
  structure(list(type = typeof(value)), class = c("tidyaudit_away", "tidyaudit_missing"))
}

# A value of the script's that is not one of the tables the audit follows, as
# far as the audit may have it: the value when all of it is in memory, and
# .pl_not_taken() otherwise. Every such value comes through here, at the
# place where it is fetched (.pl_safe_value(), .pl_frame_get(),
# .pl_dots_values()), and not at each of the places that use one.
#
# A table is the one thing handed on with columns that are not in memory: its
# columns are asked about one by one wherever they are read (.pl_look()). Its
# names, its class and its other attributes are in memory, or it is not
# handed on either.
#
# `what` names the value for the record of what a step was given and could
# not be read (.pl_away()).
.pl_taken <- function(value, what = NULL) {
  if (.pl_is_df(value)) {
    if (.pl_attributes_in_memory(value)) return(value)
  } else if (.pl_in_memory(value)) {
    return(value)
  }
  .pl_away(what)
  .pl_not_taken(value)
}

# Puts on record that the step being recorded was given `what`, or names it,
# and that it was not in memory: whatever the audit would have worked out
# from it was not worked out. The record is the step's (`away` on its node),
# and is what says so in the report and when two runs are compared
# (.pl_unchecked()). Outside the recording of a step there is nothing to put
# it on.
.pl_away <- function(what) {
  s <- .pl$session
  if (is.null(s) || is.null(s$away) || !length(what)) return(invisible(NULL))
  s$away <- c(s$away, what)
  invisible(NULL)
}

# TRUE when the attributes of `x` can be read from memory: the names, the row
# names and the class of a table, whatever its columns are.
.pl_attributes_in_memory <- function(x) .Call(C_pl_attributes_in_memory, x)

# TRUE when the class of `x` can be read from memory. A class is text like any
# other, and can be kept in a vector that is not.
.pl_class_in_memory <- function(x) .Call(C_pl_class_in_memory, x)

# TRUE for a data frame, asked of a value of the script's of which nothing
# is known yet: is.data.frame() reads the class, so the class is asked about
# first. A value whose class is not in memory is no table the audit knows of
# (.pl_followable() puts a list of that kind on record).
.pl_is_df <- function(x) .pl_class_in_memory(x) && is.data.frame(x)

# TRUE when `x` is a list whose elements can be taken one by one without any
# work being done: an ordinary list, or one R keeps in a wrapper of its own.
# Taking an element reads nothing of it, and nothing of the list's names.
.pl_plain_list <- function(x) .Call(C_pl_plain_list, x)

# What tells one deferred column from another without reading either
# (.pl_stamp()): the handle on its values that its package keeps in it.
# .pl_handle_ref() gives a weak reference to it, which keeps nothing alive,
# and .pl_handle_is() says whether the handle in `x` is the one such a
# reference was made to, NA when there is none in `x`.
.pl_handle_ref <- function(x) .Call(C_pl_handle_ref, x)
.pl_handle_is <- function(x, ref) .Call(C_pl_handle_is, x, ref)

# The form R itself keeps the column `x` in, by name, and "" when it is none of
# R's own; and TRUE when that is text made from numbers that has let go of them.
.pl_own_form <- function(x) .Call(C_pl_own_form, x)
.pl_text_alone <- function(x) .Call(C_pl_text_alone, x)

# TRUE when the values of the column `x` can be read from memory one by one,
# whatever its attributes are: `.subset2()` takes a value and reads no
# attribute. A factor can have its codes in memory and not its levels.
.pl_values_in_memory <- function(x) .Call(C_pl_values_in_memory, x)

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
# .pl_col_guard()), and `top_form` is the form that goes into the guard of
# one that may not. They are the same in both kinds of look, so a table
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
                     "holds something the audit does not look into, or is nested too deep")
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
