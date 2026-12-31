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

# Says that the session is closing, or that it is not after all, and returns
# what was said before. From then on nothing in a form some package gave it is
# in memory, whatever it was: by the time an audit is finished on the way out,
# the packages have let go of the data their vectors stand for, and asking one
# of them for it can take the process down (src/gate.c). What the audit knew
# of such a vector it knows still.
.pl_gate_closing <- function(on) .Call(C_pl_closing, on)

# TRUE when the function `fn` is the function `known`, which is R's, a
# package's or the audit's own. A function is told by what it is, and that
# compares everything written in it and everything it carries. One of the
# script's that holds a value that is not in memory is none of those, and is
# not compared.
.pl_is_fn <- function(fn, known) .pl_in_memory(fn) && identical(fn, known)

# TRUE when `a` and `b` are one environment. identical() says so too, but goes
# through what hangs on the two before it does, and a script can hang anything
# on an environment of its own. For the ones that carry nothing, such as the
# global and the empty one, identical() is as good.
.pl_same_env <- function(a, b) rlang::is_reference(a, b)

# TRUE when what is made in the environment `env` is made by the code of the
# namespace `ns`: `env` is the namespace itself, or was made inside it and in
# no other package. topenv() finds the same, and reads the name of every
# environment on its way.
.pl_env_within <- function(env, ns) {
  while (is.environment(env) && !identical(env, emptyenv())) {
    if (.pl_same_env(env, ns)) return(TRUE)
    if (identical(env, globalenv()) || isNamespace(env)) return(FALSE)
    env <- parent.env(env)
  }
  FALSE
}

# TRUE when the lists `x` and `y` hold the very same objects in the same
# places, told without looking into any of them (src/gate.c).
.pl_same_objects <- function(x, y) .Call(C_pl_same_objects, x, y)

# TRUE when the call in frame `k` of the call stack runs base's own function
# `name`, whatever it was called by. A script can have a function by that name,
# or a copy of base's with changes of its own: base's function is the one whose
# body is the very object that base has.
#
# sys.function() makes a copy of the function it hands over, and of all that
# hangs on it, which reads a value that is not in memory. So it is asked only
# for a function that was made in base and has the arguments of the one it is
# taken for. The frame shows both.
.pl_runs <- function(k, name) {
  known <- get(name, envir = baseenv())
  frame <- sys.frame(k)
  .pl_same_env(parent.env(frame), .BaseNamespaceEnv) &&
    all(names(formals(known)) %in% names(frame)) &&
    rlang::is_reference(body(sys.function(k)), body(known))
}

# What stands for a value of the script's that the audit came to, in a
# variable, in an argument or inside an expression, and did not take because
# it is not in memory. It counts as a value that cannot be had
# (`tidyaudit_missing`), so that nothing is worked out from it, and it is not
# NULL, so that an argument that was given is not taken for one that was not.
#
# It says what the value is called (`what`), which is what goes on record
# (.pl_away()), and what is known of it without asking it anything: its type,
# what kind of value it is (.pl_ordinary()) and what a call shows in its place
# (.pl_deparse()). How long it is can take reading it, and the package that keeps
# it may be past answering when the session ends.
.pl_not_taken <- function(value, what = "a value placed in the call") {
  structure(
    list(what = what, type = typeof(value), ordinary = .pl_ordinary(value),
         bare = .pl_ordinary(value, bare = TRUE), shown = .pl_placeholder(value)),
    class = c("tidyaudit_away", "tidyaudit_missing")
  )
}

# TRUE for .pl_not_taken(), and for any marker of a value that cannot be had.
# These are asked of values of the script's as well, and a class can be kept in
# a vector that is not in memory.
.pl_is_away <- function(x) .pl_class_in_memory(x) && inherits(x, "tidyaudit_away")
.pl_is_missing <- function(x) .pl_class_in_memory(x) && inherits(x, "tidyaudit_missing")

# A value of the script's that is not one of the tables the audit follows, as
# far as the audit may have it: the value when all of it is in memory, and
# .pl_not_taken() otherwise. Every such value comes through here, at the
# place where it is fetched (.pl_safe_value(), .pl_frame_get(),
# .pl_dots_values()), and not at each of the places that use one.
#
# Two things are handed on that are not in memory as a whole. A table: its
# columns are asked about one by one wherever they are read (.pl_look()), and
# its names, its class and its other attributes are in memory, or it is not
# handed on either. And an expression, for which see .pl_taken_expr().
.pl_taken <- function(value, what = "a value placed in the call") {
  if (.pl_is_df(value)) {
    if (.pl_attributes_in_memory(value)) return(value)
  } else if (.pl_in_memory(value)) {
    return(value)
  } else if (is.call(value)) {
    return(.pl_taken_expr(value, what))
  }
  .pl_not_taken(value, what)
}

# An expression of the script's, as far as the audit may have it.
#
# An expression is not always made of names and constants. `!!`, bquote(),
# do.call() and their like write values into one, and such a value is as much
# the script's as one that a variable holds: taking the expression apart finds
# it, and looking at it reads it. So each one that is not in memory is replaced
# by the marker for it, and what comes back can be walked through, compared and
# taken apart without reading anything. Every expression comes through here,
# at the place where it is fetched (.pl_arg_expr(), .pl_dots_exprs(),
# .pl_capture(), .pl_stmt_open()).
#
# `what` names the values in it, when it is the expression that has a name. Of
# an expression nested deeper than R can follow, nothing is known.
.pl_taken_expr <- function(expr, what = "a value placed in the call") {
  if (missing(expr)) return(quote(expr = ))
  tryCatch(.pl_marked(expr, what), error = function(e) .pl_not_taken(expr, what))
}

.pl_marked <- function(expr, what) {
  if (.pl_in_memory(expr)) return(expr)
  # A quosure is an expression and the environment it was written in. What
  # hangs on that environment, a name the script gave it for one, is nothing
  # anybody reads of a quosure, and does not keep the expression from being
  # taken. What is taken of one is always a quosure: when its expression could
  # not be gone through, one that holds the marker.
  if (.pl_class_in_memory(expr) && rlang::is_quosure(expr)) {
    if (rlang::quo_is_missing(expr)) return(expr)
    return(rlang::new_quosure(.pl_taken_expr(rlang::quo_get_expr(expr), what),
                              rlang::quo_get_env(expr)))
  }
  if (!is.call(expr) && !is.pairlist(expr)) return(.pl_taken(expr, what))
  if (!.pl_attributes_in_memory(expr)) return(.pl_not_taken(expr, what))
  # A formula is a call with a class, and a class can have methods for taking
  # it apart. It is put back when that is done.
  cls <- oldClass(expr)
  oldClass(expr) <- NULL
  for (i in seq_along(expr)) {
    part <- expr[[i]]
    if (!missing(part) && !is.null(part)) expr[[i]] <- .pl_marked(part, what)
  }
  oldClass(expr) <- cls
  expr
}

# What the values are called that `expr` has a marker for. It is gone through
# level by level: a sum of a thousand terms is a thousand calls in each other,
# which is deeper than a function can follow that calls itself.
.pl_gone <- function(expr) {
  gone <- character()
  level <- list(expr)
  while (length(level)) {
    kind <- vapply(level, typeof, character(1L))
    lists <- level[kind == "list"]
    away <- vapply(lists, .pl_is_away, logical(1L))
    gone <- c(gone, unlist(lapply(lists[away], function(x) x$what)))
    level <- unlist(lapply(level[kind == "language"], function(e) as.list(unclass(e))[-1L]),
                    recursive = FALSE)
  }
  unique(gone)
}

# What a deparsed call shows for a value that is not written out.
.pl_placeholder <- function(x) {
  if (is.function(x)) return("<function>")
  if (.pl_is_df(x)) return("<data>")
  if (is.atomic(x) || is.list(x)) "<value>" else "<object>"
}

# Puts on record that the step being recorded was given `what`, or names it,
# that it was not in memory, and what it was wanted for: the findings, by their
# codes (.pl_value_codes), that could not be looked for without it, in the
# columns they would be about when they are about one column each. Without
# `codes` that is everything the audit has to say of what the step did.
#
# So it is called where a value is wanted, once it is, and not where one is
# fetched. A value from which nothing would have been worked out leaves nothing
# out, and no record. One that says too much takes for unknown what is known,
# when two runs are compared.
#
# The record is the step's (`away` on its node), and is what says so in the
# report and in the comparison (.pl_unchecked()). Outside the recording of a
# step there is nothing to put it on.
.pl_away <- function(what, codes = NULL, columns = NULL) {
  s <- .pl$session
  none <- function(x) !is.null(x) && !length(x)
  if (is.null(s) || is.null(s$away) || !length(what) || none(codes) || none(columns)) {
    return(invisible(NULL))
  }
  # One that is NULL is left out.
  entry <- list(what = what)
  entry$codes <- codes
  entry$columns <- columns
  s$away[[length(s$away) + 1L]] <- entry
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
# first. A value whose class is not in memory is no table the audit knows of,
# and a list of that kind may be one all the same (.pl_any_table()).
.pl_is_df <- function(x) .pl_class_in_memory(x) && is.data.frame(x)

# TRUE when `x` is a list whose elements can be taken one by one without any
# work being done: an ordinary list, or one R keeps in a wrapper of its own.
# Taking an element reads nothing of it, and nothing of the list's names.
.pl_plain_list <- function(x) .Call(C_pl_plain_list, x)

# How large a table is, what its columns are called and what it is grouped by,
# taken from where R and dplyr keep it.
#
# dim(), length(), names() and group_vars() ask the class of a table, and a
# script can give a table a class of its own, with methods of its own. Those
# can do anything: count the rows that have an answer, say, which reads the
# column of answers. So of a table of the script's nothing is asked through its
# class. .pl_length() is the length of any value, taken in the same way.
.pl_length <- function(x) .Call(C_pl_length, x)
.pl_nrow <- function(df) .row_names_info(df, 2L)
.pl_ncol <- function(df) .pl_length(df)
.pl_names <- function(df) attr(df, "names", exact = TRUE)
.pl_groups <- function(df) {
  if (!inherits(df, c("grouped_df", "rowwise_df"))) return(character())
  as.character(setdiff(.pl_names(attr(df, "groups", exact = TRUE)), ".rows"))
}

# What the columns of a table are called now, one name for each of them: what
# the record of a table keeps.
#
# It is a copy. data.table changes names in place (`:=`, setnames(),
# setcolorder()), so the vector .pl_names() returns goes on changing with the
# table, and with it whatever was recorded of the steps before. `[` copies;
# as.character() and unname() return the same vector.
#
# A table may have more or fewer names than columns itself. One that
# dplyr::filter() made from a data.table shares its names, and is left with
# the wrong number of them once a column is added to the data.table in place,
# or removed from it. A column without a name gets NA.
.pl_col_names <- function(df) .pl_names(df)[seq_len(.pl_ncol(df))]

# The table `df` with one name for each column, for what looks columns up by
# name. Nearly every table has that and is returned as it is. In one that has
# more names than columns (.pl_col_names()), looking up a name that no column
# goes with can crash R; in one that has fewer, dplyr stops at the column that
# has none. Such a column is called after its place, and after the table it is
# in, so that it is never taken for a column of another one.
.pl_well_named <- function(df, table = "the table") {
  nms <- as.character(.pl_names(df))
  n <- .pl_ncol(df)
  if (length(nms) == n && !anyNA(nms)) return(df)
  nms <- nms[seq_len(n)]
  lacking <- which(is.na(nms))
  nms[lacking] <- sprintf("(column %d of %s)", lacking, table)
  attr(df, "names") <- nms
  df
}

# The table `df` as code that does not ask the gate may have it, which can
# call any method there is for it: as it is when all of its columns are in
# memory. Otherwise it is the columns that are, in the class that dplyr gave
# the table and in none of the script's. What needs one of the others was not
# to be worked out in the first place (.pl_cols_ok()).
.pl_part <- function(df) {
  ok <- .pl_cols_ok(df)
  if (all(ok)) return(df)
  out <- lapply(which(ok), function(k) .subset2(df, k))
  names(out) <- .pl_names(df)[ok]
  cls <- intersect(class(df), c("grouped_df", "rowwise_df", "tbl_df", "tbl"))
  structure(out, class = c(cls, "data.frame"), row.names = .set_row_names(.pl_nrow(df)),
            groups = attr(df, "groups", exact = TRUE))
}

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
  if (is.null(cols)) return(if (is.null(look)) rep(TRUE, .pl_ncol(df)) else look$ok)
  if (is.null(look)) return(rep(TRUE, length(cols)))
  ok <- look$ok[match(cols, .pl_names(df))]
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
