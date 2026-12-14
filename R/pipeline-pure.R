# Pipeline audit: what may be evaluated a second time.
#
# PROTOTYPE. Two diagnostics need something the tracer cannot read back from a
# finished call: the rows a filter dropped because its condition was NA, and
# the path of a file whose reader swapped it for a connection. Both can be had
# by evaluating an expression of the user's once more, and that is only done
# when doing so cannot run any code of theirs:
#
# * every function the expression calls is one of a short list, recognised by
#   being that very function and not by carrying its name;
# * everything it reads is an ordinary value, read without evaluating a
#   promise or an active binding;
# * and nothing the user defined could be picked up as a method along the way.
#
# Whatever fails the test is simply not evaluated, and the report says which
# checks were skipped for that reason.

# Functions without side effects, by the package that provides them.
.pl_pure_fns <- list(
  base = c(
    "(", "!", "&", "|", "&&", "||", "==", "!=", "<", ">", "<=", ">=", "+", "-",
    "*", "/", "^", "%%", "%/%", "%in%", ":", "$", "[", "[[", "c", "is.na",
    "is.null", "is.finite", "is.nan", "isTRUE", "isFALSE", "abs", "sqrt", "log",
    "log10", "exp", "round", "floor", "ceiling", "nchar", "toupper", "tolower",
    "trimws", "substr", "startsWith", "endsWith", "grepl", "paste", "paste0",
    "as.numeric", "as.double", "as.integer", "as.character", "as.Date",
    "as.logical", "min", "max", "mean", "sum", "length", "rev", "any", "all",
    "ifelse", "Sys.Date"
  ),
  stats = "median",
  dplyr = c("between", "near", "if_else", "coalesce", "case_when", "n",
            "row_number", "lag", "lead", "desc", "first", "last", "n_distinct"),
  stringr = c("str_detect", "str_starts", "str_ends", "str_length", "str_trim",
              "str_to_lower", "str_to_upper", "fixed", "regex"),
  lubridate = c("year", "month", "day", "today", "ymd", "dmy", "mdy")
)

# Functions that only put a file path together.
.pl_path_fns <- list(
  base = c("file.path", "paste", "paste0", "sprintf", "c", "path.expand",
           "normalizePath", "basename", "dirname"),
  here = "here",
  fs = "path"
)

# Classes whose methods come with R or with a package, never with a script.
.pl_plain_classes <- list(
  "factor", c("ordered", "factor"), "Date", c("POSIXct", "POSIXt"), "difftime",
  "integer64", c("hms", "difftime")
)

# Types a method written in a script could be defined for and reached from
# the functions above.
.pl_basic_types <- c(
  "default", "logical", "integer", "numeric", "double", "character", "complex",
  "raw", "factor", "ordered", "Date", "POSIXct", "POSIXt", "POSIXlt",
  "difftime", "integer64", "hms", "list", "data.frame", "function", "NULL",
  "matrix", "array"
)

# An ordinary vector: nothing that could have a method of the user's. With
# `bare`, nothing that has a class at all.
.pl_plain <- function(v, bare = FALSE) {
  if (is.null(v)) return(TRUE)
  if (!is.atomic(v) || isS4(v)) return(FALSE)
  cls <- oldClass(v)
  if (is.null(cls)) return(TRUE)
  if (bare) return(FALSE)
  any(vapply(.pl_plain_classes, identical, logical(1L), cls))
}

# What `pkg` provides under `name`, without loading the package.
.pl_pkg_fn <- function(pkg, name) {
  if (identical(pkg, "base")) return(get0(name, envir = baseenv(), inherits = FALSE))
  if (!isNamespaceLoaded(pkg)) return(NULL)
  tryCatch(getExportedValue(pkg, name), error = function(e) NULL)
}

# Is `fn`, called as `name`, one of the functions in `fns`?
.pl_allowed <- function(fn, name, fns) {
  for (pkg in names(fns)) {
    if (name %in% fns[[pkg]] && identical(fn, .pl_pkg_fn(pkg, name))) return(TRUE)
  }
  FALSE
}

# The function a call to `name` made in `env` reaches, found without running
# anything. R skips bindings that are not functions, and has to evaluate a
# promise or an active binding to know: the search stops at one, and returns
# the `tidyaudit_missing` marker. NULL when no function has that name.
.pl_find_fn <- function(name, env) {
  while (is.environment(env) && !identical(env, emptyenv())) {
    if (exists(name, envir = env, inherits = FALSE)) {
      if (!.pl_readable(env, name)) return(.pl_missing)
      val <- get(name, envir = env, inherits = FALSE)
      if (is.function(val)) return(val)
    }
    env <- parent.env(env)
  }
  NULL
}

# The function `pkg::name` or `pkg:::name` stands for, as long as `::` itself
# is R's own or the audit's stand-in for it.
.pl_qualified_fn <- function(head, env) {
  op <- as.character(head[[1L]])
  pkg <- head[[2L]]
  if (!is.symbol(pkg) && !(is.character(pkg) && length(pkg) == 1L)) return(NULL)
  pkg <- as.character(pkg)
  name <- as.character(head[[3L]])
  colon <- .pl_find_fn(op, env)
  known <- identical(colon, get(op, envir = baseenv())) ||
    (identical(op, "::") && identical(colon, .pl_double_colon))
  if (!known || !isNamespaceLoaded(pkg)) return(NULL)
  tryCatch(
    if (identical(op, "::")) getExportedValue(pkg, name)
    else get(name, envir = asNamespace(pkg), inherits = FALSE),
    error = function(e) NULL
  )
}

# An environment whose contents the user wrote: the global environment, the
# frame of one of their functions, something they attached. Not a package.
.pl_user_env <- function(env) {
  if (identical(env, globalenv())) return(TRUE)
  if (identical(env, baseenv()) || isNamespace(env)) return(FALSE)
  name <- environmentName(env)
  !grepl("^(package|imports|tools):", name) &&
    !name %in% c("base", "Autoloads", .pl_shim_name)
}

# TRUE when code of the user's defines what looks like a method for a basic
# type, such as format.Date() or mean.numeric(). A function from the lists
# above could hand over to it, so nothing is evaluated again while one is in
# sight of `envs`.
.pl_user_methods <- function(envs) {
  types <- gsub(".", "\\.", .pl_basic_types, fixed = TRUE)
  pattern <- paste0("^(.+)\\.(", paste(types, collapse = "|"), ")$")
  groups <- c("Ops", "Math", "Summary", "Complex", "matrixOps")
  seen <- list()
  for (env in envs) {
    while (is.environment(env) && !identical(env, emptyenv())) {
      if (any(vapply(seen, identical, logical(1L), env))) break
      seen[[length(seen) + 1L]] <- env
      if (.pl_user_env(env)) {
        nms <- ls(env, all.names = TRUE)
        for (nm in nms[grepl(pattern, nms)]) {
          if (!.pl_readable(env, nm)) return(TRUE)
          if (!is.function(get(nm, envir = env, inherits = FALSE))) next
          generic <- sub(pattern, "\\1", nm)
          if (generic %in% groups || !is.null(.pl_find_fn(generic, env))) return(TRUE)
        }
      }
      env <- parent.env(env)
    }
  }
  FALSE
}

# Can `exprs` be evaluated again without running code of the user's?
#
#   exprs  one expression, or a list of quosures
#   env    where a bare expression was written (a quosure brings its own)
#   fns    the functions it may call
#   data   the data frame whose columns are in front of `env`, if any
#   bare   accept only vectors without a class, which have no methods at all
#
# Returns TRUE, or a short text naming the first thing that stands in the way:
# the bare name of a function, or a description of anything else.
.pl_pure <- function(exprs, env, fns, data = NULL, bare = FALSE) {
  cols <- names(data)
  envs <- list(env)

  value <- function(v, what) if (.pl_plain(v, bare)) NULL else what
  column <- function(name) {
    if (!name %in% cols) return(sprintf("`%s`", name))
    value(.subset2(data, name), sprintf("column `%s`", name))
  }
  variable <- function(sym, env) {
    v <- .pl_safe_value(sym, env)
    if (inherits(v, "tidyaudit_missing")) return(sprintf("`%s`", as.character(sym)))
    value(v, sprintf("`%s`", as.character(sym)))
  }
  # `x$name` and `x[["name"]]`, where x is the data, the calling environment
  # or a plain list or data frame held in a variable.
  element <- function(container, name, env) {
    if (!is.symbol(container)) return("a part of an object")
    holder <- as.character(container)
    if (identical(holder, ".data") && !is.null(cols)) return(column(name))
    if (identical(holder, ".env") && !is.null(cols)) return(variable(as.name(name), env))
    what <- sprintf("`%s`", holder)
    if (holder %in% cols) return(what)
    v <- .pl_safe_value(container, env)
    if (inherits(v, "tidyaudit_missing") || !is.list(v) || isS4(v)) return(what)
    tables <- c("data.frame", "tbl_df", "tbl", "grouped_df", "rowwise_df", "data.table")
    if (!all(oldClass(v) %in% tables) || !name %in% names(v)) return(what)
    value(.subset2(v, name), sprintf("`%s$%s`", holder, name))
  }
  walk <- function(e, env) {
    if (missing(e)) return(NULL)
    if (rlang::is_quosure(e)) {
      inner <- rlang::quo_get_env(e)
      envs[[length(envs) + 1L]] <<- inner
      return(walk(rlang::quo_get_expr(e), inner))
    }
    if (is.symbol(e)) {
      name <- as.character(e)
      if (!nzchar(name)) return(NULL)
      if (name %in% cols) return(column(name))
      if (grepl("^\\.\\.[0-9.]", name) || name %in% c(".data", ".env")) {
        return(sprintf("`%s`", name))
      }
      return(variable(e, env))
    }
    if (!is.call(e)) return(value(e, "a value placed in the call"))

    head <- e[[1L]]
    name <- .audit_call_name(head)
    if (!nzchar(name)) return("a function that is computed")
    fn <- if (is.symbol(head)) .pl_find_fn(name, env) else .pl_qualified_fn(head, env)
    if (!is.function(fn) || !.pl_allowed(fn, name, fns)) return(name)

    if (name %in% c("$", "[[") && length(e) == 3L) {
      part <- e[[3L]]
      if (identical(name, "$") && is.symbol(part)) part <- as.character(part)
      if (is.character(part) && length(part) == 1L && !is.na(part)) {
        return(element(e[[2L]], part, env))
      }
    }
    formulas <- identical(name, "case_when")
    for (i in seq_along(e)[-1L]) {
      arg <- e[[i]]
      if (missing(arg)) next
      # case_when() takes `condition ~ value`; the two sides are what it runs.
      if (formulas && is.call(arg) && identical(arg[[1L]], as.name("~"))) {
        for (j in seq_along(arg)[-1L]) {
          why <- walk(arg[[j]], env)
          if (!is.null(why)) return(why)
        }
        next
      }
      why <- walk(arg, env)
      if (!is.null(why)) return(why)
    }
    NULL
  }

  if (!is.list(exprs)) exprs <- list(exprs)
  for (e in exprs) {
    why <- tryCatch(walk(e, env), error = function(err) "an expression that could not be read")
    if (!is.null(why)) return(why)
  }
  # A vector without a class has no methods, so there is nothing to look for.
  if (!bare && .pl_user_methods(envs)) return("a method defined in the script")
  TRUE
}

# `!!x`, `!!!x`, `{{ x }}` and the subscript of `.data[[x]]` are evaluated when
# a condition is read back from a finished call. That is free when `x` is a
# variable that already holds a value (or, for `{{ }}`, an argument), and runs
# code again when it is anything else. Returns NULL when reading the
# conditions back is safe, otherwise the operator that stands in the way.
.pl_unquoted <- function(exprs, rec) {
  # Conditions passed along through `...` were written somewhere else, in an
  # environment that cannot be told from here.
  direct <- is.call(rec$call) && is.environment(rec$caller) &&
    !any(vapply(as.list(rec$call), identical, logical(1L), quote(...)))
  exprs <- exprs[!vapply(exprs, .pl_is_empty_arg, logical(1L))]
  # rlang gives `!!` the precedence of a unary minus: `!!x > 1` means
  # `(!!x) > 1`, although R parses it as `!!(x > 1)`.
  infix <- c(":", "*", "/", "+", "-", "<", ">", "<=", ">=", "==", "!=")
  bang <- function(e) {
    is.call(e) && length(e) == 2L && identical(e[[1L]], as.name("!"))
  }
  found <- NULL
  walk <- function(e) {
    if (!is.null(found) || missing(e) || !is.call(e)) return(invisible(NULL))
    if (.audit_call_name(e[[1L]]) %in% c("UQ", "UQS")) {
      found <<- "!!"
      return(invisible(NULL))
    }
    if (bang(e) && bang(e[[2L]])) {
      operand <- e[[2L]][[2L]]
      if (bang(operand)) operand <- operand[[2L]]
      rest <- list()
      while (is.call(operand) && length(operand) == 3L && is.symbol(operand[[1L]]) &&
             (as.character(operand[[1L]]) %in% infix ||
              grepl("^%.*%$", as.character(operand[[1L]])))) {
        rest[[length(rest) + 1L]] <- operand[[3L]]
        operand <- operand[[2L]]
      }
      if (!direct || !is.symbol(operand) || !.pl_bound(operand, rec$caller, FALSE)) {
        found <<- "!!"
        return(invisible(NULL))
      }
      for (r in rest) walk(r)
      return(invisible(NULL))
    }
    brace <- function(x) is.call(x) && length(x) == 2L && identical(x[[1L]], as.name("{"))
    if (brace(e) && brace(e[[2L]])) {
      operand <- e[[2L]][[2L]]
      if (!direct || !is.symbol(operand) || !.pl_bound(operand, rec$caller, TRUE)) {
        found <<- "{{"
      }
      return(invisible(NULL))
    }
    # rlang evaluates the subscript of `.data[[ ]]` as it captures the
    # condition, so that it can name a column held in a variable.
    if (length(e) == 3L && identical(e[[1L]], as.name("[[")) &&
        identical(e[[2L]], as.name(".data"))) {
      index <- e[[3L]]
      if (bang(index) && bang(index[[2L]])) index <- index[[2L]][[2L]]
      constant <- (is.character(index) || is.numeric(index)) && length(index) == 1L
      if (!constant &&
          (!direct || !is.symbol(index) || !.pl_bound(index, rec$caller, FALSE))) {
        found <<- ".data[["
      }
      return(invisible(NULL))
    }
    for (i in seq_along(e)) {
      arg <- e[[i]]
      if (missing(arg)) next
      walk(arg)
    }
    invisible(NULL)
  }
  for (e in exprs) walk(e)
  found
}

# TRUE when reading variable `sym` from `env` runs no code. `lazy` says
# whether an argument that has not been evaluated counts: capturing one with
# `{{ }}` leaves it unevaluated, injecting it with `!!` does not.
.pl_bound <- function(sym, env, lazy) {
  name <- as.character(sym)
  if (!nzchar(name) || grepl("^\\.\\.[0-9.]", name)) return(FALSE)
  while (is.environment(env) && !identical(env, emptyenv())) {
    if (exists(name, envir = env, inherits = FALSE)) {
      state <- tryCatch(
        c(rlang::env_binding_are_active(env, name)[[1L]],
          rlang::env_binding_are_lazy(env, name)[[1L]]),
        error = function(e) c(TRUE, TRUE)
      )
      if (state[[1L]]) return(FALSE)
      if (state[[2L]]) return(lazy)
      if (lazy) return(TRUE)
      v <- get(name, envir = env, inherits = FALSE)
      # An expression to inject, or an ordinary value.
      return(is.symbol(v) || is.call(v) || rlang::is_quosure(v) || .pl_plain(v) ||
               (is.list(v) && (is.null(oldClass(v)) || inherits(v, "quosures"))))
    }
    env <- parent.env(env)
  }
  FALSE
}
