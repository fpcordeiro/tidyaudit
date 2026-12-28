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
# * and nothing the user defined could be picked up as a method along the way,
#   whether it is found by its name or was registered as one.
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

# An ordinary vector by its kind: nothing that could have a method of the
# user's. With `bare`, nothing that has a class at all. A vector whose class is
# not in memory is not in memory either, and that is what stands in the way.
# The marker for a value that was not taken answers for the value.
.pl_ordinary <- function(v, bare = FALSE) {
  if (is.null(v)) return(TRUE)
  if (.pl_is_away(v)) return(if (bare) v$bare else v$ordinary)
  if (!is.atomic(v) || isS4(v)) return(FALSE)
  if (!.pl_class_in_memory(v)) return(TRUE)
  cls <- oldClass(v)
  if (is.null(cls)) return(TRUE)
  if (bare) return(FALSE)
  any(vapply(.pl_plain_classes, identical, logical(1L), cls))
}

# An ordinary vector whose values are in memory. What is judged here is whether
# an expression can be worked out a second time, and that reads what it names
# (pipeline-gate.R).
.pl_plain <- function(v, bare = FALSE) .pl_ordinary(v, bare) && .pl_in_memory(v)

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
# the `tidyaudit_missing` marker. So it does at a function that holds a value
# that is not in memory, since telling a function by what it is compares what
# is written in it. With `raw` that one is handed back like any other, for the
# place that only calls it. NULL when no function has that name.
.pl_find_fn <- function(name, env, raw = FALSE) {
  while (is.environment(env) && !identical(env, emptyenv())) {
    if (exists(name, envir = env, inherits = FALSE)) {
      if (!.pl_readable(env, name)) return(.pl_missing)
      val <- get(name, envir = env, inherits = FALSE)
      if (is.function(val)) return(if (raw || .pl_in_memory(val)) val else .pl_missing)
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
  # The names R and packages give are in memory. Any other is the user's, and
  # is not read.
  if (!.pl_attributes_in_memory(env)) return(TRUE)
  name <- environmentName(env)
  !grepl("^(package|imports|tools):", name) &&
    !name %in% c("base", "Autoloads", .pl_shim_name)
}

# The name of a method for one of the basic types: `format.Date`, `Ops.factor`.
.pl_method_pattern <- paste0(
  "^(.+)\\.(", paste(gsub(".", "\\.", .pl_basic_types, fixed = TRUE), collapse = "|"), ")$"
)

# TRUE when code of the user's defines what looks like a method for a basic
# type, such as format.Date() or mean.numeric(). A function from the lists
# above could hand over to it, so nothing is evaluated again while one is in
# sight of `envs`.
.pl_user_methods <- function(envs) {
  pattern <- .pl_method_pattern
  groups <- c("Ops", "Math", "Summary", "Complex", "matrixOps")
  seen <- list()
  for (env in envs) {
    while (is.environment(env) && !identical(env, emptyenv())) {
      if (any(vapply(seen, .pl_same_env, logical(1L), env))) break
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

# A method does not have to be found by its name: registerS3method() and
# .S3method() put it where R looks methods up, whatever variable holds it, if
# any. FALSE when every method registered for a basic type is plainly a
# package's own, TRUE when one is not, and NA when that could not be found
# out.
#
# Nothing in those tables is evaluated to find out. R registers the methods
# of a package as promises and fetches each one the first time it is called,
# so most of what the tables hold has never been evaluated, and evaluating it
# here would load code R has not loaded, or run whatever a script left
# waiting there. What is registered is read as it stands (.pl_registered()),
# and judged again only when that reading is not the one judged last. The two
# are compared by the objects they found, not by what is in them: a method can
# hold anything a script put there.
.pl_registered_methods <- function() {
  tryCatch({
    seen <- .pl_registered()
    known <- .pl$registered
    if (is.null(known) || !.pl_same_objects(known$seen, seen)) {
      known <- list(seen = seen, found = .pl_registered_user(seen))
      .pl$registered <- known
    }
    known$found
  }, error = function(e) NA)
}

# What is registered for the basic types in every loaded package, without
# evaluating any of it. For each table:
#   plain   the methods that are there to be read, as the functions they are
#   code    for a method R has not fetched yet, the expression that will
#           fetch it
#   scope   the environment that expression is evaluated in, for the ones
#           that are fetched by name (see .pl_package_promise())
#   active  the names of bindings that run a function when read
# A method registered again is another function, or another promise with
# other code or an environment of its own, so two readings that are identical
# found the same methods.
#
# This runs before every condition that is evaluated again, and most of it
# never changes: which names are methods for a basic type, and the calls that
# read them. Those are kept with the names they were worked out from
# (`.pl$tables`) and worked out again when the names are no longer the same.
.pl_registered <- function() {
  kept <- .pl$tables
  keep <- list()
  out <- list()
  for (pkg in loadedNamespaces()) {
    table <- asNamespace(pkg)[[".__S3MethodsTable__."]]
    if (!is.environment(table)) next
    all <- names(table)
    k <- kept[[pkg]]
    if (is.null(k) || !identical(k$all, all)) {
      nms <- all[grepl(.pl_method_pattern, all, perl = TRUE)]
      k <- list(
        all = all, nms = nms, syms = lapply(nms, as.name),
        # enquo0() reads the code and the environment of a promise without
        # evaluating it; put into the call so that nothing is looked up.
        capture = lapply(nms, function(nm) as.call(list(rlang::enquo0, as.name(nm))))
      )
    }
    nms <- k$nms
    if (length(nms)) {
      active <- rlang::env_binding_are_active(table, nms)
      lazy <- rlang::env_binding_are_lazy(table, nms) & !active
      code <- list()
      if (any(lazy)) {
        # substitute() gives the code of a promise without evaluating it.
        listed <- as.call(c(list(quote(list)), k$syms[lazy]))
        code <- as.list(eval(call("substitute", listed), table))[-1L]
      }
      if (is.null(k$code) || !.pl_same_objects(k$code, code)) {
        k$code <- code
        k$by_name <- which(!vapply(code, .pl_fetched_by_r, logical(1L)))
      }
      plain <- nms[!active & !lazy]
      out[[pkg]] <- list(
        plain = if (length(plain)) mget(plain, envir = table) else list(),
        waiting = nms[lazy],
        code = code,
        scope = lapply(k$capture[lazy][k$by_name], function(call) {
          rlang::quo_get_env(eval(call, table))
        }),
        active = nms[active]
      )
    }
    keep[[pkg]] <- k
  }
  .pl$tables <- keep
  out
}

# TRUE for the code of a promise that fetches a function from where a package
# keeps its code. It names the place in that file, so no two are alike.
.pl_fetched_by_r <- function(code) {
  is.call(code) && identical(code[[1L]], quote(lazyLoadDBfetch))
}

# The environment a promise bound to `name` in `table` will be evaluated in,
# found without evaluating it.
.pl_promise_scope <- function(name, table) {
  rlang::quo_get_env(eval(as.call(list(rlang::enquo0, as.name(name))), table))
}

# Is any of it something other than a package's own code?
#
# The question is asked this way round because a script's code does not have
# to look like a script's. A method read with sys.source() into an
# environment of its own leads to no script and to the global environment
# never, and is still not a package's. So nothing is taken for a package's
# that is not plainly one, and whatever is left over counts as the user's.
.pl_registered_user <- function(seen) {
  for (pkg in names(seen)) {
    found <- seen[[pkg]]
    # Reading an active binding runs its function: not looked at, not trusted.
    if (length(found$active)) return(TRUE)
    for (method in found$plain) {
      if (!.pl_package_code(method)) return(TRUE)
    }
    table <- asNamespace(pkg)[[".__S3MethodsTable__."]]
    k <- 0L
    for (i in seq_along(found$code)) {
      code <- found$code[[i]]
      if (.pl_fetched_by_r(code)) {
        scope <- .pl_promise_scope(found$waiting[[i]], table)
      } else {
        k <- k + 1L
        scope <- found$scope[[k]]
      }
      if (!.pl_package_promise(code, scope)) return(TRUE)
    }
  }
  FALSE
}

# TRUE for a function a package defines in its own namespace, which is where
# every method a package registers for a basic type is defined. One that
# belongs to any other environment may be anybody's, whatever that
# environment leads to.
.pl_package_code <- function(fn) {
  is.primitive(fn) || (is.function(fn) && isNamespace(environment(fn)))
}

# A method that has not been fetched yet, judged by what will fetch it. TRUE
# for the two kinds R writes itself, when they fetch from a package: from
# where the package keeps its code (`lazyLoadDBfetch(...)`, set up by R's own
# loader), or by name from the namespace it was registered from
# (`get(method, envir = home)`). The second is also what registerS3method()
# makes of a method given by name, and then `home` is wherever the script
# said. Anything else was put there by hand.
.pl_package_promise <- function(code, scope) {
  if (!is.environment(scope) || identical(scope, emptyenv())) return(FALSE)
  if (.pl_fetched_by_r(code)) return(identical(parent.env(scope), .BaseNamespaceEnv))
  if (!identical(code, quote(get(method, envir = home))) ||
      !exists("home", envir = scope, inherits = FALSE) || !.pl_readable(scope, "home")) {
    return(FALSE)
  }
  home <- get("home", envir = scope, inherits = FALSE)
  is.environment(home) && isNamespace(home)
}

# Can `exprs` be evaluated again without running code of the user's?
#
#   exprs  one expression, or a list of quosures, each as the audit may have
#          it (.pl_taken_expr())
#   env    where a bare expression was written (a quosure brings its own)
#   fns    the functions it may call
#   data   the data frame whose columns are in front of `env`, if any
#   bare   accept only vectors without a class, which have no methods at all
#
# Returns TRUE, or a short text naming the first thing that stands in the way:
# the bare name of a function, or a description of anything else.
#
# When nothing does but values that are not in memory, the text says so in its
# attributes: `column` names those that are columns of the data, and `away` the
# others, such as a variable or a value written into the expression. The checks
# that wanted the expression put them on record. Anything else that stands in
# the way does so whatever is in memory, and is the reason to give.
.pl_pure <- function(exprs, env, fns, data = NULL, bare = FALSE) {
  cols <- .pl_names(data)
  envs <- list(env)
  left <- character()
  gone <- character()

  # NULL for a value that can be read, or could be if it were in memory.
  value <- function(v, what, column = NULL) {
    if (!.pl_ordinary(v, bare)) return(what)
    if (.pl_is_away(v)) {
      gone <<- c(gone, v$what)
    } else if (!.pl_in_memory(v)) {
      if (is.null(column)) gone <<- c(gone, what) else left <<- c(left, column)
    }
    NULL
  }
  column <- function(name) {
    if (!name %in% cols) return(sprintf("`%s`", name))
    value(.subset2(data, name), sprintf("column `%s`", name), column = name)
  }
  variable <- function(sym, env) {
    v <- .pl_safe_value(sym, env, raw = TRUE)
    if (.pl_is_missing(v)) return(sprintf("`%s`", as.character(sym)))
    value(v, sprintf("`%s`", as.character(sym)))
  }
  # `x$name` and `x[["name"]]`, where x is the data, the calling environment
  # or a plain list or data frame held in a variable. `name` can be the marker
  # for a name that is not in memory: which element it is is then not known.
  element <- function(container, name, env) {
    if (!is.symbol(container)) return("a part of an object")
    holder <- as.character(container)
    unnamed <- .pl_is_away(name)
    if (holder %in% c(".data", ".env") && !is.null(cols)) {
      if (unnamed) return(value(name))
      return(if (identical(holder, ".data")) column(name) else variable(as.name(name), env))
    }
    what <- sprintf("`%s`", holder)
    if (holder %in% cols) return(what)
    v <- .pl_safe_value(container, env, raw = TRUE)
    if (.pl_is_missing(v) || !is.list(v) || isS4(v)) return(what)
    # Finding the element reads the class and the names of what holds it, and
    # nothing of its other elements.
    if (!.pl_attributes_in_memory(v)) {
      gone <<- c(gone, what)
      return(NULL)
    }
    tables <- c("data.frame", "tbl_df", "tbl", "grouped_df", "rowwise_df", "data.table")
    if (!all(oldClass(v) %in% tables)) return(what)
    if (unnamed) return(value(name))
    if (!name %in% .pl_names(v)) return(what)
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
      named <- if (.pl_is_away(part)) {
        part$constant && identical(part$type, "character")
      } else {
        is.character(part) && length(part) == 1L && !is.na(part)
      }
      if (named) return(element(e[[2L]], part, env))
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
  if (!bare) {
    if (.pl_user_methods(envs)) return("a method defined in the script")
    registered <- .pl_registered_methods()
    if (is.na(registered)) return("registered methods that could not be read")
    if (registered) return("a method defined in the script")
  }
  if (!length(left) && !length(gone)) return(TRUE)
  structure(if (length(left)) sprintf("column `%s`", left[[1L]]) else gone[[1L]],
            column = unique(left), away = unique(gone))
}

# The conditions of a finished call, as they ran, without running anything.
#
# A condition can be captured again as it was written (rlang::enquos0()),
# which is free. Capturing it the way the verb did is not: rlang then runs
# whatever is injected into it, the operand of `!!` and `!!!`, the subscript
# of `.data[[ ]]`, and, through `{{ }}`, whatever was injected into the
# argument of the function the condition is written in. So that second kind of
# capture is never made. What is injected is worked out here by hand, for the
# few forms where that takes nothing but reading a variable that already
# holds a value:
#
#   !!x            where `x` holds a value, an expression or a quosure. rlang
#                  gives `!!` the precedence of a unary minus, so `!!x > 1`
#                  means `(!!x) > 1`, although R parses it as `!!(x > 1)`.
#                  That reading is followed where it only moves `!!` inside
#                  what R parsed after it. Where it would also move operators
#                  around it (`-!!x < 1`, `2 * !!x + y`) the condition is
#                  left alone.
#   !!!x           as a whole condition or as an argument of a function call,
#                  where `x` is a list or vector without a class. `!!!` has no
#                  such precedence: it takes everything the parser put after
#                  it, operators and pipes included.
#   .data[[x]]     where `x` holds a name.
#   {{ x }}        where `x` holds a quosure or a plain value, or is an
#                  argument nobody evaluated: the expression it was given is
#                  then worked out the same way, where it was written, however
#                  many functions it was handed on by.
#
# Any other form of injection leaves the condition alone, and the check that
# wanted it is reported as not made. Being wrong about a form costs a check;
# it cannot run code, because nothing here evaluates.
#
# A value that is not in memory is injected as the marker for it, which is what
# .pl_pure() then comes upon (pipeline-gate.R).
#
# `quos` are the conditions captured without injection (.pl_capture()), each
# with the environment it was written in. Returns `quos`, a list of quosures
# ready to be judged by .pl_pure(), or `why`, the operator that stood in the
# way.
.pl_conditions <- function(quos) {
  why <- NULL
  stop_at <- function(op) {
    if (is.null(why)) why <<- op
    NULL
  }
  # How tightly an operator binds, as ?Syntax orders them: the lower, the
  # tighter. Unary minus and plus are 2, which is where rlang reads `!!`.
  level <- function(op, unary = FALSE) {
    if (unary) return(if (op %in% c("-", "+")) 2L else NA_integer_)
    if (identical(op, "^")) return(1L)
    if (identical(op, ":")) return(3L)
    if (grepl("^%.*%$", op)) return(4L)
    if (op %in% c("*", "/")) return(5L)
    if (op %in% c("+", "-")) return(6L)
    if (op %in% c("<", ">", "<=", ">=", "==", "!=")) return(7L)
    NA_integer_
  }
  operator <- function(e) {
    if (!is.call(e) || !is.symbol(e[[1L]]) || !length(e) %in% 2:3) return(NA_integer_)
    level(as.character(e[[1L]]), unary = length(e) == 2L)
  }
  # Binary operators that R places above `!` and rlang below `!!`: every one
  # of the above but `^`.
  binary <- function(e) length(e) == 3L && isTRUE(operator(e) > 2L)
  # A function called by its name, as opposed to an operator.
  named_call <- function(e) {
    head <- e[[1L]]
    if (is.symbol(head)) return(grepl("^[A-Za-z.][A-Za-z0-9._]*$", as.character(head)))
    is.call(head) && length(head) == 3L && is.symbol(head[[1L]]) &&
      as.character(head[[1L]]) %in% c("::", ":::")
  }
  bang <- function(e) {
    is.call(e) && length(e) == 2L && identical(e[[1L]], as.name("!"))
  }
  brace <- function(e) {
    is.call(e) && length(e) == 2L && identical(e[[1L]], as.name("{"))
  }
  spliced <- function(e) bang(e) && bang(e[[2L]]) && bang(e[[2L]][[2L]])
  # `e[[i]] <- NULL` would drop the element; this puts a NULL there.
  put <- function(e, i, value) {
    e[i] <- list(value)
    e
  }
  # What `!!!` makes of the variable `sym`: the elements of what it holds, taken
  # one by one. A vector that is not in memory is one thing that is not known.
  spread <- function(sym, env) {
    v <- .pl_safe_value(sym, env, raw = TRUE)
    if (.pl_in_memory(v)) return(as.list(v))
    if (!is.list(v) || !.pl_attributes_in_memory(v)) {
      return(list(.pl_not_taken(v, as.character(sym))))
    }
    lapply(as.list(v), .pl_taken_expr, what = as.character(sym))
  }

  # `under` is how tightly the operator binds that `e` is an operand of, or
  # Inf where nothing does: an argument, a condition of its own, parentheses.
  expand <- function(e, env, depth, under = Inf) {
    if (!is.null(why) || missing(e) || !is.call(e) || rlang::is_quosure(e)) return(e)
    head <- .audit_call_name(e[[1L]])
    # The operators spelled as functions. Rare enough to leave alone always.
    if (head %in% c("UQ", "UQS", "!!", "!!!", ":=")) {
      return(stop_at(if (identical(head, ":=")) ":=" else "!!"))
    }
    if (bang(e) && bang(e[[2L]])) {
      inner <- e[[2L]][[2L]]
      # `!!!` is taken care of by the call it splices into; met anywhere
      # else, it is left alone.
      if (bang(inner)) return(stop_at("!!"))
      # R parsed `a * !!x + b` as `a * !!(x + b)`, and rlang reads it as
      # `(a * !!x) + b`. Moving `!!` inside its operand gives that reading
      # only when the operand binds tighter than the operator around it.
      if (binary(inner) && operator(inner) >= under) return(stop_at("!!"))
      return(unquote(inner, env, depth))
    }
    if (brace(e) && brace(e[[2L]])) {
      operand <- e[[2L]][[2L]]
      if (!is.symbol(operand)) return(stop_at("{{"))
      return(embraced(operand, env, depth))
    }
    if (length(e) == 3L && identical(e[[1L]], as.name("[[")) &&
        identical(e[[2L]], as.name(".data"))) {
      return(put(e, 3L, subscript(e[[3L]], env)))
    }
    # Every other call is rebuilt from its parts, each worked out in turn. An
    # argument of a function written `!!!x` becomes the elements of `x`, names
    # and all; rlang does not splice into an operator.
    inside <- operator(e)
    parts <- as.list(e)
    labels <- names(parts) %||% rep("", length(parts))
    out <- list()
    for (i in seq_along(parts)) {
      arg <- e[[i]]
      if (missing(arg)) {
        out <- c(out, parts[i])
        next
      }
      if (i > 1L && spliced(arg)) {
        operand <- arg[[2L]][[2L]][[2L]]
        if (!named_call(e) || !is.symbol(operand) ||
            !.pl_bound(operand, env, splice = TRUE)) {
          return(stop_at("!!"))
        }
        out <- c(out, spread(operand, env))
        next
      }
      tight <- if (i > 1L && !is.na(inside)) inside else Inf
      out <- c(out, stats::setNames(list(expand(arg, env, depth, tight)), labels[[i]]))
      if (!is.null(why)) return(NULL)
    }
    as.call(out)
  }

  # The operand of `!!`: the leftmost operand of the expression R parsed
  # after it, as long as the operators on the way are the ones rlang puts
  # below `!!`. The operands to their right are ordinary code.
  unquote <- function(e, env, depth) {
    if (binary(e)) {
      e <- put(e, 2L, unquote(e[[2L]], env, depth))
      if (!is.null(why)) return(NULL)
      return(put(e, 3L, expand(e[[3L]], env, depth, operator(e))))
    }
    if (!is.symbol(e) || !.pl_bound(e, env)) return(stop_at("!!"))
    .pl_safe_value(e, env)
  }

  # The subscript of `.data[[ ]]` is evaluated as the condition is captured.
  subscript <- function(index, env) {
    if (bang(index) && bang(index[[2L]])) index <- index[[2L]][[2L]]
    name <- function(v) {
      if (.pl_is_away(v)) return(v$constant && v$type %in% c("character", "integer", "double"))
      (is.character(v) || is.numeric(v)) && length(v) == 1L && is.null(attributes(v))
    }
    if (name(index)) return(index)
    if (!is.symbol(index) || !.pl_bound(index, env)) return(stop_at(".data[["))
    value <- .pl_safe_value(index, env)
    if (is.symbol(value)) return(as.character(value))
    if (name(value)) value else stop_at(".data[[")
  }

  # `{{ sym }}` written in `env`. rlang looks the name up from there, through
  # the enclosing environments, and captures what it finds.
  embraced <- function(sym, env, depth) {
    name <- as.character(sym)
    if (depth > 50L || !nzchar(name) || grepl("^\\.\\.[0-9.]", name)) return(stop_at("{{"))
    while (is.environment(env) && !identical(env, emptyenv())) {
      if (exists(name, envir = env, inherits = FALSE)) {
        state <- tryCatch(
          c(rlang::env_binding_are_active(env, name)[[1L]],
            rlang::env_binding_are_lazy(env, name)[[1L]]),
          error = function(e) c(TRUE, TRUE)
        )
        # Reading an active binding runs its function.
        if (state[[1L]]) return(stop_at("{{"))
        if (!state[[2L]]) {
          # A value, or an argument that was evaluated.
          value <- .pl_taken(get(name, envir = env, inherits = FALSE), name)
          if (rlang::is_quosure(value)) return(value)
          if (.pl_plain(value)) return(rlang::new_quosure(value, emptyenv()))
          return(stop_at("{{"))
        }
        # An argument nobody evaluated: the expression it was given, worked
        # out where it was written.
        given <- tryCatch(eval(as.call(list(rlang::enquo0, sym)), env),
                          error = function(e) NULL)
        if (!rlang::is_quosure(given)) return(stop_at("{{"))
        from <- rlang::quo_get_env(given)
        inner <- expand(.pl_taken_expr(rlang::quo_get_expr(given)), from, depth + 1L)
        if (!is.null(why)) return(NULL)
        return(if (rlang::is_quosure(inner)) inner else rlang::new_quosure(inner, from))
      }
      env <- parent.env(env)
    }
    stop_at("{{")
  }

  # One condition as written, or several when it is `!!!x`.
  condition <- function(q) {
    e <- rlang::quo_get_expr(q)
    env <- rlang::quo_get_env(q)
    if (!spliced(e)) {
      e <- expand(e, env, 0L)
      if (!is.null(why)) return(NULL)
      return(list(if (rlang::is_quosure(e)) e else rlang::new_quosure(e, env)))
    }
    operand <- e[[2L]][[2L]][[2L]]
    if (!is.symbol(operand) || !.pl_bound(operand, env, splice = TRUE)) return(stop_at("!!"))
    parts <- spread(operand, env)
    # A name on a condition is something no filter takes.
    if (any(nzchar(names(parts) %||% ""))) return(stop_at("!!"))
    lapply(unname(parts), function(el) {
      if (rlang::is_quosure(el)) return(el)
      if (is.symbol(el) || is.call(el)) return(rlang::new_quosure(el, env))
      if (.pl_plain(el)) return(rlang::new_quosure(el, emptyenv()))
      stop_at("!!")
    })
  }

  out <- list()
  for (q in quos) {
    parts <- if (rlang::is_quosure(q)) {
      tryCatch(condition(q),
               error = function(e) stop_at("an expression that could not be read"))
    } else {
      stop_at("an expression that could not be read")
    }
    if (!is.null(why)) return(list(quos = NULL, why = why))
    out <- c(out, parts)
  }
  list(quos = out, why = NULL)
}

# TRUE when reading variable `sym` from `env` runs no code and gives something
# that can be injected as it is: an expression, a quosure, an ordinary value,
# or a plain list of them. An argument nobody evaluated does not count: `!!`
# would be the first to run it. With `splice` the value is to be taken apart
# by `!!!`, which is only free for a list or a vector without a class, and
# for the list of quosures rlang itself makes.
#
# It goes by the kind of thing the variable holds. Whether that is in memory is
# asked where it is fetched.
.pl_bound <- function(sym, env, splice = FALSE) {
  name <- as.character(sym)
  if (!nzchar(name) || grepl("^\\.\\.[0-9.]", name)) return(FALSE)
  while (is.environment(env) && !identical(env, emptyenv())) {
    if (exists(name, envir = env, inherits = FALSE)) {
      if (!.pl_readable(env, name)) return(FALSE)
      v <- get(name, envir = env, inherits = FALSE)
      bare_list <- is.list(v) && (!.pl_class_in_memory(v) || is.null(oldClass(v)) ||
                                    inherits(v, "quosures"))
      if (splice) return(bare_list || .pl_ordinary(v, bare = TRUE))
      return(is.symbol(v) || is.call(v) || .pl_ordinary(v) || bare_list)
    }
    env <- parent.env(env)
  }
  FALSE
}
