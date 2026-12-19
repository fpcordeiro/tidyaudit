# Pipeline audit: the tracer.
#
# PROTOTYPE. Turns intercepted calls into a graph. Every node is one table
# state: the result of a verb, a file read, or a data frame that appeared or
# changed outside the tracked functions. Edges run from the tables a state was
# built from.
#
# Three layers cooperate:
#   1. Hooks (.pl_hook_*) fire around every tracked call and record a node with
#      its inputs, output, and operation diagnostics.
#   2. Identity (.pl_fp, .pl_find, .pl_adopt) follows data frames between calls
#      by object address rather than by name, so pipes, nested calls, helper
#      functions and renamed variables all link up. Addresses can be reused
#      after garbage collection, so every match is confirmed against column
#      addresses and a small content guard.
#   3. Reconciliation (.pl_scan) runs at the end of each top-level statement. It
#      binds variable names to nodes and adopts anything the hooks did not see,
#      which is what makes untracked code (base R, other packages) show up.

.pl_now <- function() as.numeric(Sys.time())

.pl_new_session <- function(name, mode, env, opts) {
  s <- new.env(parent = emptyenv())
  s$name       <- name
  s$mode       <- mode
  s$env        <- env
  s$opts       <- opts
  s$started    <- Sys.time()
  s$t0         <- .pl_now()
  s$nodes      <- new.env(hash = TRUE, parent = emptyenv())
  s$node_seq   <- 0L
  s$colprof    <- new.env(hash = TRUE, parent = emptyenv())
  s$col_seq    <- 0L
  s$addr       <- new.env(hash = TRUE, parent = emptyenv())
  s$cols       <- new.env(hash = TRUE, parent = emptyenv())
  s$consumed   <- new.env(hash = TRUE, parent = emptyenv())
  s$bound      <- list()
  s$versions   <- list()
  s$seen       <- list()
  s$stack      <- list()
  s$stmts      <- new.env(hash = TRUE, parent = emptyenv())
  s$stmt_seq   <- 0L
  s$stmt       <- NULL
  s$stmt_stack <- character()
  s$scripts    <- list()
  s$script     <- NULL
  s$files      <- list()
  s$io         <- list()
  s$paused     <- FALSE
  s$overhead   <- 0
  s$notes      <- character()
  # Statements an error has unwound and that nothing has handled so far, and
  # where that error began.
  s$unwinding  <- character()
  s$fault      <- NULL
  s$failed     <- FALSE
  # How the session is ending, when it ends with the audit still running: the
  # status the script called quit() with, and the message of an error that
  # nothing handled (kept only where R reports statements as they complete).
  s$exit       <- NULL
  s$top_error  <- NULL
  # Parent id -> ids of the nodes built from it, kept as nodes are added.
  s$children   <- new.env(hash = TRUE, parent = emptyenv())
  # What a lazy reader left on each table it returned, to be asked through
  # how many values it could not parse (see .pl_recount_problems()): by node.
  s$probs      <- list()
  # Which columns of a table were left alone when the audit last looked at it
  # (see .pl_revisit()): by node.
  s$left       <- new.env(hash = TRUE, parent = emptyenv())
  # Steps of earlier statements whose columns were examined only now, for the
  # console (see .pl_caught_up()): by node, the names of those columns.
  s$caught_up  <- list()
  # Long lists among the variables that were looked through for a column on
  # file and held none (see .pl_reader_about()): by the name of the variable.
  s$looked     <- list()
  # Calls that returned a table which is not a data frame (a database query,
  # an arrow or dtplyr object), and statements during which something masked
  # the shims: both are gaps the report has to own up to.
  s$foreign    <- list()
  s$foreign_n  <- 0L
  s$displaced  <- list()
  # Console messages: off unless asked for, with the state they carry from
  # one statement to the next.
  s$messages   <- FALSE
  s$say        <- list(seen = list(), written = list(),
                       code = list(seeded = FALSE, told = FALSE),
                       foreign_told = FALSE)
  s
}

# Record a problem inside the tracer itself. Auditing must never break the
# pipeline it observes, so internal errors are collected, not raised.
.pl_note <- function(s, what, error = NULL) {
  if (isTRUE(getOption("tidyaudit.debug"))) {
    stop(paste(c(what, if (!is.null(error)) conditionMessage(error)), collapse = ": "),
         call. = FALSE)
  }
  if (length(s$notes) < 50L) s$notes <- c(s$notes, .pl_note_text(s, what, error))
  invisible(NULL)
}

# An error message can quote the data it failed on, so a note keeps it only
# when values may be recorded.
.pl_note_text <- function(s, what, error = NULL) {
  if (is.null(error) || !isTRUE(s$opts$values)) return(what)
  paste0(what, ": ", .pl_valid_text(conditionMessage(error)))
}

.pl_node_id <- function(seq) paste0("n", seq)

# Run code of the audit's own in the middle of a script. A warning raised
# there is not the script's, and left to travel on it would be taken for one:
# recorded with the statement that is running, shown to whoever runs the
# script, caught by a handler the script set up for its own calls, and made an
# error by a session that turns warnings into errors. So it stops here and is
# kept as a note, each different one once: something the audit looked at gave
# it pause (text that is not valid in its encoding, a value too long to match
# a pattern against), and what it reports about that may be incomplete.
# `what` says what the audit was doing.
#
# One kind of warning raised there is the script's all the same. A reader that
# parses a column only when it is first read puts its warning about what it
# could not parse off until then, and gives it once, to whoever reads first.
# The audit takes care not to be that reader: it leaves a column that is still
# on file alone (see .pl_lazy()). Should it read one all the same, because the
# reader could not be asked, the warning is not the audit's to keep, and
# muffled it would never reach a script that may be waiting for it to reject
# the data. It is handed on to the script, once the audit's own work here is
# done, so that a handler of the script's that leaves through it costs the
# record nothing.
.pl_own_code <- function(s, what, expr) {
  put_off <- list()
  out <- withCallingHandlers(expr, warning = function(w) {
    if (.pl_put_off(w)) {
      put_off[[length(put_off) + 1L]] <<- w
      # There is a lazy read in this run, then, met or not; see .pl_lazy().
      .pl$lazy_met <- TRUE
    } else if (!.pl_note_text(s, what, w) %in% s$notes) {
      .pl_note(s, what, w)
    }
    tryInvokeRestart("muffleWarning")
  })
  for (w in put_off) warning(w)
  out
}

# TRUE for a warning that a reader put off until its data was read: by its
# class, which is how the reader marks it. readr and vroom mark theirs
# `vroom_parse_issue`.
.pl_put_off <- function(w) inherits(w, "vroom_parse_issue")


# -- Hooks --------------------------------------------------------------------

# Entry: remember the open call. Arguments are not touched, so nothing is
# forced early and evaluation order is unchanged.
.pl_hook_enter <- function(key, frame, call, caller) {
  s <- .pl$session
  if (is.null(s) || s$paused) return(invisible(NULL))
  .pl_own_code(s, paste0("warning while recording ", key), {
    s$stack[[length(s$stack) + 1L]] <- list(
      key = key, frame = frame, call = call, caller = caller,
      seq0 = s$node_seq, t0 = .pl_now(), child = 0
    )
  })
  invisible(NULL)
}

# Exit: the call has produced `value`; record it. A call is recorded once: its
# record leaves the stack here, so a handler that runs again for the same
# frame (see .pl_keep_hook()) finds nothing to do.
.pl_hook_exit <- function(key, frame, value) {
  s <- .pl$session
  if (is.null(s) || s$paused) return(invisible(NULL))
  # Read here, in the exit handler itself: that is where R says what the call
  # returned.
  force(value)
  .pl_own_code(s, paste0("warning while recording ", key), .pl_call_exit(s, key, frame, value))
  invisible(NULL)
}

.pl_call_exit <- function(s, key, frame, value) {
  i <- length(s$stack)
  while (i >= 1L && !identical(s$stack[[i]]$frame, frame)) i <- i - 1L
  if (i < 1L) return(invisible(NULL))
  rec <- s$stack[[i]]
  # Anything above the matched record exited without its hook; drop it.
  s$stack <- s$stack[seq_len(i - 1L)]
  if (inherits(value, "tidyaudit_missing")) {
    .pl_abandon(s, rec$seq0)
    return(invisible(NULL))
  }

  # A call that did not return a data frame needs nothing more: a set
  # operation on two vectors, a reader handing back a model. One that returned
  # some other kind of table (a database query, an arrow or dtplyr object) is
  # counted, so the report can say those steps were not examined.
  if (!is.data.frame(value)) {
    kind <- .pl_specs[[key]]$class
    if (!identical(kind, "write")) {
      if (!identical(kind, "read") && is.object(value) && !is.atomic(value)) {
        .pl_note_foreign(s, key, value)
      }
      if (i > 1L) {
        s$stack[[i - 1L]]$child <- s$stack[[i - 1L]]$child + (.pl_now() - rec$t0)
      }
      return(invisible(NULL))
    }
  }

  s$paused <- TRUE
  on.exit(s$paused <- FALSE, add = TRUE)
  t1 <- .pl_now()
  .pl_keep_seed(tryCatch(
    .pl_record(s, rec, value, t1),
    error = function(e) .pl_note(s, paste0("could not record ", key), e)
  ))
  t2 <- .pl_now()
  s$overhead <- s$overhead + (t2 - t1)
  if (i > 1L) {
    s$stack[[i - 1L]]$child <- s$stack[[i - 1L]]$child + (t2 - rec$t0)
  }
  invisible(NULL)
}

# A tracked call stopped before returning. The tracked calls that built its
# inputs while it ran did complete, but their results went nowhere: they are
# kept in the record and left out of the findings and the console messages.
.pl_abandon <- function(s, seq0) {
  if (s$node_seq <= seq0) return(invisible(NULL))
  for (k in seq.int(seq0 + 1L, s$node_seq)) {
    id <- .pl_node_id(k)
    node <- s$nodes[[id]]
    # Tables adopted along the way (pkg is NA) are real and stay as they are.
    if (is.null(node) || is.na(node$pkg) || isTRUE(node$abandoned)) next
    node$abandoned <- TRUE
    s$nodes[[id]] <- node
  }
  invisible(NULL)
}

# Tables the audit cannot look inside, by the class that says what they are.
.pl_foreign_classes <- c("tbl_lazy", "dtplyr_step", "arrow_dplyr_query",
                         "ArrowTabular", "Dataset")

.pl_note_foreign <- function(s, key, value) {
  s$foreign_n <- s$foreign_n + 1L
  if (length(s$foreign) < 200L) {
    cls <- class(value)
    hit <- .pl_foreign_classes[.pl_foreign_classes %in% cls]
    s$foreign[[length(s$foreign) + 1L]] <- list(
      stmt = s$stmt, op = .pl_specs[[key]]$fn,
      class = if (length(hit)) hit[[1L]] else cls[[1L]]
    )
  }
  invisible(NULL)
}

# Evaluate tracer code without disturbing the random number stream, so that
# an audited run draws exactly the numbers an unaudited run would.
.pl_keep_seed <- function(expr) {
  global <- globalenv()
  had <- exists(".Random.seed", envir = global, inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = global, inherits = FALSE)
  on.exit({
    if (had) {
      assign(".Random.seed", old, envir = global)
    } else if (exists(".Random.seed", envir = global, inherits = FALSE)) {
      rm(list = ".Random.seed", envir = global)
    }
  }, add = TRUE)
  expr
}

# Deparse a call for display without ever printing inlined data.
#
# A call the tracer meets while code runs is not always the call as written:
# do.call(), bquote() and friends put values into it. Short ones are shown
# when values may be recorded. When they may not, `.pl$literals` holds the
# constants written in the statement being run, and only those are shown: a
# constant found nowhere in the code is data.
.pl_deparse <- function(expr, max = 400L) {
  literals <- .pl$literals
  scrub <- function(e) {
    if (is.call(e)) {
      for (i in seq_along(e)) {
        el <- e[[i]]
        if (missing(el) || is.null(el)) next
        e[[i]] <- scrub(el)
      }
      return(e)
    }
    if (is.symbol(e)) return(e)
    if (is.function(e)) return(quote(`<function>`))
    if (is.data.frame(e)) return(quote(`<data>`))
    # A value put into the call that R or a reader keeps in some other form
    # than its values may be a column still on file (see .pl_lazy()): it is
    # not read to be shown.
    if (is.atomic(e) && is.null(attributes(e)) && !.pl_kept_apart(e)) {
      if (is.null(literals)) {
        if (length(e) <= 6L) return(e)
      } else if (length(e) == 1L &&
                 any(vapply(literals, identical, logical(1L), e))) {
        return(e)
      }
    }
    if (is.atomic(e) || is.list(e)) return(quote(`<value>`))
    quote(`<object>`)
  }
  txt <- tryCatch(
    paste(deparse(scrub(expr), width.cutoff = 500L), collapse = " "),
    error = function(e) "<call>"
  )
  txt <- gsub("\\s+", " ", txt)
  if (nchar(txt) > max) txt <- paste0(substr(txt, 1L, max - 1L), "\u2026")
  txt
}

# Every constant written in an expression. The parser only ever produces
# constants of length one, so anything longer in a call was put there later.
.pl_literals_of <- function(expr) {
  out <- list()
  walk <- function(e) {
    if (missing(e)) return(invisible(NULL))
    if (is.call(e) || is.pairlist(e) || is.expression(e)) {
      for (i in seq_along(e)) {
        el <- e[[i]]
        if (missing(el)) next
        walk(el)
      }
    } else if (is.atomic(e) && length(e) == 1L && is.null(attributes(e))) {
      out[[length(out) + 1L]] <<- e
    }
    invisible(NULL)
  }
  walk(expr)
  unique(out)
}

# The constants of the statement being run, worked out once per statement. At
# the console and under Rscript a statement is only handed over when it has
# finished, so there are none to go by and no constant is shown.
.pl_stmt_literals <- function(s) {
  stmt <- s$stmts[[s$stmt]]
  if (is.null(stmt)) return(list())
  if (is.null(stmt$literals)) {
    stmt$literals <- .pl_literals_of(stmt$expr)
    s$stmts[[s$stmt]] <- stmt
  }
  stmt$literals
}

# A verb reached through a helper is called with `...` standing for what the
# helper was given: `function(data, ...) filter(data, ...)`. The arguments are
# put back where the `...` is, as they were written, so that the step can be
# labelled. Nothing is evaluated.
#
# The result is for showing only. What stood behind the `...` was written
# somewhere else, by whoever called the helper, and a name in it means what it
# meant there: looked up from the verb's caller it could be any variable that
# happens to share it.
.pl_expand_dots <- function(call, caller) {
  if (!is.call(call) || !is.environment(caller)) return(call)
  at <- integer()
  for (i in seq_along(call)[-1L]) {
    arg <- call[[i]]
    if (!missing(arg) && identical(arg, quote(...))) at <- c(at, i)
  }
  if (!length(at)) return(call)
  given <- tryCatch(as.list(substitute(list(...), caller))[-1L], error = function(e) NULL)
  if (is.null(given)) return(call)
  parts <- as.list(call)
  out <- list()
  for (i in seq_along(parts)) {
    out <- c(out, if (i %in% at) given else parts[i])
  }
  as.call(out)
}

.pl_match_call <- function(fn, call) {
  if (!is.call(call)) return(NULL)
  tryCatch(match.call(fn, call, expand.dots = TRUE), error = function(e) NULL)
}

# The call as written with the piped-in data argument dropped: `filter(x > 1)`.
.pl_call_label <- function(call, spec, fn) {
  fallback <- paste0(spec$fn, "()")
  if (!is.call(call)) return(fallback)
  matched <- .pl_match_call(fn, call)
  if (is.null(matched)) return(fallback)

  drop <- if (isTRUE(spec$dots)) {
    character()
  } else if (spec$class %in% c("join", "setop", "write")) {
    spec$data[[1L]]
  } else {
    spec$data %||% names(formals(fn))[[1L]]
  }
  # Keep arguments the user named; show the rest positionally, as written.
  written <- names(call) %||% rep("", length(call))
  nms <- names(matched) %||% rep("", length(matched))
  keep <- !(nms %in% drop) & !vapply(as.list(matched), .pl_is_empty_arg, logical(1L))
  keep[[1L]] <- TRUE
  matched <- matched[keep]
  nms <- nms[keep]
  nms[!(nms %in% written)] <- ""
  names(matched) <- nms
  matched[[1L]] <- as.name(spec$fn)
  .pl_deparse(matched, 300L)
}

# Unevaluated expression supplied for a formal, or NULL.
.pl_arg_expr <- function(rec, fn, arg) {
  matched <- .pl_match_call(fn, rec$call)
  if (is.null(matched) || !arg %in% names(matched)) return(NULL)
  matched[[arg]]
}

# Reading arguments of a finished call must never evaluate anything. An
# argument the function did not use is still an unevaluated promise, and
# rlang-style dots are evaluated from their expressions without forcing the
# promises at all, so a careless read would run user code a second time.

# TRUE when `name` in `env` can be read without running code.
.pl_readable <- function(env, name) {
  tryCatch(
    !rlang::env_binding_are_lazy(env, name)[[1L]] &&
      !rlang::env_binding_are_active(env, name)[[1L]],
    error = function(e) FALSE
  )
}

# Value of a formal in a finished call's frame, or NULL if it was never used.
.pl_frame_get <- function(frame, name) {
  if (is.null(frame) || is.null(name)) return(NULL)
  if (!exists(name, envir = frame, inherits = FALSE)) return(NULL)
  if (!.pl_readable(frame, name)) return(NULL)
  tryCatch(get(name, envir = frame, inherits = FALSE), error = function(e) NULL)
}

# Value of an argument expression when it can be had for free: a constant, a
# variable that is already evaluated, or literals combined with c()/list().
# Anything else returns the `tidyaudit_missing` marker.
.pl_safe_value <- function(expr, env) {
  if (missing(expr)) return(.pl_missing)
  if (is.symbol(expr)) {
    name <- as.character(expr)
    if (!nzchar(name) || grepl("^\\.\\.[0-9.]", name) || !is.environment(env)) {
      return(.pl_missing)
    }
    while (!identical(env, emptyenv())) {
      if (exists(name, envir = env, inherits = FALSE)) {
        if (!.pl_readable(env, name)) return(.pl_missing)
        return(get(name, envir = env, inherits = FALSE))
      }
      env <- parent.env(env)
    }
    return(.pl_missing)
  }
  if (is.call(expr)) {
    if (.pl_is_literal(expr)) {
      return(tryCatch(eval(expr, baseenv()), error = function(e) .pl_missing))
    }
    return(.pl_missing)
  }
  expr
}

# TRUE for constants as the parser writes them, combined with c(), list(), `-`
# and `:` and nothing else. A value that was put into a call afterwards (by
# do.call() or bquote(), say) does not count: an object with a class could
# hand c() over to a method of the user's.
.pl_is_literal <- function(expr) {
  if (missing(expr)) return(FALSE)
  if (!is.call(expr)) {
    return(is.null(expr) ||
             (is.atomic(expr) && length(expr) == 1L && is.null(attributes(expr))))
  }
  head <- expr[[1L]]
  if (!is.symbol(head) || !as.character(head) %in% c("c", "list", "-", ":")) return(FALSE)
  for (i in seq_along(expr)[-1L]) {
    arg <- expr[[i]]
    if (missing(arg) || !.pl_is_literal(arg)) return(FALSE)
  }
  TRUE
}

# The file a reader or writer was pointed at. Several base functions replace
# their `file` argument with a connection as they run, so when the frame no
# longer holds a path it is recovered from the call as written: read if it is
# a constant or a variable, and put together again only if nothing but base
# path functions and plain values are involved (pipeline-pure.R). A path the
# user's own function builds is left unknown rather than built twice.
#
# Not every reader is pointed at a file. Some are handed the data itself
# (`text = `, a string of several lines, `I()`), others a command whose output
# they read (`cmd = `). Those come back as a `tidyaudit_source` marker, or as
# the value they are, and .pl_path_info() gives each a placeholder: what a
# reader was handed is never recorded as if it were the name of a file.
.pl_io_path <- function(rec, spec, frame, orig) {
  if (identical(spec$class, "read")) {
    given <- function(arg) {
      (arg %in% names(formals(orig)) && !is.null(.pl_frame_get(frame, arg))) ||
        !is.null(.pl_arg_expr(rec, orig, arg))
    }
    if (given("text")) return(.pl_not_file("inline"))
    if (given("cmd")) return(.pl_not_file("command"))
  }
  path <- .pl_bare_path(.pl_frame_get(frame, spec$path))
  if (is.character(path) && length(path) == 1L) return(path)
  expr <- .pl_arg_expr(rec, orig, spec$path)
  if (is.null(expr) || !is.environment(rec$caller)) return(path)
  val <- if (!is.call(expr)) {
    .pl_safe_value(expr, rec$caller)
  } else if (isTRUE(.pl_pure(expr, rec$caller, .pl_path_fns, bare = TRUE))) {
    tryCatch(eval(expr, rec$caller), error = function(e) NULL)
  } else {
    NULL
  }
  val <- .pl_bare_path(val)
  if (is.character(val) && length(val) == 1L) val else path
}

# A path as the text it is. A class on it brings methods along (length(),
# is.na(), as.character()), a script can write those, and nothing the audit
# asks of a path may run them. `I()` stays: it marks data handed over in the
# call.
.pl_bare_path <- function(path) {
  if (is.character(path) && is.object(path) && !inherits(path, "AsIs")) unclass(path) else path
}

# Stands for an input that is not a file: "inline" or "command".
.pl_not_file <- function(kind) structure(list(kind = kind), class = "tidyaudit_source")

# Unevaluated `...` of a finished call, as a list of expressions. A trailing
# comma, as in `filter(d, x > 1, )`, leaves an empty argument that the verbs
# ignore; it is dropped here so that nothing downstream has to expect it.
.pl_dots_exprs <- function(frame) {
  exprs <- tryCatch(as.list(substitute(list(...), frame))[-1L],
                    error = function(e) list())
  exprs[!vapply(exprs, .pl_is_empty_arg, logical(1L))]
}

# TRUE for the empty argument a stray comma leaves in a call.
.pl_is_empty_arg <- function(x) identical(x, quote(expr = ))

# The `...` of a finished call, one entry for each argument: its name, the
# expression it was written as, and its value when that can be had for free
# (the `tidyaudit_missing` marker when it cannot).
#
# An argument is not always written where the call is. A helper hands its own
# `...` on, and what stands behind them was written by the helper's caller,
# or by that one's. So each argument is read with the environment it brings:
#
# * one the function has evaluated holds its value, which is taken as it is,
#   when it was written as a name;
# * one it has not evaluated is a name or a constant in the environment it
#   was written in, and is looked up there and nowhere else.
#
# A name is never looked up from the caller of the verb: there it could be
# any variable that happens to share it.
.pl_dots_read <- function(rec) {
  frame <- rec$frame
  written <- tryCatch(as.list(substitute(list(...), frame))[-1L],
                      error = function(e) list())
  if (!length(written)) return(list())
  quos <- .pl_capture(frame)
  scoped <- is.list(quos) && length(quos) == length(written)
  labels <- names(written) %||% rep("", length(written))
  out <- list()
  for (i in seq_along(written)) {
    expr <- written[[i]]
    if (missing(expr) || .pl_is_empty_arg(expr)) next
    # `!!!x` splices the elements of x; x itself can be read like any name.
    splice <- .pl_is_splice(expr)
    if (splice) expr <- expr[[2L]][[2L]][[2L]]
    quo <- if (scoped) quos[[i]] else NULL
    value <- .pl_missing
    if (rlang::is_quosure(quo) && !rlang::quo_is_missing(quo)) {
      env <- rlang::quo_get_env(quo)
      if (identical(env, emptyenv())) {
        # Evaluated already, or a constant: the quosure holds the value.
        if (is.call(expr)) {
          value <- .pl_safe_value(expr, emptyenv())
        } else if (!splice) {
          value <- rlang::quo_get_expr(quo)
        }
      } else {
        inner <- rlang::quo_get_expr(quo)
        if (splice && .pl_is_splice(inner)) inner <- inner[[2L]][[2L]][[2L]]
        value <- .pl_safe_value(inner, env)
      }
    } else if (!is.symbol(expr)) {
      value <- .pl_safe_value(expr, emptyenv())
    }
    out[[length(out) + 1L]] <- list(name = labels[[i]], expr = expr, value = value)
  }
  out
}

# TRUE for `!!!x`, which R parses as three negations.
.pl_is_splice <- function(expr) {
  bang <- function(e) is.call(e) && length(e) == 2L && identical(e[[1L]], quote(`!`))
  bang(expr) && bang(expr[[2L]]) && bang(expr[[2L]][[2L]])
}

# Values of `...` that can be read safely. `complete` says whether all could,
# and `unread` names the arguments that could not ("" for one without a name),
# so that a caller never takes "not readable" for "not given".
.pl_dots_values <- function(rec) {
  values <- list()
  complete <- TRUE
  unread <- character()
  for (arg in .pl_dots_read(rec)) {
    if (inherits(arg$value, "tidyaudit_missing")) {
      complete <- FALSE
      unread <- c(unread, arg$name)
      next
    }
    # Kept as a one-element list so that a NULL value is still an entry.
    values[length(values) + 1L] <- list(arg$value)
    names(values)[length(values)] <- arg$name
  }
  list(values = values, complete = complete, unread = unread)
}

# The tables passed through `...`, in the order they were written: each data
# frame that can be read, with one level of lists flattened, and NULL in the
# place of an argument written as an expression (`x |> filter(...)`,
# `read_csv(f)`), whose value cannot be read back.
.pl_dots_slots <- function(rec) {
  out <- list()
  for (arg in .pl_dots_read(rec)) {
    val <- arg$value
    if (inherits(val, "tidyaudit_missing")) {
      out[length(out) + 1L] <- list(NULL)
    } else if (is.data.frame(val)) {
      out[[length(out) + 1L]] <- val
    } else if (is.list(val)) {
      for (el in val) if (is.data.frame(el)) out[[length(out) + 1L]] <- el
    }
  }
  out
}

.pl_is_io <- function(key) .pl_specs[[key]]$class %in% c("read", "write")

# Turn one completed tracked call into a node.
.pl_record <- function(s, rec, value, t1) {
  spec  <- .pl_specs[[rec$key]]
  frame <- rec$frame
  orig  <- .pl$shims[[rec$key]]$orig
  if (is.null(s$stmt) || is.null(orig)) return(invisible(NULL))
  # Without `values`, labels and conditions show no constant that is not
  # written in the statement itself.
  if (!isTRUE(s$opts$values)) {
    .pl$literals <- .pl_stmt_literals(s)
    on.exit(.pl$literals <- NULL, add = TRUE)
  }
  stmt <- s$stmts[[s$stmt]]

  # A reader or writer that another one calls from its own body is an
  # implementation detail. One that runs while another is open only because R
  # evaluates arguments late is not: in `readRDS(f) |> filter(...) |>
  # saveRDS(f)` the file is read after saveRDS() has been entered.
  if (.pl_is_io(rec$key)) {
    for (open in s$stack) {
      if (identical(rec$caller, open$frame) && .pl_is_io(open$key)) return(invisible(NULL))
    }
  }

  if (isTRUE(stmt$overflow)) {
    .pl_count_op(s, spec$fn)
    return(invisible(NULL))
  }
  if (length(stmt$nodes) >= s$opts$max_stmt_nodes) {
    .pl_overflow(s)
    .pl_count_op(s, spec$fn)
    return(invisible(NULL))
  }

  if (identical(spec$class, "write")) {
    return(.pl_record_write(s, rec, spec, frame, orig))
  }
  if (!is.data.frame(value)) return(invisible(NULL))

  # Inputs: named formals, or every data frame in `...`.
  inputs <- list()
  exprs  <- list()
  parents <- character()
  roles   <- character()
  if (isTRUE(spec$dots)) {
    bound <- .pl_dots_parents(s, rec)
    parents <- bound$parents
    roles <- bound$roles
    n_inputs <- bound$n
    rec$bound <- bound
  } else {
    if (!identical(spec$class, "read")) {
      args <- spec$data %||% names(formals(orig))[[1L]]
      for (arg in args) {
        val <- .pl_frame_get(frame, arg)
        if (is.data.frame(val)) {
          inputs[[arg]] <- val
          exprs[[arg]] <- .pl_arg_expr(rec, orig, arg)
        }
      }
    }
    n_inputs <- length(inputs)
    if (n_inputs > s$opts$max_parents) {
      inputs <- inputs[seq_len(s$opts$max_parents)]
    }
    for (i in seq_along(inputs)) {
      role <- names(inputs)[[i]]
      id <- .pl_resolve(s, inputs[[i]], rec = rec, hint = exprs[[role]])
      parents <- c(parents, id)
      roles <- c(roles, role)
    }
  }

  # The call as it is shown, with what a helper handed on written out.
  shown <- .pl_expand_dots(rec$call, rec$caller)
  node <- .pl_add_node(
    s, value,
    op = spec$fn, class = spec$class, pkg = spec$pkg,
    parents = parents, roles = roles,
    label = .pl_call_label(shown, spec, orig),
    call = .pl_deparse(shown),
    duration = max(0, t1 - rec$t0 - rec$child)
  )
  id <- node$id

  # Calls recorded while this one ran, other than those that built its inputs,
  # happened inside it (a lambda, a data-mask expression). They are kept, but
  # out of the main flow.
  .pl_mark_nested(s, rec$seq0, node$seq, parents, id)

  if (identical(spec$class, "read")) {
    path <- .pl_io_path(rec, spec, frame, orig)
    rec$path <- list(path)
    f <- .pl_file(s, path)
    f$read_by <- union(f$read_by, id)
    s$files[[f$key]] <- f
    node <- s$nodes[[id]]
    node$file <- f$id
    s$nodes[[id]] <- node
    s$io[[length(s$io) + 1L]] <- list(
      type = "read", op = spec$fn, node = id, file = f$id, stmt = s$stmt,
      script = s$script, nrow = node$nrow, ncol = node$ncol
    )
  }

  diag <- tryCatch(
    .pl_diagnose(s, spec, s$nodes[[id]], inputs, value, frame, rec, orig),
    error = function(e) {
      .pl_note(s, paste0("diagnostics failed for ", spec$fn, "()"), e)
      NULL
    }
  )
  node <- s$nodes[[id]]
  if (!is.null(diag)) node$diag <- diag
  if (length(rec$warnings)) node$warnings <- unique(rec$warnings)
  if (n_inputs > length(parents)) node$inputs_omitted <- n_inputs - length(parents)
  s$nodes[[id]] <- node
  invisible(NULL)
}

# The inputs of a call that takes its tables through `...` (bind_rows(),
# bind_cols()), in the order they were written.
#
# A table passed by name is read from where it lives. One written as an
# expression cannot be read back, but the tracked call that produced it has
# just finished and its result is waiting to be used, so the two are paired
# off in order. When the numbers do not agree (the expression was a plain
# subset, say, or returned a list of tables) nothing is paired: whatever is
# waiting is attached where the first such argument stands, and the step
# records that it does not know all of its inputs.
#
# Returns the parents the graph draws (at most `max_parents`), their roles,
# how many inputs there were, and what is known of every one of them: rows and
# column names, or NULL.
.pl_dots_parents <- function(s, rec) {
  slots <- .pl_dots_slots(rec)
  n <- length(slots)
  unread <- vapply(slots, is.null, logical(1L))
  limit <- s$opts$max_parents
  ids <- rep(NA_character_, n)
  known <- vector("list", n)
  for (k in which(!unread)) {
    known[[k]] <- list(nrow = nrow(slots[[k]]), names = names(slots[[k]]))
    if (k <= limit) ids[[k]] <- .pl_resolve(s, slots[[k]], rec = rec)
  }

  waiting <- setdiff(.pl_dangling(s, rec$seq0), ids)
  paired <- length(waiting) == sum(unread)
  extra <- character()
  if (paired) {
    for (j in seq_along(waiting)) {
      k <- which(unread)[[j]]
      node <- s$nodes[[waiting[[j]]]]
      known[[k]] <- list(nrow = node$nrow, names = node$col_names)
      if (k <= limit) ids[[k]] <- waiting[[j]]
    }
  } else {
    extra <- waiting
  }

  parents <- character()
  roles <- character()
  first <- if (any(unread)) which(unread)[[1L]] else n + 1L
  for (k in seq_len(n + 1L)) {
    if (k == first && length(extra)) {
      parents <- c(parents, extra)
      roles <- c(roles, rep("...", length(extra)))
    }
    if (k <= n && !is.na(ids[[k]])) {
      parents <- c(parents, ids[[k]])
      roles <- c(roles, paste0("..", k))
    }
  }
  # The same table given twice is two inputs, and is drawn as two.
  keep <- seq_along(parents) <= limit
  parents <- parents[keep]
  roles <- roles[keep]
  for (id in parents) assign(id, TRUE, envir = s$consumed)
  list(parents = parents, roles = roles, n = n, known = known,
       unread = if (paired) 0L else sum(unread))
}

.pl_count_op <- function(s, fn) {
  stmt <- s$stmts[[s$stmt]]
  stmt$op_counts[[fn]] <- (stmt$op_counts[[fn]] %||% 0L) + 1L
  s$stmts[[s$stmt]] <- stmt
  invisible(NULL)
}

# A statement that runs tracked verbs hundreds of times (a loop over files, a
# map over groups) is recorded as counts instead of nodes; the statement-level
# scan then describes its result as a single step.
.pl_overflow <- function(s) {
  stmt <- s$stmts[[s$stmt]]
  for (id in stmt$nodes) {
    node <- s$nodes[[id]]
    if (is.null(node)) next
    stmt$op_counts[[node$op]] <- (stmt$op_counts[[node$op]] %||% 0L) + 1L
    if (identical(s$addr[[node$addr]], id)) rm(list = node$addr, envir = s$addr)
    rm(list = id, envir = s$nodes)
  }
  stmt$nodes <- character()
  stmt$overflow <- TRUE
  s$stmts[[s$stmt]] <- stmt
  invisible(NULL)
}

.pl_mark_nested <- function(s, seq0, seq1, parents, owner) {
  if (seq1 - seq0 <= 1L) return(invisible(NULL))
  # Ancestors of the inputs, restricted to nodes created during this call.
  keep <- character()
  todo <- parents
  while (length(todo)) {
    id <- todo[[1L]]
    todo <- todo[-1L]
    node <- s$nodes[[id]]
    if (is.null(node) || node$seq <= seq0 || id %in% keep) next
    keep <- c(keep, id)
    todo <- c(todo, node$parents)
  }
  for (k in seq.int(seq0 + 1L, seq1 - 1L)) {
    id <- .pl_node_id(k)
    node <- s$nodes[[id]]
    if (is.null(node) || id %in% keep || !is.null(node$nested_in)) next
    node$nested_in <- owner
    s$nodes[[id]] <- node
  }
  invisible(NULL)
}


# -- Identity -----------------------------------------------------------------

.pl_col_addr <- function(df) {
  n <- length(df)
  out <- character(n)
  for (j in seq_len(n)) out[[j]] <- rlang::obj_address(.subset2(df, j))
  names(out) <- names(df)
  out
}

# Columns the audit leaves alone.
#
# readr (with `lazy = TRUE`) and vroom hand back columns that are still on
# file. A value is parsed when something asks for it, and the reader's warning
# about values it cannot parse is given then, once. Asking is the script's
# business. A column the audit read first would be parsed though the script
# may never use it, and a warning would be raised, or used up, that is the
# script's to hear, or never to hear. So the audit reads a column only once it
# is in memory, and says of the others that they were not read.
#
# Only the reader knows whether a column of its own is in memory. vroom says
# so in what vroom_str() prints. `vroom_str_()`, which that function calls for
# each column, returns the same text without printing it, some twenty times
# faster for a wide table, and is asked when it is there. Neither reads a
# value. A vector of the reader's that is on file is left alone wherever it
# is, and whatever the run has met before: as a column, as a column of a
# packed table, which is looked into here, or anywhere in a list (see
# .pl_holds_unread()).
#
# A column on file does not have to be a vector of the reader's any more. R
# keeps some of its own vectors in a form that holds another vector and reads
# it only when asked: the text as.character() makes of numbers, and the copy
# it makes when attributes are set on a vector that is shared. Made from a
# column on file, they are a column on file. What such a vector holds cannot
# be seen from R. So the first time one turns up, the reader's vectors are
# looked for wherever the script could have one (see .pl_look_for_reader()).
# In a run where there is one, met in a table or found then, every such
# vector is left alone, and so is any vector in a form the audit does not
# know to hold nothing. In a run where there is none they are read as they
# always were.
#
# NULL when no column is the reader's or is left alone, which is nearly
# always. Otherwise, for each column: `unread` is TRUE when it is left alone,
# `why` says what it is ("file": still on file, "held": in a form that may
# hold such a column, "inside": a table with such a column in it), and `guard`
# holds what stands in for its first and last value (see .pl_col_guard()).
# `addr` is the address of each column, when the caller has them.
.pl_lazy <- function(df, addr = NULL) {
  n <- length(df)
  if (!n) return(NULL)
  # Without the reader's package there is no column of the reader's.
  ask <- .pl_ask_reader()
  if (is.null(ask)) return(NULL)
  # Every table is asked this every time it is looked at, so it is asked
  # plainly: a loop, and no handler around what cannot fail.
  said <- character(n)
  packed <- FALSE
  for (j in seq_len(n)) {
    col <- .subset2(df, j)
    if (is.atomic(col)) said[[j]] <- ask(col) else if (is.data.frame(col)) packed <- TRUE
  }
  # A vector R holds in an alternative form is rare, and so is a packed table.
  altrep <- startsWith(said, "altrep:true")
  if (!packed && !any(altrep)) return(NULL)
  theirs <- altrep & startsWith(said, .pl_theirs)
  # And of those, few are the reader's or could hold one: a sequence is
  # neither, in any table.
  opaque <- altrep & !theirs & !.pl_holds_none(said)
  if (!packed && !any(theirs) && !any(opaque)) return(NULL)
  if (any(theirs)) .pl$lazy_met <- TRUE
  if (any(opaque) && !isTRUE(.pl$lazy_met)) {
    .pl_opaque_met(if (is.null(addr)) {
      vapply(which(opaque), function(j) rlang::obj_address(.subset2(df, j)), character(1L))
    } else {
      addr[opaque]
    }, df)
    # Read as they always were, which is all there is to say of most tables.
    if (!packed && !any(theirs) && !isTRUE(.pl$lazy_met)) return(NULL)
  }
  met <- isTRUE(.pl$lazy_met)
  why <- character(n)
  why[theirs & grepl("materialized:false", said, fixed = TRUE)] <- "file"
  if (met) why[opaque] <- "held"
  if (packed) {
    for (j in seq_len(n)) {
      col <- .subset2(df, j)
      if (is.data.frame(col) && any(.pl_lazy(col)$unread)) why[[j]] <- "inside"
    }
    # The first column of the reader's a run meets changes what is made of
    # the columns looked at before it, in this table too.
    if (!met && isTRUE(.pl$lazy_met)) return(.pl_lazy(df, addr))
  }
  unread <- nzchar(why)
  stands_in <- (unread | theirs) & altrep
  if (!any(unread) && !any(stands_in)) return(NULL)
  guard <- character(n)
  if (any(stands_in)) {
    # What the reader said, up to whether the vector is in memory.
    text <- said[stands_in]
    cut <- regexpr("\tmaterialized:", text, fixed = TRUE)
    text[cut > 0L] <- substr(text[cut > 0L], 1L, cut[cut > 0L] - 1L)
    guard[stands_in] <- paste0(.pl_unread_guard, text)
  }
  list(unread = unread, why = why, guard = guard)
}

# How what the reader says of a vector of its own begins.
.pl_theirs <- "altrep:true\ttype:vroom::"

# And of the forms R and arrow keep a vector in that hold no other vector: a
# sequence written as its ends, a file mapped into memory, an arrow array.
.pl_holds_nothing <- c("altrep:true\ttype:base::compact_", "altrep:true\ttype:base::mmap_",
                       "altrep:true\ttype:arrow::")

# TRUE where what the reader said is of such a form.
.pl_holds_none <- function(said) {
  startsWith(said, .pl_holds_nothing[[1L]]) | startsWith(said, .pl_holds_nothing[[2L]]) |
    startsWith(said, .pl_holds_nothing[[3L]])
}

# What a guard that read nothing begins with: no hash and no class does.
.pl_unread_guard <- "\001"

# TRUE for a vector that R or a reader keeps in a form that is, or may hold, a
# column on file. For where a value is only shown, and can as well not be.
.pl_kept_apart <- function(x) {
  ask <- .pl_ask_reader()
  if (is.null(ask) || !is.atomic(x) || is.null(x)) return(FALSE)
  if (!is.object(x) && length(x) > .Machine$integer.max) return(TRUE)
  said <- ask(x)
  startsWith(said, "altrep:true") && !.pl_holds_none(said)
}

# What the reader says of each element of the list `x` that is a vector, and
# what kind of thing each element is. A list is asked all at once: there may
# be a great many of them.
.pl_ask_all <- function(x, ask) {
  # Without its class, so that nothing of the list's own is called on it.
  x <- unclass(x)
  types <- vapply(x, typeof, character(1L), USE.NAMES = FALSE)
  vectors <- types %in% .pl_vector_types
  said <- if (any(vectors)) vapply(x[vectors], ask, character(1L), USE.NAMES = FALSE)
  list(x = x, types = types, said = said)
}

# The reader cannot measure a vector of more than 2^31 values, and fails when
# asked about one. Nothing it reads is that long. `ask` as it is fails there,
# and the whole of what was being looked through is asked again with this.
.pl_ask_with_care <- function(ask) {
  function(v) if (!is.object(v) && length(v) > .Machine$integer.max) "" else ask(v)
}

.pl_vector_types <- c("logical", "integer", "double", "complex", "character", "raw")
.pl_list_types <- c("list", "pairlist")

# TRUE when reading `x` could read a column still on file: `x` is one, or is
# in a form that may hold one, or is a list or a table with one somewhere in
# it. Every element of a list is asked, whatever the run has met before, so
# this is for the moment before a column would be read, not for every look at
# a table.
.pl_holds_unread <- function(x) {
  ask <- .pl_ask_reader()
  if (is.null(ask)) return(FALSE)
  opaque <- FALSE
  # What the reader said of some vectors: TRUE when one of them is left alone.
  left <- function(said) {
    said <- said[startsWith(said, "altrep:true")]
    if (!length(said)) return(FALSE)
    theirs <- startsWith(said, .pl_theirs)
    if (any(theirs)) {
      .pl$lazy_met <- TRUE
      if (any(grepl("materialized:false", said[theirs], fixed = TRUE))) return(TRUE)
    }
    if (!any(!theirs & !.pl_holds_none(said))) return(FALSE)
    opaque <<- TRUE
    isTRUE(.pl$lazy_met)
  }
  inside <- function(x, ask) {
    if (!is.list(x)) x <- list(x)
    all <- .pl_ask_all(x, ask)
    if (!is.null(all$said) && left(all$said)) return(TRUE)
    for (el in all$x[all$types %in% .pl_list_types]) if (inside(el, ask)) return(TRUE)
    FALSE
  }
  found <- tryCatch(inside(x, ask), error = function(e) inside(x, .pl_ask_with_care(ask)))
  if (found) return(TRUE)
  if (!opaque) return(FALSE)
  # A vector that may hold another was passed over while the run had met no
  # column of the reader's. It has since, further on in this list, or does
  # when the reader's vectors are looked for.
  if (!isTRUE(.pl$lazy_met)) .pl_opaque_met(rlang::obj_address(x), x)
  isTRUE(.pl$lazy_met)
}

# A vector in a form that may hold another has turned up in a run that has met
# no column of the reader's. Before it is read as it always was, the reader's
# vectors are looked for (see .pl_look_for_reader()). Looking takes a while,
# so each such vector is looked into once: what it holds was settled when it
# was made, and a vector of the reader's it could hold was there by then.
# `addr` is where they are, or the list they were found in, and `at` the table
# or list at hand. A table is asked this every time it is looked at, so it is
# asked plainly.
.pl_opaque_met <- function(addr, at) {
  cleared <- .pl$cleared
  if (is.null(cleared)) cleared <- .pl$cleared <- new.env(hash = TRUE, parent = emptyenv())
  known <- TRUE
  for (a in addr) {
    if (!exists(a, envir = cleared, inherits = FALSE)) {
      known <- FALSE
      break
    }
  }
  if (known) return(invisible(NULL))
  if (.pl_look_for_reader(at)) return(invisible(NULL))
  for (a in addr) assign(a, TRUE, envir = cleared)
  invisible(NULL)
}

# Look for a vector of the reader's wherever the script could have one: in
# the table or list at hand (`at`), in every variable of the environment the
# audit runs in and of every function that is running, in the tables and
# lists those hold, at any depth, and in the environments they hold, a few
# levels down. Finding one makes this a run that reads lazily, in which no
# vector that may hold a column on file is read. Asking reads nothing, and
# nothing is evaluated: a variable that is still a promise, or that runs code
# when it is read, is passed over.
#
# This is as far as R lets the audit see. A vector of the reader's that is in
# no variable, such as the result of a call the audit does not follow, used
# inside the expression that wraps it, is not found. TRUE when one was found,
# or when the search failed or was given up: what cannot be ruled out is
# taken to be there, and the audit notes why.
.pl_look_for_reader <- function(at = NULL) {
  if (isTRUE(.pl$lazy_met)) return(TRUE)
  s <- .pl$session
  frames <- sys.frames()
  # The audit's own functions hold its record of the run, which grows with
  # the run and has nothing of the script's but what is at hand.
  ns <- topenv()
  own <- vapply(seq_along(frames), function(i) {
    env <- environment(sys.function(i))
    !is.null(env) && identical(topenv(env), ns)
  }, logical(1L))
  ask <- .pl_ask_reader()
  found <- tryCatch(
    tryCatch(.pl_reader_about(s, frames, own, at, ask),
             error = function(e) .pl_reader_about(s, frames, own, at, .pl_ask_with_care(ask))),
    error = function(e) {
      if (!is.null(s)) .pl_note(s, "looking for columns still on file did not finish", e)
      TRUE
    }
  )
  if (found) .pl$lazy_met <- TRUE
  found
}

# How many vectors are asked before a search is given up.
.pl_look_limit <- 5e6

# A table, or a list of this many elements or more, that was looked through
# is kept, so that it is not looked through again (see .pl_reader_about()).
.pl_keep_from <- 256L

# `s` is the session, whose environment is looked through, `frames` those of
# the functions that are running, `own` which of them are the audit's, `at`
# what is at hand, and `ask` how the reader is asked.
#
# The tables among the variables, and a long list, take a while to look
# through, and would be looked through again at every search. So one that
# held nothing of the reader's is kept by the session (`s$looked`, by the name
# of its variable). While the audit holds it, R cannot change it in place: the
# script changing it makes a new table or list, which is a new object, and is
# looked through. So a variable that still holds the very object that was kept
# holds what was looked through, and its address is not that of another
# object that took its place. One with an environment or a function in it is
# not kept: those do change in place. Nothing kept is a table read lazily, or
# there would be no search. .pl_release_lists() drops what is kept once its
# variable holds something else, so that nothing the script has done with is
# kept from R past the statement that ran.
.pl_reader_about <- function(s, frames, own, at, ask) {
  if (is.null(ask)) return(FALSE)
  seen <- new.env(hash = TRUE, parent = emptyenv())
  first_time <- function(x) {
    key <- rlang::obj_address(x)
    if (exists(key, envir = seen, inherits = FALSE)) return(FALSE)
    assign(key, TRUE, envir = seen)
    TRUE
  }
  # Not to be looked through, from wherever they are reached.
  for (mine in c(list(s, .pl), frames[own])) if (is.environment(mine)) first_time(mine)
  asked <- 0
  changeable <- FALSE
  # `x` is a list. `depth` counts the environments it was reached through.
  walk <- function(x, depth) {
    all <- .pl_ask_all(x, ask)
    asked <<- asked + length(all$said)
    if (asked > .pl_look_limit) stop("too much to look through")
    if (length(all$said) && any(startsWith(all$said, .pl_theirs))) return(TRUE)
    types <- all$types
    for (el in all$x[types %in% .pl_list_types]) {
      # The same table is held by many variables and frames.
      if (first_time(el) && walk(el, depth)) return(TRUE)
    }
    for (el in all$x[types == "closure"]) {
      changeable <<- TRUE
      if (within(environment(el), depth + 1L)) return(TRUE)
    }
    for (el in all$x[types == "environment"]) {
      changeable <<- TRUE
      if (within(el, depth + 1L)) return(TRUE)
    }
    FALSE
  }
  # The ordinary variables of an environment, by name. Where a variable
  # cannot be told from a promise or from one that runs code, none is read.
  variables <- function(env) {
    nms <- ls(env, all.names = TRUE, sorted = FALSE)
    if (!length(nms)) return(list())
    plain <- !rlang::env_binding_are_lazy(env, nms) & !rlang::env_binding_are_active(env, nms)
    nms <- nms[plain]
    # All at once, which fails where a function has an argument it was not
    # given: that one has no value to look at, and the rest are had one by one.
    tryCatch(mget(nms, envir = env, inherits = FALSE), error = function(e) {
      values <- lapply(nms, function(nm) {
        tryCatch(get0(nm, envir = env, inherits = FALSE), error = function(e) NULL)
      })
      names(values) <- nms
      values
    })
  }
  within <- function(env, depth) {
    # A package has no data of the script's.
    if (depth > 3L || is.null(env) || isNamespace(env) || identical(env, baseenv()) ||
        identical(env, emptyenv()) || !is.null(attr(env, "name", exact = TRUE))) return(FALSE)
    if (!first_time(env)) return(FALSE)
    walk(variables(env), depth)
  }
  if (!is.null(at) && walk(list(at), 0L)) return(TRUE)
  env <- s$env
  if (is.environment(env) && first_time(env)) {
    values <- variables(env)
    long <- vapply(values, function(v) {
      is.data.frame(v) || (is.list(v) && !is.object(v) && length(v) >= .pl_keep_from)
    }, logical(1L))
    looked <- s$looked
    for (i in which(long)) {
      v <- values[[i]]
      nm <- names(values)[[i]]
      kept <- looked[[nm]]
      if (!is.null(kept) && identical(rlang::obj_address(kept), rlang::obj_address(v))) {
        first_time(v)
        next
      }
      changeable <- FALSE
      if (first_time(v) && walk(v, 0L)) return(TRUE)
      looked[nm] <- list(if (!changeable) v)
    }
    s$looked <- looked
    if (walk(values[!long], 0L)) return(TRUE)
  }
  for (frame in frames[!own]) {
    if (is.environment(frame) && within(frame, 0L)) return(TRUE)
  }
  FALSE
}

# Drop what a search kept (see .pl_reader_about()) whose variable is gone or
# holds something else by now: at the end of every statement.
.pl_release_lists <- function(s) {
  looked <- s$looked
  if (!length(looked)) return(invisible(NULL))
  env <- s$env
  nms <- names(looked)
  here <- nms %in% ls(env, all.names = TRUE, sorted = FALSE)
  keep <- logical(length(nms))
  if (any(here)) {
    # Read only where reading runs nothing.
    plain <- tryCatch(
      !rlang::env_binding_are_lazy(env, nms[here]) & !rlang::env_binding_are_active(env, nms[here]),
      error = function(e) logical(sum(here))
    )
    for (i in which(here)[plain]) {
      kept <- looked[[i]]
      keep[[i]] <- !is.null(kept) &&
        identical(rlang::obj_address(get0(nms[[i]], envir = env, inherits = FALSE)),
                  rlang::obj_address(kept))
    }
  }
  if (!all(keep)) s$looked <- looked[keep]
  invisible(NULL)
}

# How the reader is asked about one column: looked up once for the namespace
# that is loaded. `vroom_str_()` takes any vector and reads its header. What
# is printed in its place, should it be gone, is caught if it fails: a column
# nothing can be said of is taken to be in memory, as every column was before.
# NULL when the reader is not loaded, or offers neither.
.pl_ask_reader <- function() {
  if (!isNamespaceLoaded("vroom")) return(NULL)
  ns <- asNamespace("vroom")
  if (!identical(.pl$reader_ns, ns)) {
    ask <- get0("vroom_str_", envir = ns, mode = "function", inherits = FALSE)
    if (is.null(ask)) {
      printed <- tryCatch(getExportedValue("vroom", "vroom_str"), error = function(e) NULL)
      ask <- if (is.function(printed)) function(x) {
        tryCatch(paste(utils::capture.output(printed(x)), collapse = ""), error = function(e) "")
      }
    }
    .pl$reader_ask <- ask
    .pl$reader_ns <- ns
  }
  .pl$reader_ask
}

# TRUE for each column of `df` that is left alone (see .pl_lazy()), a list
# with a column on file somewhere in it included. A packed table is a list
# too, and can have such a list among its columns.
.pl_unread <- function(df) {
  lazy <- .pl_lazy(df)
  out <- if (is.null(lazy)) logical(length(df)) else lazy$unread
  # Without the reader's package there is nothing to ask of a list.
  if (is.null(.pl_ask_reader())) return(out)
  for (j in which(!out)) {
    col <- .subset2(df, j)
    if (is.list(col) && .pl_holds_unread(col)) out[[j]] <- TRUE
  }
  # A list that held the first vector of the reader's this run has met changes
  # what is made of the columns asked before it.
  if (is.null(lazy) && isTRUE(.pl$lazy_met)) {
    lazy <- .pl_lazy(df)
    if (!is.null(lazy)) out <- out | lazy$unread
  }
  out
}

# First and last value of each column: cheap evidence that an address still
# refers to the data it referred to when it was registered. A column of a
# lazy reader's, or one that is left alone, is not asked for a value (see
# .pl_lazy()): what the reader says of it stands in, the same before and after
# it is read into memory.
.pl_col_guard <- function(df, n, lazy = NULL) {
  k <- length(df)
  out <- character(k)
  idx <- if (n > 1L) c(1L, n) else seq_len(n)
  for (j in seq_len(k)) {
    if (!is.null(lazy) && nzchar(lazy[[j]])) {
      out[[j]] <- lazy[[j]]
      next
    }
    col <- .subset2(df, j)
    out[[j]] <- tryCatch({
      if (is.data.frame(col) || is.matrix(col) ||
          (is.list(col) && !inherits(col, "POSIXlt"))) {
        paste0(class(col)[[1L]], ":", NROW(col))
      } else {
        rlang::hash(list(length(col), col[idx]))
      }
    }, error = function(e) "?")
  }
  out
}

.pl_fp <- function(value) {
  n <- nrow(value)
  col_addr <- .pl_col_addr(value)
  lazy <- .pl_lazy(value, col_addr)
  list(
    addr      = rlang::obj_address(value),
    nrow      = n,
    col_addr  = col_addr,
    col_guard = .pl_col_guard(value, n, lazy$guard),
    # TRUE for each column that is left alone, and why. NULL when every one
    # can be read.
    unread    = if (any(lazy$unread)) lazy$unread,
    why       = if (any(lazy$unread)) lazy$why
  )
}

.pl_same <- function(node, fp) {
  identical(node$nrow, fp$nrow) &&
    identical(node$col_addr, fp$col_addr) &&
    .pl_guards_agree(node$col_guard, fp$col_guard)
}

# Two guards speak of the same data when they are equal. A guard that read
# nothing is no evidence against one that did: a column is guarded the one way
# while it is left alone and the other once it is read, and it is the same
# column.
.pl_guards_agree <- function(a, b) {
  if (identical(a, b)) return(TRUE)
  if (length(a) != length(b)) return(FALSE)
  differ <- a != b
  all(startsWith(a[differ], .pl_unread_guard) | startsWith(b[differ], .pl_unread_guard))
}

# The node already registered for this exact object, or NULL.
.pl_find <- function(s, fp) {
  id <- s$addr[[fp$addr]]
  if (is.null(id)) return(NULL)
  node <- s$nodes[[id]]
  if (is.null(node) || !.pl_same(node, fp)) return(NULL)
  id
}

# The node for an input value, adopting the value if it has not been seen.
.pl_resolve <- function(s, value, rec = NULL, hint = NULL) {
  fp <- .pl_fp(value)
  id <- .pl_find(s, fp)
  if (is.null(id)) {
    id <- .pl_adopt(s, value, fp, where = "input", rec = rec, hint = hint)
  } else if (isTRUE(s$unread_seen)) {
    .pl_revisit(s, id, value, fp)
  }
  assign(id, TRUE, envir = s$consumed)
  id
}

# The pipeline has come back to a table that was recorded while some of its
# columns were left alone (see .pl_lazy()). It is the same table, so what is
# in memory by now is examined as it would have been then, and what was put
# off for want of it is done: the profile of each such column, which every
# step that carries the very same column shares; the count of repeated rows;
# the check of a declared key; the count of what the reader could not parse.
# A column that is still left alone stays as it was.
.pl_revisit <- function(s, id, value, fp) {
  node <- s$nodes[[id]]
  if (is.null(node)) return(invisible(NULL))
  # Nothing has come into memory since the last look at it: nothing to do. A
  # list is asked again every time, since `fp` does not say what is in it.
  if (isTRUE(node$lazy) &&
      !(exists(id, envir = s$left, inherits = FALSE) && identical(fp$unread, s$left[[id]]))) {
    left <- FALSE
    deep <- FALSE
    for (j in seq_along(node$cols)) {
      cid <- node$cols[[j]]
      if (!identical(s$colprof[[cid]]$kind, "unread")) next
      col <- .subset2(value, j)
      if (!is.null(fp$unread) && fp$unread[[j]]) {
        left <- TRUE
        next
      }
      if (is.list(col) && .pl_holds_unread(col)) {
        left <- TRUE
        deep <- TRUE
        next
      }
      assign(cid, .pl_profile_read(s, col), envir = s$colprof)
      .pl_caught_up(s, fp$col_addr[[j]], cid)
    }
    if (deep) {
      if (exists(id, envir = s$left, inherits = FALSE)) rm(list = id, envir = s$left)
    } else {
      assign(id, fp$unread, envir = s$left)
    }
    if (!left) {
      node$lazy <- NULL
      if (isTRUE(node$rows_due)) {
        node$rows_due <- NULL
        node$dup_rows <- tryCatch(
          node$nrow - nrow(dplyr::distinct(dplyr::ungroup(value))),
          error = function(e) NULL
        )
      }
    }
    for (name in node$unread_keys) {
      check <- tryCatch(.pl_check_key(value, s$opts$keys[[name]]), error = function(e) NULL)
      if (is.null(check) || isTRUE(check$on_file)) next
      check$name <- name
      if (is.null(node$key)) node$key <- check else node$more_keys[[name]] <- check
      node$unread_keys <- setdiff(node$unread_keys, name)
    }
    if (!length(node$unread_keys)) node$unread_keys <- NULL
    s$nodes[[id]] <- node
  }
  # A table as its reader returned it has no column but the reader's own.
  .pl_recount_problems(s, id, left = !is.null(fp$unread))
  invisible(NULL)
}

# A profile was completed after the steps that carry its column were spoken
# of at the console. They are remembered, each with the name the column has
# there, for .pl_say() to say what is found of them now.
.pl_caught_up <- function(s, addr, cid) {
  if (!isTRUE(s$messages)) return(invisible(NULL))
  for (id in s$cols[[addr]]) {
    node <- s$nodes[[id]]
    at <- match(cid, node$cols)
    if (is.na(at)) next
    name <- (node$col_names %||% character(length(node$cols)))[[at]]
    s$caught_up[[id]] <- union(s$caught_up[[id]], name)
  }
  invisible(NULL)
}

# A reader that parses lazily has met only some of the values it cannot parse
# when the reading call returns: usually none, since nothing has been read.
# The count kept for that step is brought up to date by asking the reader what
# it has met so far, which reads nothing: whenever the pipeline comes back to
# the table, at the end of the statement that read it, and when the audit
# ends. The reader is asked through what it left on the table to be asked
# through, which the audit keeps: the table itself may be gone by then, read
# and used inside one expression. Once every column of the table is in memory
# the count is all there is, and is no longer said to be a count so far.
.pl_recount_problems <- function(s, id, left = NULL) {
  node <- s$nodes[[id]]
  if (!isTRUE(node$diag$problems_so_far)) return(invisible(NULL))
  n <- .pl_reader_problems(s$probs[[id]])
  # Every column in memory (`left` is FALSE), or examined since, which takes
  # it in memory: the reader has parsed every value.
  done <- if (is.null(left)) {
    !any(vapply(node$cols, function(cid) identical(s$colprof[[cid]]$kind, "unread"), logical(1L)))
  } else {
    !left
  }
  if (is.null(n) || (identical(n, node$diag$problems) && !done)) return(invisible(NULL))
  node$diag$problems <- n
  if (done) {
    node$diag$problems_so_far <- NULL
    s$probs[[id]] <- NULL
  }
  s$nodes[[id]] <- node
  invisible(NULL)
}

# How many values the reader has met so far that it could not parse, asked of
# what it left on a table for the purpose. NULL when it cannot be asked.
.pl_reader_problems <- function(left) {
  if (is.null(left) || !isNamespaceLoaded("vroom")) return(NULL)
  # problems() takes a table of the reader's and looks at nothing else of it.
  table <- structure(list(), class = c("tbl_df", "tbl", "data.frame"), problems = left)
  tryCatch(nrow(get("problems", asNamespace("vroom"))(table, lazy = TRUE)),
           error = function(e) NULL)
}

# Ordinary bindings only: promises and active bindings are never forced.
.pl_env_names <- function(env) {
  nms <- ls(env, all.names = FALSE)
  if (!length(nms)) return(nms)
  drop <- tryCatch(
    rlang::env_binding_are_lazy(env, nms) | rlang::env_binding_are_active(env, nms),
    error = function(e) rep(FALSE, length(nms))
  )
  nms[!drop]
}

# Top-level variable currently holding the object at `addr`, or NULL.
.pl_env_name <- function(s, addr) {
  env <- s$env
  for (nm in .pl_env_names(env)) {
    val <- get0(nm, envir = env, inherits = FALSE)
    if (is.data.frame(val) && identical(rlang::obj_address(val), addr)) return(nm)
  }
  NULL
}

# The node sharing the most column vectors with this object. Verbs that keep
# rows reuse the untouched columns, so a shared column is evidence of
# derivation even when the change happened outside the tracked functions
# (`df$x <- ...`, `names(df) <- ...`, `cbind()`, `as.data.frame()`).
.pl_overlap <- function(s, fp, prefer = NULL) {
  if (!length(fp$col_addr)) return(NULL)
  counts <- list()
  for (j in seq_along(fp$col_addr)) {
    for (id in s$cols[[fp$col_addr[[j]]]]) {
      node <- s$nodes[[id]]
      if (is.null(node) || !identical(node$nrow, fp$nrow)) next
      k <- match(fp$col_addr[[j]], node$col_addr)
      if (is.na(k) || !.pl_guards_agree(node$col_guard[[k]], fp$col_guard[[j]])) next
      counts[[id]] <- (counts[[id]] %||% 0L) + 1L
    }
  }
  if (!length(counts)) return(NULL)
  n <- unlist(counts)
  best <- names(n)[n == max(n)]
  if (!is.null(prefer) && prefer %in% best) return(prefer)
  # Closest in shape first, then the most recent.
  width <- vapply(best, function(id) length(s$nodes[[id]]$col_addr), integer(1L))
  best <- best[width == min(width)]
  seqs <- vapply(best, function(id) s$nodes[[id]]$seq, integer(1L))
  best[[which.max(seqs)]]
}

# Unbound, unconsumed nodes created after `seq0`: results still in flight.
.pl_dangling <- function(s, seq0) {
  out <- character()
  if (s$node_seq <= seq0) return(out)
  for (k in seq.int(seq0 + 1L, s$node_seq)) {
    id <- .pl_node_id(k)
    node <- s$nodes[[id]]
    if (is.null(node) || !is.null(node$name) || !is.null(node$nested_in)) next
    if (!exists(id, envir = s$consumed, inherits = FALSE)) out <- c(out, id)
  }
  out
}

# Name of the outermost meaningful function in an expression.
.pl_head_name <- function(expr) {
  while (is.call(expr)) {
    nm <- .audit_call_name(expr[[1L]])
    pipe <- nm %in% c("%>%", "|>", "%<>%", "%T>%")
    # `f(x)$part` and `(f(x))` are about f, not about `$` or `(`.
    through <- nm %in% c("(", "{", "invisible", "$", "[[", "[", "@")
    if (nzchar(nm) && !pipe && !through) return(nm)
    if (length(expr) < 2L) break
    expr <- if (pipe && length(expr) >= 3L) expr[[3L]] else expr[[2L]]
  }
  NULL
}

# Create a node for a data frame the hooks did not produce.
#   where = "input": met as the input of a tracked call
#   where = "stmt" : found bound to `name` after a statement
.pl_adopt <- function(s, value, fp, where, rec = NULL, hint = NULL,
                      name = NULL, target = NULL, static = character()) {
  if (is.null(name)) name <- .pl_env_name(s, fp$addr)
  prev <- if (!is.null(name)) s$bound[[name]] else NULL
  if (!is.null(prev) && is.null(s$nodes[[prev]])) prev <- NULL
  seq0 <- if (identical(where, "input")) rec$seq0 else s$stmts[[s$stmt]]$seq0

  parents <- character()
  class <- "source"
  over <- .pl_overlap(s, fp, prefer = prev)
  if (!is.null(over)) {
    parents <- over
    class <- if (identical(over, prev)) "modify" else "untracked"
  } else if (!is.null(prev)) {
    parents <- prev
    class <- "modify"
  } else if (!(identical(where, "input") && !is.null(name))) {
    # A value nothing accounts for was most likely made from the results still
    # in flight: `head(filter(df), 3)`. Not so an input that a variable holds:
    # it was there before the call began evaluating its arguments.
    dangling <- .pl_dangling(s, seq0)
    if (length(dangling)) {
      parents <- dangling
      class <- "untracked"
    }
  }
  # Data frames named in the expression that produced this value. These are
  # references rather than inputs: the value may only borrow a column or a key.
  if (identical(where, "input") && is.call(hint)) {
    static <- .pl_refs(s, .audit_value_symbols(hint), rec$caller)
  }
  static <- setdiff(static, parents)
  roles <- c(rep("x", length(parents)), rep("ref", length(static)))
  if (length(static)) {
    parents <- c(parents, static)
    if (identical(class, "source")) class <- "untracked"
  }

  how <- NULL
  label <- NULL
  if (identical(where, "stmt") && !is.null(target)) {
    how <- if (isTRUE(target$inplace)) "assign" else .pl_head_name(target$value)
    label <- target$label
  } else if (identical(where, "input") && is.call(hint)) {
    how <- .pl_head_name(hint)
  }
  if (identical(class, "source")) {
    op <- how %||% "source"
    label <- label %||% (if (is.null(how)) "created outside tracked functions"
                         else paste0(how, "()"))
  } else {
    op <- how %||% class
    label <- label %||% (if (is.null(how)) "changed outside tracked functions"
                         else paste0(how, "()"))
  }

  for (p in parents) assign(p, TRUE, envir = s$consumed)
  node <- .pl_add_node(
    s, value, fp = fp, op = op, class = class, pkg = NA_character_,
    parents = parents, roles = roles,
    label = label, call = label, duration = 0
  )
  if (!is.null(name) && identical(where, "input")) .pl_bind(s, name, node$id, value)
  node$id
}

# The tables an expression names, each found where the expression was written
# and recognised by the object the name holds there. Inside a helper, an
# argument can share its name with a table of the script and hold another.
.pl_refs <- function(s, syms, env) {
  if (!is.environment(env)) return(character())
  out <- character()
  for (sym in syms) {
    value <- .pl_safe_value(as.name(sym), env)
    if (!is.data.frame(value)) next
    id <- .pl_find(s, .pl_fp(value))
    if (!is.null(id)) out <- c(out, id)
  }
  unique(out)
}

.pl_bind <- function(s, name, id, value = NULL) {
  node <- s$nodes[[id]]
  if (is.null(node)) return(invisible(NULL))
  if (is.null(node$name)) {
    v <- (s$versions[[name]] %||% 0L) + 1L
    s$versions[[name]] <- v
    node$name <- name
    node$version <- v
  } else if (!identical(node$name, name)) {
    node$aliases <- union(node$aliases, name)
  }
  # A key is declared for a name, and one table can go by several names
  # (`y <- x`), each with a key of its own to check.
  keys <- s$opts$keys[[name]]
  checked <- c(node$key$name, names(node$more_keys))
  if (!is.null(keys) && is.data.frame(value) && !name %in% checked) {
    check <- tryCatch(.pl_check_key(value, keys), error = function(e) NULL)
    if (isTRUE(check$on_file)) {
      # Not checked, and said so where the audit lists what it could not see.
      # (Not a name that `node$key` could be taken for.)
      node$unread_keys <- union(node$unread_keys, name)
    } else if (!is.null(check)) {
      check$name <- name
      if (is.null(node$key)) node$key <- check else node$more_keys[[name]] <- check
    }
  }
  s$nodes[[id]] <- node
  s$bound[[name]] <- id
  invisible(NULL)
}

# Does the declared key identify every row of this table?
.pl_check_key <- function(value, keys) {
  out <- list(columns = keys)
  absent <- setdiff(keys, names(value))
  if (length(absent)) {
    out$absent <- absent
    out$valid <- FALSE
    return(out)
  }
  # A key in a column still on file cannot be checked without reading the
  # column, which is left to the script (see .pl_lazy()).
  if (any(.pl_unread(value)[match(keys, names(value))])) {
    out$on_file <- TRUE
    return(out)
  }
  profile <- .key_profile(value, keys)
  out$valid <- isTRUE(profile$is_pk)
  out$duplicates <- profile$n_dup_combos
  out$dup_rows <- nrow(value) - nrow(profile$unique_keys)
  out$missing <- names(profile$na_in_keys)[profile$na_in_keys]
  out
}

# Append a node, profile its table, and register its identity.
.pl_add_node <- function(s, value, op, class, pkg, parents, roles, label, call,
                         duration, fp = NULL) {
  if (is.null(fp)) fp <- .pl_fp(value)
  s$node_seq <- s$node_seq + 1L
  id <- .pl_node_id(s$node_seq)

  prof <- .pl_profile(s, value, fp, parents)
  node <- list(
    id = id, seq = s$node_seq, op = op, class = class, pkg = pkg,
    label = label, call = call,
    parents = parents, roles = roles,
    stmt = s$stmt, script = s$script,
    name = NULL, version = NULL, aliases = NULL,
    nrow = fp$nrow, ncol = length(fp$col_addr),
    cols = prof$cols, col_names = names(fp$col_addr),
    n_na = prof$n_na, groups = prof$groups, tbl_class = prof$tbl_class,
    addr = fp$addr, col_addr = fp$col_addr, col_guard = fp$col_guard,
    duration = duration, diag = NULL, nested_in = NULL, terminal = FALSE,
    sink = NULL, file = NULL, changes = NULL
  )
  # Some column was left alone: what that put off is done when the pipeline
  # comes back to the table; see .pl_revisit().
  if (prof$lazy) node$lazy <- TRUE
  if (length(parents)) {
    node$changes <- .pl_changes(s, s$nodes[[parents[[1L]]]], node)
  }
  # Tables that enter the pipeline are checked once for repeated rows, which
  # takes every value of every column: not while one is left alone.
  if (class %in% c("read", "source", "collect") && node$nrow > 1L &&
      as.double(node$nrow) * node$ncol <= s$opts$dup_cells) {
    if (prof$lazy) {
      node$rows_due <- TRUE
    } else {
      node$dup_rows <- tryCatch(
        node$nrow - nrow(dplyr::distinct(dplyr::ungroup(value))),
        error = function(e) NULL
      )
    }
  }

  # A verb that returns its input untouched must not take over the input's
  # registration, or later uses of the variable would link to the wrong node.
  if (is.null(.pl_find(s, fp))) assign(fp$addr, id, envir = s$addr)
  s$nodes[[id]] <- node
  for (a in unique(fp$col_addr)) {
    assign(a, c(s$cols[[a]], id), envir = s$cols)
  }
  for (p in unique(parents)) {
    assign(p, c(s$children[[p]], id), envir = s$children)
  }

  stmt <- s$stmts[[s$stmt]]
  stmt$nodes <- c(stmt$nodes, id)
  s$stmts[[s$stmt]] <- stmt
  node
}


# -- Statements ---------------------------------------------------------------

# Statements nest when a script sources another script, hence the stack.
#
# Opening and closing a statement is work of the audit's own, done between
# the statements of a script and, for a script run from another, in the
# middle of one. What it warns about is kept from the script; see
# .pl_own_code().
.pl_stmt_begin <- function(s, expr = NULL, code = NULL, line1 = NA_integer_,
                           line2 = NA_integer_, calls = NULL) {
  invisible(.pl_own_code(s, "warning at the start of a statement",
                         .pl_stmt_open(s, expr, code, line1, line2, calls)))
}

.pl_stmt_end <- function(s, expr = NULL) {
  invisible(.pl_own_code(s, "warning at the end of a statement", .pl_stmt_close(s, expr)))
}

.pl_stmt_open <- function(s, expr = NULL, code = NULL, line1 = NA_integer_,
                          line2 = NA_integer_, calls = NULL) {
  # Nothing has run since the last statement ended, so nothing was missed.
  if (identical(.pl$session, s)) tryCatch(.pl_reseat_shims(), error = function(e) NULL)
  s$stmt_seq <- s$stmt_seq + 1L
  id <- paste0("s", s$stmt_seq)
  s$stmts[[id]] <- list(
    id = id, seq = s$stmt_seq, script = s$script, expr = expr,
    # The lines of a script are text from outside; see .pl_valid_text().
    code = .pl_valid_text(code) %||%
      (if (is.null(expr)) NA_character_ else .pl_deparse(expr, 2000L)),
    line1 = line1, line2 = line2,
    seq0 = s$node_seq, nodes = character(), op_counts = list(),
    overflow = FALSE, bound_before = s$bound,
    t0 = .pl_now(), duration = NA_real_,
    warnings = character(), n_warnings = 0L, error = NULL,
    assigned = character(), calls = calls
  )
  s$stmt_stack <- c(s$stmt_stack, id)
  s$stmt <- id
  invisible(id)
}

.pl_stmt_close <- function(s, expr = NULL) {
  id <- s$stmt
  if (is.null(id)) return(invisible(NULL))
  stmt <- s$stmts[[id]]
  if (!is.null(expr) && is.null(stmt$expr)) {
    stmt$expr <- expr
    stmt$code <- .pl_deparse(expr, 2000L)
  }
  stmt$duration <- .pl_now() - stmt$t0
  s$stmts[[id]] <- stmt

  was_paused <- s$paused
  s$paused <- TRUE
  t1 <- .pl_now()
  .pl_keep_seed(tryCatch(.pl_scan(s), error = function(e) {
    .pl_note(s, "statement scan failed", e)
  }))
  .pl_keep_seed(tryCatch(.pl_after_stmt(s, id), error = function(e) {
    .pl_note(s, "statement follow-up failed", e)
  }))
  s$overhead <- s$overhead + (.pl_now() - t1)
  s$paused <- was_paused

  s$stmt_stack <- utils::head(s$stmt_stack, -1L)
  s$stmt <- if (length(s$stmt_stack)) s$stmt_stack[[length(s$stmt_stack)]] else NULL
  invisible(id)
}

# Once a statement is reconciled: make sure the shims are still on top of the
# search path, and say what the statement did if messages are on.
.pl_after_stmt <- function(s, sid) {
  # A table read lazily and used inside the statement is gone by now, and
  # what its reader met while it was used is counted here.
  for (id in intersect(s$stmts[[sid]]$nodes, names(s$probs))) .pl_recount_problems(s, id)
  if (identical(.pl$session, s)) {
    masked <- .pl_reseat_shims()
    if (length(masked)) {
      s$displaced[[length(s$displaced) + 1L]] <- list(stmt = sid, masked = masked)
    }
  }
  if (isTRUE(s$messages)) .pl_say(s, sid)
  invisible(NULL)
}

# Bind variable names to nodes and adopt whatever the hooks did not see.
.pl_scan <- function(s) {
  sid  <- s$stmt
  stmt <- s$stmts[[sid]]
  env  <- s$env
  expr <- stmt$expr
  tg   <- if (is.null(expr)) NULL else .audit_assign_targets(expr)

  static <- character()
  if (!is.null(tg) && !is.null(tg$value)) {
    syms <- .audit_value_symbols(tg$value)
    before <- stmt$bound_before
    static <- unique(unlist(before[intersect(syms, names(before))],
                            use.names = FALSE))
    static <- static[vapply(static, function(id) !is.null(s$nodes[[id]]),
                            logical(1L))]
  }

  .pl_release_lists(s)
  live <- character()
  for (nm in .pl_env_names(env)) {
    value <- get0(nm, envir = env, inherits = FALSE)
    if (!is.data.frame(value)) next
    live <- c(live, nm)
    addr <- rlang::obj_address(value)
    cur <- s$bound[[nm]]
    # Present before auditing started and still the same object.
    if (is.null(cur) && identical(s$seen[[nm]], addr)) next
    fp <- .pl_fp(value)
    if (!is.null(cur)) {
      node <- s$nodes[[cur]]
      if (!is.null(node) && identical(node$addr, addr) && .pl_same(node, fp)) {
        if (isTRUE(s$unread_seen)) .pl_revisit(s, cur, value, fp)
        next
      }
    }

    # Prefer a node this statement produced for exactly this object.
    id <- NULL
    for (cand in rev(s$stmts[[sid]]$nodes)) {
      node <- s$nodes[[cand]]
      if (!is.null(node) && identical(node$addr, fp$addr) && .pl_same(node, fp)) {
        id <- cand
        break
      }
    }
    if (is.null(id)) id <- .pl_find(s, fp)
    if (!is.null(id) && isTRUE(s$unread_seen)) .pl_revisit(s, id, value, fp)
    if (is.null(id)) {
      is_target <- !is.null(tg) && nm %in% tg$targets
      target <- list(
        inplace = is_target && isTRUE(tg$inplace),
        value = if (is_target) tg$value else NULL,
        label = .pl_stmt_label(expr, tg, is_target, s$stmts[[sid]])
      )
      id <- .pl_adopt(s, value, fp, where = "stmt", name = nm, target = target,
                      static = if (is_target) static else character())
    }
    .pl_bind(s, nm, id, value)
    stmt <- s$stmts[[sid]]
    stmt$assigned <- union(stmt$assigned, nm)
    s$stmts[[sid]] <- stmt
  }

  gone <- setdiff(names(s$bound), live)
  if (length(gone)) s$bound[gone] <- NULL
  s$seen <- s$seen[intersect(names(s$seen), live)]

  .pl_locate_calls(s, sid)

  # Results that were neither assigned nor passed on: printed, plotted,
  # modelled, or simply discarded.
  sink <- .pl_sink_name(expr)
  for (id in s$stmts[[sid]]$nodes) {
    node <- s$nodes[[id]]
    if (is.null(node) || !is.null(node$name) || !is.null(node$nested_in)) next
    if (!exists(id, envir = s$consumed, inherits = FALSE)) {
      node$terminal <- TRUE
      node$sink <- sink
      s$nodes[[id]] <- node
    }
  }
  invisible(NULL)
}

# Give each step the line its verb is written on. The parser says where every
# function call in a statement sits; a verb used once in the statement, and
# recorded once, can be placed without guessing.
.pl_locate_calls <- function(s, sid) {
  stmt <- s$stmts[[sid]]
  calls <- stmt$calls
  if (is.null(calls) || !length(calls$text)) return(invisible(NULL))
  ops <- vapply(stmt$nodes, function(id) s$nodes[[id]]$op %||% "", character(1L))
  for (id in stmt$nodes) {
    node <- s$nodes[[id]]
    if (is.null(node) || !is.null(node$line)) next
    at <- which(calls$text == node$op)
    if (length(at) == 1L && sum(ops == node$op) == 1L) {
      node$line <- calls$line[[at]]
      s$nodes[[id]] <- node
    }
  }
  invisible(NULL)
}

# Short description of a statement-level step, for nodes without a verb.
.pl_stmt_label <- function(expr, tg, is_target, stmt) {
  if (isTRUE(stmt$overflow) && length(stmt$op_counts)) {
    counts <- unlist(stmt$op_counts)
    counts <- counts[order(-counts)]
    shown <- utils::head(counts, 4L)
    return(paste0(
      "repeated calls: ",
      paste0(format(shown, big.mark = ",", trim = TRUE), "\u00d7 ", names(shown),
             collapse = ", "),
      if (length(counts) > 4L) ", \u2026" else ""
    ))
  }
  if (is.null(tg) || !is_target) {
    head <- .pl_head_name(expr)
    return(if (is.null(head)) NULL else paste0(head, "()"))
  }
  if (isTRUE(tg$inplace) && is.call(expr) && length(expr) >= 3L) {
    return(paste0(.pl_deparse(expr[[2L]], 80L), " <- \u2026"))
  }
  head <- .pl_head_name(tg$value)
  if (!is.null(head)) return(paste0(head, "()"))
  if (is.null(tg$value)) NULL else .pl_deparse(tg$value, 70L)
}

# What consumed an unassigned result, when the statement makes it obvious.
.pl_sink_name <- function(expr) {
  if (is.null(expr)) return(NULL)
  fns <- tryCatch(all.names(expr, functions = TRUE, unique = TRUE),
                  error = function(e) character())
  known <- c("ggplot", "qplot", "plot", "hist", "boxplot", "barplot", "lm",
             "glm", "lmer", "feols", "t.test", "cor", "print", "View", "glimpse",
             "summary", "head", "kable", "gt", "datatable", "flextable", "nrow",
             "stopifnot", "expect_equal", "skim")
  hit <- intersect(known, fns)
  if (length(hit)) hit[[1L]] else NULL
}


# -- Input / output -----------------------------------------------------------

# What a reader or writer was pointed at, as the audit records it.
#
# Only a file path or a URL names something that can be recognised when it
# comes up again, and only those get a `key`. Data handed over in the call, a
# connection, the console: each is a source of its own, with no key and a
# placeholder to show. Their content is never kept, and two of them are never
# taken for the same file because they happen to be the same kind of thing.
.pl_path_info <- function(path) {
  other <- function(display, kind = "other") list(key = NULL, display = display, kind = kind)
  if (inherits(path, "tidyaudit_source")) {
    return(other(if (identical(path$kind, "command")) "<command>" else "<inline data>",
                 path$kind))
  }
  # readr and its relatives read `I()`, raw bytes and any text holding a line
  # break as the data itself; no file is named by text with a line break in it.
  if (is.raw(path) || inherits(path, "AsIs") ||
      (is.character(path) && any(grepl("[\r\n]", path)))) {
    return(other("<inline data>", "inline"))
  }
  if (!is.character(path) || length(path) != 1L || is.na(path)) {
    return(other(paste0("<", class(path)[[1L]], ">")))
  }
  # An empty name is how base writers are told to print.
  if (!nzchar(path)) return(other("<console>"))
  if (grepl("^(https?|ftp|s3|gs)://", path)) {
    return(list(key = path, display = path, kind = "url"))
  }
  norm <- tryCatch(normalizePath(path, winslash = "/", mustWork = FALSE),
                   error = function(e) path)
  list(key = norm, display = path, kind = "file")
}

.pl_file <- function(s, path) {
  info <- .pl_path_info(path)
  f <- if (is.null(info$key)) NULL else s$files[[info$key]]
  if (is.null(f)) {
    id <- paste0("f", length(s$files) + 1L)
    f <- list(id = id, key = info$key %||% paste0("<", id, ">"),
              display = info$display, kind = info$kind,
              read_by = character(), written_by = character(),
              size = NA_real_, mtime = NA_character_)
  }
  if (identical(info$kind, "file") && file.exists(f$key)) {
    fi <- file.info(f$key)
    f$size <- fi$size
    f$mtime <- format(fi$mtime, "%Y-%m-%d %H:%M:%S")
  }
  s$files[[f$key]] <- f
  f
}

# The table a writer was given: the node that stands for it and its size, or
# NULL when it was given something else.
#
# Usually the writer's frame still holds it. Some writers turn their input
# into something of their own as they go (arrow makes a Table of it), and then
# it is found the way it was passed: in the variable the call names, or, when
# the call wraps a tracked verb, in the result that verb has just left waiting.
.pl_written <- function(s, rec, spec, frame, orig) {
  expr <- .pl_arg_expr(rec, orig, spec$data)
  value <- .pl_frame_get(frame, spec$data)
  if (!is.data.frame(value) && is.symbol(expr) && is.environment(rec$caller)) {
    value <- .pl_safe_value(expr, rec$caller)
  }
  if (is.data.frame(value)) {
    id <- .pl_resolve(s, value, rec = rec, hint = expr)
    return(list(id = id, nrow = nrow(value), ncol = ncol(value)))
  }
  waiting <- .pl_dangling(s, rec$seq0)
  if (length(waiting) != 1L) return(NULL)
  # The call has to be the verb's own, at the end of a pipe or in parentheses
  # at most: `filter(d, x)$col` hands on a column, not the table.
  verb <- expr
  while (is.call(verb) && length(verb) >= 2L &&
         .audit_call_name(verb[[1L]]) %in% c("(", "%>%", "|>")) {
    verb <- verb[[length(verb)]]
  }
  node <- s$nodes[[waiting]]
  if (!is.call(verb) || !identical(.audit_call_name(verb[[1L]]), node$op)) return(NULL)
  assign(waiting, TRUE, envir = s$consumed)
  list(id = waiting, nrow = node$nrow, ncol = node$ncol)
}

.pl_record_write <- function(s, rec, spec, frame, orig) {
  written <- .pl_written(s, rec, spec, frame, orig)
  if (is.null(written)) return(invisible(NULL))
  path <- .pl_io_path(rec, spec, frame, orig)
  # Was this path an input before this write? (checked before the file record
  # is refreshed, and regardless of which script read it)
  info <- .pl_path_info(path)
  known <- if (is.null(info$key)) NULL else s$files[[info$key]]
  overwrote <- !is.null(known) && length(known$read_by) > 0L

  id <- written$id
  f <- .pl_file(s, path)
  f$written_by <- union(f$written_by, id)
  s$files[[f$key]] <- f
  s$io[[length(s$io) + 1L]] <- list(
    type = "write", op = spec$fn, node = id, file = f$id, stmt = s$stmt,
    script = s$script, nrow = written$nrow, ncol = written$ncol,
    overwrote_input = overwrote,
    # Adding to a file keeps what was in it; anything else replaces it.
    append = isTRUE(.pl_frame_get(frame, "append"))
  )
  invisible(NULL)
}
