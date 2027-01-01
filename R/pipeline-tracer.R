# Pipeline audit: the tracer.
#
# Turns intercepted calls into a graph. Every node is one table state: the
# result of a verb, a file read, or a data frame that appeared or changed
# outside the tracked functions. Edges run from the tables a state was built
# from.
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
#      which is what makes untracked code (base R, other packages) show up. What
#      such a table was made from is noted line by line in a loop or another
#      block, where most of it is gone by the end (pipeline-lines.R).

.pl_now <- function() as.numeric(Sys.time())

.pl_new_session <- function(name, mode, env, opts) {
  s <- new.env(parent = emptyenv())
  # A copy, for the reason given at .pl_col_names().
  s$name       <- name[seq_along(name)]
  s$mode       <- mode
  s$env        <- env
  s$opts       <- opts
  s$started    <- Sys.time()
  # Where the run began, for the comparison with one that began elsewhere.
  s$dir        <- tryCatch(normalizePath(getwd(), winslash = "/"), error = function(e) NULL)
  s$t0         <- .pl_now()
  s$nodes      <- new.env(hash = TRUE, parent = emptyenv())
  s$node_seq   <- 0L
  s$colprof    <- new.env(hash = TRUE, parent = emptyenv())
  # A column that was not in memory when its table was looked at, and has
  # been examined since: the id of its first profile, to the id of the later.
  s$late       <- new.env(hash = TRUE, parent = emptyenv())
  s$col_seq    <- 0L
  s$addr       <- new.env(hash = TRUE, parent = emptyenv())
  s$cols       <- new.env(hash = TRUE, parent = emptyenv())
  # The deferred columns met so far, by where they live, and how many got a
  # number: see .pl_stamp().
  s$stamps     <- new.env(hash = TRUE, parent = emptyenv())
  s$stamp_seq  <- 0L
  # By the step that made a table, the steps that handed it on as it was when
  # more of it was in memory.
  s$handed_on  <- list()
  s$consumed   <- new.env(hash = TRUE, parent = emptyenv())
  # Tables that a function of the script made and wrote to a file. What they were
  # made from is said where the result of that function goes.
  s$unplaced   <- character()
  # What variables, and tables in lists, were made from, and what the functions
  # of the script name: see pipeline-lines.R.
  s$made       <- list()
  s$items      <- list()
  s$words      <- list()
  s$bound      <- list()
  s$versions   <- list()
  s$seen       <- list()
  # The variables that held a table which is not followed when the last
  # statement ended.
  s$lost       <- character()
  s$stack      <- list()
  s$stopped    <- list()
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
  # status the script called quit() with, whether that could be read, and the
  # message of an error that nothing handled (kept only where R reports
  # statements as they complete). `closing` once R is on its way out, when
  # packages have let go of what they made.
  s$exit       <- NULL
  s$exit_unread <- FALSE
  s$top_error  <- NULL
  s$closing    <- FALSE
  # Parent id -> ids of the nodes built from it, kept as nodes are added.
  s$children   <- new.env(hash = TRUE, parent = emptyenv())
  # Calls that returned a table which is not a data frame (a database query,
  # an arrow or dtplyr object), and statements during which something masked
  # the shims: both are gaps the report has to own up to.
  s$foreign    <- list()
  s$foreign_n  <- 0L
  s$displaced  <- list()
  # Tables whose own names or attributes were not in memory, so that nothing
  # of them could be read (see .pl_followable()), and where each was met.
  s$unreadable <- list()
  s$unreadable_at <- list()
  # What a reader that parses lazily left on a table to be asked about its
  # parsing problems, by node (see .pl_met_problems()).
  s$probs      <- list()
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
# One kind of warning raised there is not the audit's to keep. A reader that
# parses a column only when it is first read (readr with `lazy = TRUE`, vroom)
# puts its warning about what it could not parse off until then, and gives it
# once, to whoever reads first. The audit is never to be that reader: it reads
# nothing that is not in memory (pipeline-gate.R), so it parses nothing and
# raises no such warning. Should one be raised here all the same, the audit
# has read what it should not have. The warning is the script's then: kept as
# a note, it would never reach a script that may be waiting for it to reject
# the data. So it is let through, untouched, to the script's handlers, to the
# record of the statement that is running, and to whatever the session makes
# of warnings, and the audit notes what it did.
.pl_own_code <- function(s, what, expr) {
  withCallingHandlers(expr, warning = function(w) {
    if (.pl_put_off(w)) {
      if (!.pl_read_too_much %in% s$notes) .pl_note(s, .pl_read_too_much)
      return(invisible(NULL))
    }
    if (!.pl_note_text(s, what, w) %in% s$notes) .pl_note(s, what, w)
    tryInvokeRestart("muffleWarning")
  })
}

.pl_read_too_much <- paste(
  "the audit read a value that was not in memory, and its reader's warning",
  "was passed on to the script"
)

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
    # The readers of readr hand their path on to vroom::vroom(): see .pl_reader_colon().
    spec <- .pl_specs[[key]]
    if (spec$class == "read" && spec$pkg == "readr") assign("::", .pl_reader_colon, envir = frame)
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
  # A reader or writer that another one calls from its own body is an implementation
  # detail, but such a reader knows the path. One that runs while another is open only
  # because R evaluates arguments late is not: in `readRDS(f) |> filter(...) |>
  # saveRDS(f)` the file is read after saveRDS() has been entered.
  if (.pl_is_io(key)) {
    for (k in seq_along(s$stack)) {
      if (identical(rec$caller, s$stack[[k]]$frame) && .pl_is_io(s$stack[[k]]$key)) {
        s$stack[[k]]$listed <- .pl_listed_path(.pl_frame_get(frame, .pl_specs[[key]]$path))
        return(invisible(NULL))
      }
    }
  }
  # What a call returned is asked for its class only if the class is in
  # memory, here and below (.pl_is_df()).
  if (.pl_is_missing(value)) {
    .pl_abandon(s, rec$seq0)
    .pl_read_stopped(s, rec)
    return(invisible(NULL))
  }

  # A call that did not return a data frame needs nothing more: a set
  # operation on two vectors, a reader handing back a model. One that returned
  # some other kind of table (a database query, an arrow or dtplyr object) is
  # counted, so the report can say those steps were not examined.
  if (!.pl_any_table(value)) {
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
  } else if (!identical(.pl_specs[[key]]$class, "write") &&
             !.pl_followable(s, value, paste0("the result of ", .pl_specs[[key]]$fn, "()"))) {
    # A table of which nothing can be read is put on record, and not followed.
    if (i > 1L) {
      s$stack[[i - 1L]]$child <- s$stack[[i - 1L]]$child + (.pl_now() - rec$t0)
    }
    return(invisible(NULL))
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

# A read that stopped leaves no table and so no step, as when a script handles
# the warning of its reader. The file is kept: what another run found in its
# data was not looked for in this one (.pl_answer()).
.pl_read_stopped <- function(s, rec) {
  spec <- .pl_specs[[rec$key]]
  orig <- .pl$shims[[rec$key]]$orig
  if (!identical(spec$class, "read") || is.null(orig)) return(invisible(NULL))
  file <- tryCatch({
    rec$call <- .pl_taken_expr(rec$call)
    .pl_path_info(.pl_io_path(rec, spec, rec$frame, orig))
  }, error = function(e) NULL)
  if (!is.null(file)) s$stopped[[length(s$stopped) + 1L]] <- file
  invisible(NULL)
}

# Tables the audit cannot look inside, by the class that says what they are.
.pl_foreign_classes <- c("tbl_lazy", "dtplyr_step", "arrow_dplyr_query",
                         "ArrowTabular", "Dataset")

# TRUE for a table, and for what may be one: a list whose class is not in
# memory. Whoever looks for tables asks this, and .pl_followable() then says
# which of them the audit can follow.
.pl_any_table <- function(value) {
  if (.pl_class_in_memory(value)) is.data.frame(value) else is.list(value)
}

# TRUE for a table the audit can follow: a data frame whose own attributes
# are in memory. The names of a table can be a vector that is not (text made
# of a column that is still on file, say), and then the table cannot so much
# as be asked what its columns are called. Such a table is put on record as
# one that was there, with the number of its columns, and nothing of it is
# read. `what` says where it was met.
#
# `name` is the variable that holds it, where it was met in one: a table the
# earlier run knew by that name is then not one that is gone.
.pl_followable <- function(s, value, what, name = NULL) {
  if (!.pl_any_table(value)) return(FALSE)
  # A list whose class is not in memory is put on record like a table of which
  # nothing can be read: that it is none is not known.
  if (.pl_attributes_in_memory(value)) return(TRUE)
  addr <- rlang::obj_address(value)
  if (!what %in% s$unreadable_at[[addr]] && length(s$unreadable) < 200L) {
    s$unreadable_at[[addr]] <- c(s$unreadable_at[[addr]], what)
    s$unreadable[[length(s$unreadable) + 1L]] <- list(
      stmt = s$stmt, what = what, ncol = .pl_ncol(value), name = name
    )
  }
  FALSE
}

# TRUE when the table at this address was met, and not followed.
.pl_unfollowed <- function(s, addr) !is.null(s$unreadable_at[[addr]])

.pl_note_foreign <- function(s, key, value) {
  s$foreign_n <- s$foreign_n + 1L
  if (length(s$foreign) < 200L) {
    cls <- if (.pl_class_in_memory(value)) class(value) else "an object whose class was not in memory"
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
    if (.pl_is_away(e)) return(as.name(e$shown))
    # A value put into the call is shown only if it is in memory: showing one
    # that is not would read it (pipeline-gate.R).
    if (is.atomic(e) && .pl_in_memory(e) && is.null(attributes(e))) {
      if (is.null(literals)) {
        if (length(e) <= 6L) return(e)
      } else if (length(e) == 1L &&
                 any(vapply(literals, identical, logical(1L), e))) {
        return(e)
      }
    }
    as.name(.pl_placeholder(e))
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
  given <- lapply(given, .pl_taken_expr)
  parts <- as.list(call)
  out <- list()
  for (i in seq_along(parts)) {
    out <- c(out, if (i %in% at) given else parts[i])
  }
  as.call(out)
}

.pl_match_call <- function(fn, call, env = emptyenv()) {
  if (!is.call(call)) return(NULL)
  tryCatch(match.call(fn, call, expand.dots = TRUE, envir = env), error = function(e) NULL)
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

# Unevaluated expression supplied for a formal, or NULL. The call it is taken
# from holds a marker for each value that is not in memory (.pl_record()).
#
# A call that hands on a `...` can only be matched where that is known: with the
# environment it was made in as `env`, and then the expression may be `..1`.
.pl_arg_expr <- function(rec, fn, arg, env = emptyenv()) {
  matched <- .pl_match_call(fn, rec$call, env)
  if (is.null(matched) || !arg %in% names(matched)) return(NULL)
  matched[[arg]]
}

# Reading arguments of a finished call must never evaluate anything. An
# argument the function did not use is still an unevaluated promise, and
# rlang-style dots are evaluated from their expressions without forcing the
# promises at all, so a careless read would run user code a second time.

# TRUE when `name` in `env` can be read without running code, or every one of several.
.pl_readable <- function(env, name) {
  tryCatch(
    !any(rlang::env_binding_are_lazy(env, name), rlang::env_binding_are_active(env, name)),
    error = function(e) if (.pl_time_is_up(e)) stop(e) else FALSE
  )
}

# Value of a formal in a finished call's frame, or NULL if it was never used.
# One that is not in memory comes back as the marker for that (.pl_taken()).
#
# With `raw` the value comes back as the frame holds it. That is for the
# places that look for a table among the arguments, or ask no more than
# whether one was given: what they get is asked whether it is a data frame,
# and handed to .pl_followable(), or whether it is NULL.
.pl_frame_get <- function(frame, name, raw = FALSE) {
  if (is.null(frame) || is.null(name)) return(NULL)
  if (!exists(name, envir = frame, inherits = FALSE)) return(NULL)
  if (!.pl_readable(frame, name)) return(NULL)
  value <- tryCatch(get(name, envir = frame, inherits = FALSE), error = function(e) NULL)
  if (raw) value else .pl_taken(value, name)
}

# TRUE when the formal `name` of a finished call was given as TRUE. NA when it
# may have been: a flag that is not in memory.
.pl_frame_flag <- function(frame, name) {
  value <- .pl_frame_get(frame, name)
  if (.pl_is_away(value) && identical(value$type, "logical")) NA else isTRUE(value)
}

# Value of an argument expression when it can be had for free: a constant, a
# variable that is already evaluated, or literals combined with c()/list().
# Anything else returns the `tidyaudit_missing` marker, and so does a value
# that is not in memory (.pl_taken()).
#
# With `raw` what a variable holds comes back as it is. That is for the places
# that look for a table, or for one element of a list, and that ask the gate
# themselves about whatever else they come upon.
.pl_safe_value <- function(expr, env, raw = FALSE) {
  if (missing(expr)) return(.pl_missing)
  if (is.symbol(expr)) {
    name <- as.character(expr)
    if (!nzchar(name) || grepl("^\\.\\.[0-9.]", name) || !is.environment(env)) {
      return(.pl_missing)
    }
    while (!identical(env, emptyenv())) {
      if (exists(name, envir = env, inherits = FALSE)) {
        if (!.pl_readable(env, name)) return(.pl_missing)
        value <- get(name, envir = env, inherits = FALSE)
        return(if (raw) value else .pl_taken(value, name))
      }
      env <- parent.env(env)
    }
    return(.pl_missing)
  }
  if (is.call(expr)) {
    # Combining constants reads them, so not one of them may be a value that
    # was put there and is not in memory.
    expr <- .pl_taken_expr(expr)
    if (!.pl_is_literal(expr)) return(.pl_missing)
    gone <- .pl_gone(expr)
    if (length(gone)) return(.pl_not_taken(expr, gone[[1L]]))
    return(tryCatch(eval(expr, baseenv()), error = function(e) .pl_missing))
  }
  # A value put into the call where a constant would be written.
  if (raw) expr else .pl_taken(expr)
}

# TRUE for constants as the parser writes them, combined with c(), list(), `-`
# and `:` and nothing else. A value that was put into a call afterwards (by
# do.call() or bquote(), say) does not count unless it could have been written
# there: an object with a class could hand c() over to a method of the user's.
.pl_is_literal <- function(expr) {
  if (missing(expr)) return(FALSE)
  if (!is.call(expr)) {
    if (.pl_is_away(expr)) return(expr$bare)
    return(is.null(expr) || (is.atomic(expr) && is.null(attributes(expr)) && length(expr) == 1L))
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
# user's own function builds is left unknown rather than built twice. One that
# only a value that is not in memory keeps from being put together comes back
# as the marker for that value, as one that is such a value itself does.
#
# Not every reader is pointed at a file. Some are handed the data itself
# (`text = `, a string of several lines, `I()`), others a command whose output
# they read (`cmd = `). Those come back as a `tidyaudit_source` marker, or as
# the value they are, and .pl_path_info() gives each a placeholder: what a
# reader was handed is never recorded as if it were the name of a file.
.pl_io_path <- function(rec, spec, frame, orig) {
  if (identical(spec$class, "read")) {
    given <- function(arg) {
      (arg %in% names(formals(orig)) && !is.null(.pl_frame_get(frame, arg, raw = TRUE))) ||
        !is.null(.pl_arg_expr(rec, orig, arg))
    }
    if (given("text")) return(.pl_not_file("inline"))
    if (given("cmd")) return(.pl_not_file("command"))
  }
  path <- .pl_frame_get(frame, spec$path)
  path <- .pl_bare_path(rec$listed %||% .pl_listed_path(path) %||% path)
  if (is.character(path) && length(path) == 1L) return(path)
  expr <- .pl_arg_expr(rec, orig, spec$path)
  if (is.null(expr) || !is.environment(rec$caller)) return(path)
  val <- if (!is.call(expr)) {
    .pl_safe_value(expr, rec$caller)
  } else {
    why <- .pl_pure(expr, rec$caller, .pl_path_fns, bare = TRUE)
    if (isTRUE(why)) {
      tryCatch(eval(expr, rec$caller), error = function(e) NULL)
    } else if (length(attr(why, "away"))) {
      .pl_not_taken("", attr(why, "away"))
    }
  }
  # A path given by a value that is not in memory stays one that was not
  # read, whatever the reader has made of its argument since.
  if (.pl_is_away(val)) return(val)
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

# The path in the list that vroom keeps in the place of what it was given: text of its
# own, and so in memory when that was not. NULL when there is none or more than one, or
# when the file can be one that vroom has made, of data handed over in the call or of
# text in another encoding.
.pl_listed_path <- function(path) {
  if (typeof(path) != "list" || is.object(path) || length(path) != 1L) return(NULL)
  its <- path[[1L]]
  if (!is.character(its) || is.object(its) || length(its) != 1L || is.na(its)) return(NULL)
  folder <- function(at) normalizePath(at[nzchar(at)], winslash = "/", mustWork = FALSE)
  in_full <- grepl("^(/|~|\\\\|[A-Za-z]:)", its, useBytes = TRUE)
  made <- in_full && folder(dirname(its)) %in% folder(c(tempdir(), Sys.getenv("VROOM_TEMP_PATH")))
  if (!made) its
}

# Stands for an input that is not a file: "inline" or "command".
.pl_not_file <- function(kind) structure(list(kind = kind), class = "tidyaudit_source")

# Unevaluated `...` of a finished call, as a list of expressions, each as the
# audit may have it (.pl_taken_expr()). A trailing comma, as in
# `filter(d, x > 1, )`, leaves an empty argument that the verbs ignore; it is
# dropped here so that nothing downstream has to expect it.
.pl_dots_exprs <- function(frame) {
  exprs <- tryCatch(as.list(substitute(list(...), frame))[-1L],
                    error = function(e) list())
  lapply(exprs[!vapply(exprs, .pl_is_empty_arg, logical(1L))], .pl_taken_expr)
}

# What `.by` was given in a finished call, as it was written and as the audit
# may have it, or NULL.
.pl_by_expr <- function(frame) {
  by <- tryCatch(substitute(.by, frame), error = function(e) NULL)
  if (!is.null(by) && !identical(by, quote(.by))) .pl_taken_expr(by)
}

# TRUE for the empty argument a stray comma leaves in a call.
.pl_is_empty_arg <- function(x) identical(x, quote(expr = ))

# The `...` of a finished call, one entry for each argument: its name, and its
# value when that can be had for free (the `tidyaudit_missing` marker when it
# cannot). The values are as the script holds them, since a table may be among
# them: whoever takes one asks the gate about it (.pl_dots_values(),
# .pl_dots_slots()).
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
.pl_dots_read <- function(rec, takes = NULL) {
  frame <- rec$frame
  written <- tryCatch(as.list(substitute(list(...), frame))[-1L],
                      error = function(e) list())
  if (!length(written)) return(list())
  quos <- .pl_capture(frame, raw = TRUE)
  scoped <- is.list(quos) && length(quos) == length(written)
  labels <- names(written) %||% rep("", length(written))
  if (!is.null(takes)) labels <- .pl_names_taken(labels, takes)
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
        value <- .pl_safe_value(inner, env, raw = TRUE)
      }
    } else if (!is.symbol(expr)) {
      value <- .pl_safe_value(expr, emptyenv(), raw = TRUE)
    }
    out[[length(out) + 1L]] <- list(name = labels[[i]], value = value)
  }
  out
}

# The names by which the function `takes` knows arguments that were given with
# `labels`, of which one given by its place has none: `merge(x, y, "id")`.
.pl_names_taken <- function(labels, takes) {
  at <- stats::setNames(as.list(seq_along(labels)), labels)
  call <- tryCatch(match.call(takes, as.call(c(list(quote(f)), at))), error = function(e) NULL)
  at <- unlist(as.list(call)[-1L])
  if (!is.null(names(at))) labels[at] <- names(at)
  labels
}

# TRUE for `!!!x`, which R parses as three negations.
.pl_is_splice <- function(expr) {
  bang <- function(e) is.call(e) && length(e) == 2L && identical(e[[1L]], quote(`!`))
  bang(expr) && bang(expr[[2L]]) && bang(expr[[2L]][[2L]])
}

# Values of `...` that can be read safely. One that is not in memory is the
# marker for that, by the name of its argument. `unread` names the arguments
# that could not be read back ("" for one without a name), so that a caller
# never takes "not readable" for "not given". `takes` is a function with the
# arguments of the method that `...` goes to.
.pl_dots_values <- function(rec, takes = NULL) {
  values <- list()
  unread <- character()
  for (arg in .pl_dots_read(rec, takes)) {
    value <- arg$value
    if (.pl_is_away(value) || !.pl_in_memory(value)) {
      if (!.pl_is_away(value)) value <- .pl_not_taken(value, "an argument")
      if (nzchar(arg$name)) value$what <- arg$name
    }
    if (.pl_is_missing(value) && !.pl_is_away(value)) {
      unread <- c(unread, arg$name)
      next
    }
    # Kept as a one-element list so that a NULL value is still an entry.
    values[length(values) + 1L] <- list(value)
    names(values)[length(values)] <- arg$name
  }
  list(values = values, unread = unread)
}

# The tables passed through `...`, in the order they were written: each data
# frame that can be read, with one level of lists flattened. In the place of
# one that is not followed there is FALSE, and NULL in that of an argument
# written as an expression (`x |> filter(...)`, `read_csv(f)`), whose value
# cannot be read back.
.pl_dots_slots <- function(s, rec) {
  out <- list()
  what <- paste0("an input of ", .pl_specs[[rec$key]]$fn, "()")
  add <- function(table) {
    if (.pl_followable(s, table, what)) {
      out[[length(out) + 1L]] <<- table
    } else {
      .pl_away("one of the tables it was given")
      out[[length(out) + 1L]] <<- FALSE
    }
  }
  for (arg in .pl_dots_read(rec)) {
    val <- arg$value
    if (.pl_is_away(val)) {
      # Constants combined with c() or list(): no table is among them.
      next
    } else if (.pl_is_missing(val)) {
      out[length(out) + 1L] <- list(NULL)
    } else if (.pl_any_table(val)) {
      add(val)
    } else if (.pl_plain_list(val)) {
      # A list of tables. Its elements are taken one by one, which reads
      # neither them nor the names of the list: those may be a vector that
      # is not in memory, and the tables in it are inputs all the same. How
      # many there are is not asked of a class of the script's.
      for (k in seq_along(unclass(val))) {
        el <- .subset2(val, k)
        if (.pl_any_table(el)) add(el)
      }
    } else if (is.list(val)) {
      # A list in a form the audit does not take elements of.
      .pl_away("a list among its arguments")
      out[length(out) + 1L] <- list(NULL)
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
  # What was wanted of what the step was given, and is not in memory, is put on
  # record while the step is: see .pl_away().
  s$away <- list()
  on.exit(s$away <- NULL, add = TRUE)
  # The call is taken apart to label the step and to find what its arguments
  # were given, and may hold values as well as names.
  rec$call <- .pl_taken_expr(rec$call)
  # Without `values`, labels and conditions show no constant that is not
  # written in the statement itself.
  if (!isTRUE(s$opts$values)) {
    .pl$literals <- .pl_stmt_literals(s)
    on.exit(.pl$literals <- NULL, add = TRUE)
  }
  stmt <- s$stmts[[s$stmt]]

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
  if (!.pl_is_df(value)) return(invisible(NULL))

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
        val <- .pl_frame_get(frame, arg, raw = TRUE)
        if (.pl_followable(s, val, paste0("an input of ", spec$fn, "()"))) {
          inputs[[arg]] <- val
          exprs[[arg]] <- .pl_arg_expr(rec, orig, arg)
        } else if (.pl_any_table(val)) {
          # The step ran on a table of which nothing could be read: what it
          # did was not worked out, and its record says so.
          .pl_away(arg)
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
    # Another can be put in its place later on.
    if (!anyNA(c(f$size, f$mtime))) node$file_state <- paste(f$size, f$mtime)
    s$nodes[[id]] <- node
    # Read from a file the audit cannot name: it may be one that is written
    # over later, or be given by a path that only exists here.
    .pl_away(.pl_gone(path), c("raw_overwritten", "absolute_paths"))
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
  if (length(s$away)) node$away <- unique(s$away)
  # Nothing may have been left out for want of it, but its call is not known in full.
  if (length(.pl_gone(shown))) node$unread_call <- TRUE
  if (length(rec$warnings)) node$warnings <- unique(rec$warnings)
  if (n_inputs > length(parents)) node$inputs_omitted <- n_inputs - length(parents)
  # That these are what it was given is known by their order alone.
  if (isTRUE(spec$dots)) node$waited <- bound$waited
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
# records that it does not know all of its inputs. It does so too when it was
# given a table that is not followed.
#
# Returns the parents the graph draws (at most `max_parents`), their roles,
# which of them were waiting, how many inputs there were, and what is known of
# every one of them: rows and column names, or NULL.
.pl_dots_parents <- function(s, rec) {
  slots <- .pl_dots_slots(s, rec)
  n <- length(slots)
  unread <- vapply(slots, is.null, logical(1L))
  lost <- vapply(slots, isFALSE, logical(1L))
  limit <- s$opts$max_parents
  ids <- rep(NA_character_, n)
  known <- vector("list", n)
  for (k in which(!unread & !lost)) {
    known[[k]] <- list(nrow = .pl_nrow(slots[[k]]), names = .pl_col_names(slots[[k]]))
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
       waited = intersect(parents, waiting),
       unread = sum(lost) + if (paired) 0L else sum(unread))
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
  # What is known of the tables names these steps, and so may what the line that is running
  # takes out of a list.
  s$made <- s$items <- list()
  if (!is.null(stmt$notes$now)) stmt$notes$now$picked <- list()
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

# Where each column lives, under the name it has now.
.pl_col_addr <- function(df) {
  n <- .pl_ncol(df)
  out <- character(n)
  for (j in seq_len(n)) out[[j]] <- rlang::obj_address(.subset2(df, j))
  names(out) <- .pl_col_names(df)
  out
}

# What says that an address still refers to the column it referred to when it
# was registered, for each column of the table `df` of `n` rows. `at` is where
# the columns live, and `look` is what the gate says of them.
#
# For a column in memory that is its first and its last value: cheap evidence.
# A column that some package deferred is asked for no value (pipeline-gate.R),
# and neither is one that is in memory by now: the script bringing a column
# into memory does not make it another column, and a guard that changed then
# would make it one. Such a column has a number: see .pl_stamp().
#
# A list column is known by its class and its length, whatever it holds: its
# guard reads none of its elements, and does not depend on them.
.pl_col_guard <- function(df, n, look = NULL, at = .pl_col_addr(df)) {
  k <- .pl_ncol(df)
  out <- character(k)
  # TRUE once the run has met a deferred column, which few runs do.
  met <- isTRUE(.pl$session$stamp_seq > 0L)
  for (j in seq_len(k)) {
    col <- .subset2(df, j)
    guard <- NULL
    if (!is.null(look) && !look$top[[j]]) {
      guard <- .pl_stamp(col, at[[j]], n, look$top_form[[j]])
    } else if (met) {
      guard <- .pl_stamp(col, at[[j]], n)
    }
    out[[j]] <- if (is.null(guard)) .pl_value_guard(col, n) else guard
  }
  out
}

# The guard of a column that is in memory.
.pl_value_guard <- function(col, n) {
  # `tryCatch()` keeps hold of what is at hand here, and R copies a column that is held when
  # the script changes it.
  on.exit(col <- NULL)
  tryCatch({
    dims <- attr(col, "dim", exact = TRUE)
    if (is.data.frame(col) || length(dims) == 2L ||
        (is.list(col) && !inherits(col, "POSIXlt"))) {
      # Its class can have a method for either; see .pl_nrow().
      rows <- if (is.data.frame(col)) .pl_nrow(col) else if (length(dims)) dims[[1L]]
      paste0(class(col)[[1L]], ":", rows %||% .pl_length(col))
    } else if (is.list(col) && !.pl_in_memory(col)) {
      # A date-time kept as a list of its parts is the one list whose guard
      # reads what it holds: a dozen vectors, which are asked about first.
      .pl_unread_guard
    } else {
      # Hashing serialises, and serialising goes into every environment a
      # value carries, which the gate does not (pipeline-gate.R). So only
      # the two values are hashed, bare of what the column carries. `c()`
      # takes them out of the form R keeps them in: text made from numbers
      # is written as the numbers until all of it was read, and as text from
      # then on.
      part <- col[if (n > 1L) c(1L, n) else seq_len(n)]
      part <- if (is.null(attributes(part))) c(part) else .pl_bare(part)
      rlang::hash(list(length(col), part))
    }
  }, error = function(e) "?")
}

# The guard of a column that some package deferred: the form it is kept in,
# and a number that the audit gave it when it first met it, and that it keeps
# for as long as it lives, read or not.
#
# Where a column lives does not say which one it is. Once it is gone R gives
# its place to another, and in a loop over files that is soon a column of the
# next file, of the same kind and as long. What does say it is the handle its
# package keeps in it. The audit knows that again by a weak reference, which
# keeps nothing of the script's alive.
#
# A column can have no handle: only its levels were deferred, or its package
# keeps none, or let go of it when the column was read, as arrow does. It is
# then known by where it lives, its form and its length, and by its first and
# its last value from the first time they were seen in memory (.pl_ends()).
# While the session is closing neither can be looked at any more
# (.pl_gate_closing()), and where it lives has to do.
#
# Without a `form` the column is in none that is a package's. It has a number
# only if it is a copy or a text of R's own that held a deferred column when
# it got one, and that let go of it since; NULL otherwise. Text that was made
# from numbers says so itself. A copy does not, and another one may live where
# it did: unless its values were seen before, it is not said to be the same.
.pl_stamp <- function(col, at, n, form = NULL) {
  s <- .pl$session
  # Outside a run there is nothing to know it again by.
  if (is.null(s$stamps)) return(paste0(.pl_unread_guard, form))
  rec <- s$stamps[[at]]
  let_go <- is.null(form)
  if (let_go && is.null(rec)) return(NULL)
  own <- .pl_own_form(col)
  if (let_go) {
    if (!nzchar(own) || !(length(rec$ends) || .pl_text_alone(col))) return(NULL)
    form <- rec$form
  }
  handle <- .pl_handle_is(col, rec$ref)
  ends <- if (is.na(handle) || length(rec$ends) < 2L) .pl_ends(col, n)
  agree <- if (is.na(handle)) {
    (isTRUE(s$closing) && !length(ends)) || .pl_ends_agree(rec$ends, ends)
  } else {
    handle
  }
  same <- !is.null(rec) && identical(rec$form, form) && identical(rec$own, own) &&
    identical(rec$n, n) && agree
  if (!same) {
    if (let_go) return(NULL)
    s$stamp_seq <- s$stamp_seq + 1L
    rec <- list(id = s$stamp_seq, form = form, own = own, n = n,
                ref = .pl_handle_ref(col), ends = ends)
    assign(at, rec, envir = s$stamps)
  } else if (length(ends) > length(rec$ends)) {
    rec$ends <- ends
    assign(at, rec, envir = s$stamps)
  }
  paste0(.pl_unread_guard, form, "#", rec$id)
}

# What the first and the last value of a deferred column say of which one it
# is: nothing while they are not in memory. A factor can have its codes there
# and not its levels, which is why there are two: the values bare of
# everything, and once all of the column is in memory its guard. The first is
# taken without `length()`, which looks for a method and so reads the class.
.pl_ends <- function(col, n) {
  if (!.pl_values_in_memory(col)) return(NULL)
  bare <- tryCatch(
    rlang::hash(if (n > 0L) list(.subset2(col, 1L), .subset2(col, n))),
    error = function(e) "?"
  )
  c(bare, if (.pl_in_memory(col)) .pl_value_guard(col, n))
}

# TRUE when nothing was seen of a column before (`then`), or what was seen is
# what is there now, as far as both go.
.pl_ends_agree <- function(then, now) {
  if (!length(then)) return(TRUE)
  k <- min(length(then), length(now))
  k > 0L && identical(then[[k]], now[[k]])
}

# The values of a short vector and nothing else: no class, no names, no other
# attribute, and none of the forms R can keep a vector in. A factor is its
# codes and the levels they stand for, a date-time kept as a list is its parts.
.pl_bare <- function(v) {
  strip <- function(a) {
    attributes(a) <- NULL
    a
  }
  if (is.factor(v)) {
    codes <- strip(v)
    return(list(codes, c(strip(attr(v, "levels"))[codes])))
  }
  if (is.atomic(v)) return(c(strip(v)))
  if (is.list(v)) {
    return(lapply(unclass(v), function(part) if (is.atomic(part)) strip(part) else typeof(part)))
  }
  typeof(v)
}

# What a guard that took no value begins with: no hash and no class does.
.pl_unread_guard <- "\001"

# Who a table is: where it and its columns live, and a guard for each column.
# `look` is what the gate says of its columns (see .pl_look()), NULL when all
# of them can be read, and is asked afresh every time a table is looked at.
# The table's own attributes are in memory: see .pl_followable().
#
# With `deep = FALSE` the look does not enter list columns. That is enough to
# know a table again by, and is what the places use that only ask whether a
# table is one the audit has met: the address and the guards are the same
# either way. A table that is to be examined is looked at in full, which
# .pl_add_node() sees to.
.pl_fp <- function(value, deep = TRUE) {
  look <- .pl_look(value, deep)
  n <- .pl_nrow(value)
  at <- .pl_col_addr(value)
  list(
    addr      = rlang::obj_address(value),
    nrow      = n,
    col_addr  = at,
    col_guard = .pl_col_guard(value, n, look, at),
    look      = look,
    deep      = deep
  )
}

# The names of the columns the gate said could not be read, or their places
# where they have no name.
.pl_not_read <- function(fp) {
  look <- fp$look
  if (is.null(look) || all(look$ok)) return(character())
  nms <- names(fp$col_addr) %||% character(length(look$ok))
  nameless <- is.na(nms) | !nzchar(nms)
  nms[nameless] <- paste("column", which(nameless))
  nms[!look$ok]
}

.pl_same <- function(node, fp) {
  identical(node$nrow, fp$nrow) &&
    identical(node$col_addr, fp$col_addr) &&
    identical(node$col_guard, fp$col_guard)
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
  fp <- .pl_fp(value, deep = FALSE)
  id <- .pl_find(s, fp)
  if (is.null(id) || id %in% s$unplaced) {
    id <- .pl_adopt(s, value, fp, where = "input", rec = rec, hint = hint, id = id)
  }
  assign(id, TRUE, envir = s$consumed)
  id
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
    if (identical(rlang::obj_address(val), addr) && .pl_is_df(val)) return(nm)
  }
  NULL
}

# The node sharing the most column vectors with this object. Verbs that keep
# rows reuse the untouched columns, so a shared column is evidence of
# derivation even when the change happened outside the tracked functions
# (`df$x <- ...`, `names(df) <- ...`, `cbind()`, `as.data.frame()`). Only the nodes
# numbered below `before` are asked.
.pl_overlap <- function(s, fp, prefer = NULL, before = Inf) {
  if (!length(fp$col_addr)) return(NULL)
  counts <- list()
  for (j in seq_along(fp$col_addr)) {
    for (id in s$cols[[fp$col_addr[[j]]]]) {
      node <- s$nodes[[id]]
      if (is.null(node) || node$seq >= before || !identical(node$nrow, fp$nrow)) next
      k <- match(fp$col_addr[[j]], node$col_addr)
      if (is.na(k) || !identical(node$col_guard[[k]], fp$col_guard[[j]])) next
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

# The expression that gives an expression its value: `f(z)` in `(y <- f(z))`,
# and the last line of a block.
.pl_given <- function(expr) {
  while (rlang::is_call(expr, c("(", "{", "<-", "=", "<<-")) && length(expr) > 1L) {
    expr <- expr[[length(expr)]]
  }
  expr
}

# Name of the outermost meaningful function in an expression.
.pl_head_name <- function(expr) {
  while (is.call(expr <- .pl_given(expr))) {
    nm <- .audit_call_name(expr[[1L]])
    # `dplyr::storms` calls nothing.
    if (nm %in% c("::", ":::")) return(NULL)
    pipe <- nm %in% c("%>%", "|>", "%<>%", "%T>%")
    # `f(x)$part` is about f, not about `$`.
    through <- nm %in% c("{", "invisible", "$", "[[", "[", "@")
    if (nzchar(nm) && !pipe && !through) return(nm)
    if (length(expr) < 2L) break
    expr <- if (pipe && length(expr) >= 3L) expr[[3L]] else expr[[2L]]
  }
  NULL
}

# `dplyr::storms`, when that is all an expression is, or NULL.
.pl_package_table <- function(expr) {
  expr <- .pl_given(expr)
  if (rlang::is_call(expr, c("::", ":::"), n = 2L)) .pl_deparse(expr)
}

# Create a node for a data frame the hooks did not produce.
#   where = "input": met as the input of a tracked call
#   where = "stmt" : found bound to `name` after a statement
# One that has a node already, which does not say where it came from, is given by the
# `id` of that node.
.pl_adopt <- function(s, value, fp, where, rec = NULL, hint = NULL,
                      name = NULL, target = NULL, static = character(), id = NULL) {
  if (is.null(name)) name <- .pl_env_name(s, fp$addr)
  prev <- if (!is.null(name)) s$bound[[name]] else NULL
  if (!is.null(prev) && is.null(s$nodes[[prev]])) prev <- NULL
  seq0 <- if (identical(where, "input")) rec$seq0 else s$stmts[[s$stmt]]$seq0
  # A table that comes with a package goes by its name there, and is made from
  # none of the tables of this run. An edit may take a column from a package:
  # `d$state <- datasets::state.name`.
  from <- if (!isTRUE(target$inplace)) {
    .pl_package_table(if (identical(where, "input")) hint else target$value)
  }

  # What the lines of the code have told (.pl_note_made()). That changes what the table is
  # said to be made from, and not what it is checked for.
  noted <- if (!is.null(name)) s$made[[name]]
  if (!identical(noted$at, fp$addr)) noted <- .pl_item(s, fp)
  sure <- !is.null(noted) && !anyNA(noted$from)

  parents <- character()
  class <- "source"
  # Nothing is made from what came after it: that can have been cut from it.
  before <- if (is.null(id)) (noted$seq1 %||% Inf) + 1 else s$nodes[[id]]$seq
  over <- .pl_overlap(s, fp, prefer = prev, before = before)
  cut <- is.null(id) && is.null(over) && !is.null(.pl_overlap(s, fp))
  # What the lines have told for certain goes before a shared column. That one can lie where
  # another was that is gone, and have the same values.
  if (sure && !is.null(over) && isTRUE(s$nodes[[over]]$seq <= noted$seq0) &&
        !over %in% c(noted$from, .pl_above(s, over, noted$from))) over <- NULL
  if (!is.null(from)) {
    static <- character()
  } else if (!is.null(over)) {
    parents <- over
    class <- if (identical(over, prev)) "modify" else "untracked"
  } else if (!is.null(prev) && !isTRUE(rec$writes) && (is.null(id) || prev %in% static)) {
    # In a loop that writes one part of a table after the other, no part is made from
    # the one before. Nor is what a function gives, unless it was given that one.
    parents <- prev
    class <- "modify"
  } else if (is.null(id) && !(identical(where, "input") && !is.null(name))) {
    # A value nothing accounts for was most likely made from the results still
    # in flight: `head(filter(df), 3)`. Not so an input that a variable holds:
    # it was there before the call began evaluating its arguments.
    dangling <- .pl_dangling(s, seq0)
    if (length(dangling)) {
      parents <- dangling
      class <- "untracked"
    }
  }
  if (cut && identical(class, "source")) class <- "untracked"
  # No function is made here: it would keep hold of the table, and R copies what is held
  # when the script changes it.
  told <- .pl_told(s, noted$from, id)
  ruled_out <- NULL
  if (!is.null(noted) && is.null(over)) {
    results <- .pl_by_seq(s, told$x)
    if (!is.null(prev) && prev %in% noted$from[names(noted$from) != "some"]) {
      parents <- prev
    } else if (identical(class, "modify")) {
      # A line with a step of its own gives what that one gave, unless it names the variable.
      if (sure || length(results) && !isTRUE(noted$own)) {
        ruled_out <- prev
        parents <- results
        class <- "untracked"
      }
    } else if (sure) {
      parents <- results
    } else {
      # A result that no variable was made from can have gone in as well.
      parents <- .pl_by_seq(s, union(results, setdiff(parents, unlist(lapply(s$made, `[[`, "from")))))
    }
  }
  # Data frames named in the expression that produced this value. These are
  # references rather than inputs: the value may only borrow a column or a key.
  # One that is not followed is NA.
  if (identical(where, "input") && is.call(hint) && is.null(from)) {
    code <- if (is.null(id)) hint else .pl_given(hint)
    static <- .pl_refs(s, .audit_value_symbols(code), rec$caller)
    # `f(d)` may give back `d` itself.
    if (!is.null(id) && id %in% static) return(id)
  }
  of_lost <- anyNA(static) && !isTRUE(target$inplace)
  static <- setdiff(static, c(parents, NA))
  if (length(static) && identical(class, "source")) class <- "untracked"
  # Not all of the code may have run, and of a list only one table can have gone in.
  if (sure) static <- intersect(static, noted$from)
  roles <- c(rep("x", length(parents)), rep("ref", length(static)))
  parents <- c(parents, static)
  more <- setdiff(c(told$ref, told$x), parents)
  # A table that gave a vector does not count beside one that was made from it.
  vectors <- setdiff(told$col, c(parents, more))
  more <- c(more, setdiff(vectors, .pl_above(s, vectors, c(parents, more))))
  parents <- c(parents, more)
  roles <- c(roles, rep("ref", length(more)))

  how <- NULL
  label <- NULL
  if (identical(where, "stmt") && !is.null(target)) {
    how <- if (isTRUE(target$inplace)) "assign" else .pl_head_name(target$value)
    label <- target$label
  } else if (identical(where, "input") && is.call(hint)) {
    how <- .pl_head_name(hint)
  }
  if (!is.null(from)) how <- label <- from
  op <- how %||% class
  label <- label %||% if (!is.null(how)) {
    paste0(how, "()")
  } else if (identical(class, "source") || !length(parents)) {
    "created outside tracked functions"
  } else {
    "changed outside tracked functions"
  }

  for (p in parents) assign(p, TRUE, envir = s$consumed)
  node <- if (is.null(id)) {
    .pl_add_node(
      s, value, fp = fp, op = op, class = class, pkg = NA_character_,
      parents = parents, roles = roles,
      label = label, call = label, duration = 0
    )
  } else {
    .pl_replace_node(s, id, op = op, class = class, parents = parents,
                     roles = roles, label = label)
  }
  if (of_lost) s$nodes[[node$id]] <- .pl_made_of_lost(node)
  # What was said of the table before is not said again in every turn of a loop.
  if (!is.null(ruled_out) && !length(parents)) s$nodes[[node$id]]$via <- ruled_out
  if (!is.null(name) && identical(where, "input")) .pl_bind(s, name, node$id, value)
  # From now on it is known by its step.
  for (nm in names(s$made)) {
    if (identical(s$made[[nm]]$at, fp$addr)) s$made[[nm]]$from <- c(ref = node$id)
  }
  node$id
}

# What the lines have told that a table was made from, by role. Nothing is made from what
# came after it (`id`).
.pl_told <- function(s, from, id = NULL) {
  from <- c(character(), from[!is.na(from)])
  if (!is.null(id)) from <- from[.pl_seq(s, from) < .pl_seq(s, id)]
  split(unname(from), factor(names(from), .pl_drawn))
}

# Steps by the order in which they came.
.pl_seq <- function(s, ids) vapply(ids, function(id) s$nodes[[id]]$seq, integer(1L))
.pl_by_seq <- function(s, ids) ids[order(.pl_seq(s, ids))]

# The step of a table that may have been made of one that is not followed. Its
# record says that the step was given that one, and whether it has missing
# values that were not there before is not known: they may have been.
.pl_made_of_lost <- function(node) {
  node$away <- list(list(what = "one of the tables it was given"))
  rose <- vapply(node$changes$nas, function(r) isTRUE(r$to > r$from), logical(1L))
  if (any(rose)) {
    columns <- vapply(node$changes$nas[rose], `[[`, character(1L), "column")
    node$changes$nas_left <- c(node$changes$nas_left, columns)
    node$changes$nas <- node$changes$nas[!rose]
  }
  node
}

# The tables an expression names, each found where the expression was written
# and recognised by the object the name holds there. Inside a helper, an
# argument can share its name with a table of the script and hold another. One
# that is known not to be followed is NA.
.pl_refs <- function(s, syms, env) {
  if (!is.environment(env)) return(character())
  out <- character()
  for (sym in syms) {
    # Looked up for the tables among them, at every statement: nothing but a
    # table is taken, and of a table only what knowing it again needs.
    value <- .pl_safe_value(as.name(sym), env, raw = TRUE)
    if (!.pl_any_table(value)) next
    if (!.pl_attributes_in_memory(value)) {
      if (.pl_unfollowed(s, rlang::obj_address(value))) out <- c(out, NA)
      next
    }
    id <- .pl_find(s, .pl_fp(value, deep = FALSE))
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
  if (!is.null(keys) && .pl_is_df(value) && !name %in% checked) {
    check <- tryCatch(.pl_check_key(value, keys), error = function(e) NULL)
    if (!is.null(check)) {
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
  value <- .pl_well_named(value)
  absent <- setdiff(keys, .pl_names(value))
  if (length(absent)) {
    out$absent <- absent
    out$valid <- FALSE
    return(out)
  }
  # Checking a key reads every value of its columns: only once they are in
  # memory (pipeline-gate.R).
  ok <- .pl_cols_ok(value, keys)
  if (!all(ok)) {
    out$valid <- .pl_unexamined(.pl_why_cols(keys[!ok]))
    return(out)
  }
  profile <- .key_profile(.pl_part(value), keys)
  out$valid <- isTRUE(profile$is_pk)
  out$duplicates <- profile$n_dup_combos
  out$dup_rows <- .pl_nrow(value) - nrow(profile$unique_keys)
  out$missing <- names(profile$na_in_keys)[profile$na_in_keys]
  out
}

# Append a node, profile its table, and register its identity.
.pl_add_node <- function(s, value, op, class, pkg, parents, roles, label, call,
                         duration, fp = NULL) {
  # A table that is examined is looked at in full, list columns and all. One
  # that was only looked at to be known again keeps what that found: the
  # addresses and the guards are the same in both kinds of look.
  if (is.null(fp)) {
    fp <- .pl_fp(value)
  } else if (!isTRUE(fp$deep)) {
    fp$look <- .pl_look(value)
    fp$deep <- TRUE
  }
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
  node <- .pl_place_node(s, node)
  # Tables that enter the pipeline are checked once for repeated rows, which
  # takes every value of every column: only when all of them are in memory.
  if (class %in% .pl_entry_classes && node$nrow > 1L &&
      as.double(node$nrow) * node$ncol <= s$opts$dup_cells) {
    left <- .pl_not_read(fp)
    node$dup_rows <- if (length(left)) {
      .pl_unexamined(.pl_why_cols(left))
    } else {
      tryCatch(
        node$nrow - nrow(dplyr::distinct(dplyr::ungroup(.pl_well_named(value)))),
        error = function(e) NULL
      )
    }
  }

  # A verb that returns its input untouched must not take over the input's
  # registration, or later uses of the variable would link to the wrong node.
  # If more of the table was in memory by now, what is on record of that here
  # is noted for the steps that are given the table from now on.
  #
  # What is on record at this place can also be a table that is gone: R gives
  # its place to another one, and in a loop that is soon one of the same shape,
  # whose columns begin and end as those did. A step returned the table on
  # record only if it was given that table, or a variable holds it.
  first <- .pl_find(s, fp)
  if (!is.null(first) && !first %in% parents && is.null(.pl_env_name(s, fp$addr))) first <- NULL
  if (is.null(first)) {
    assign(fp$addr, id, envir = s$addr)
  } else if (!identical(node$cols, s$nodes[[first]]$cols)) {
    s$handed_on[[first]] <- c(s$handed_on[[first]], id)
  }
  s$nodes[[id]] <- node
  for (a in unique(fp$col_addr)) {
    assign(a, c(s$cols[[a]], id), envir = s$cols)
  }

  stmt <- s$stmts[[s$stmt]]
  stmt$nodes <- c(stmt$nodes, id)
  s$stmts[[s$stmt]] <- stmt
  node
}

# What a node has from its parents, and they from it.
.pl_place_node <- function(s, node) {
  if (length(node$parents)) {
    node$changes <- .pl_changes(s, s$nodes[[node$parents[[1L]]]], node)
    node$via <- unique(unlist(s$handed_on[node$parents], use.names = FALSE))
  }
  for (p in unique(node$parents)) {
    assign(p, c(s$children[[p]], node$id), envir = s$children)
  }
  node
}

# Say of a table that has a node where it came from after all.
.pl_replace_node <- function(s, id, op, class, parents, roles, label) {
  node <- s$nodes[[id]]
  node[c("op", "class", "parents", "roles", "label", "call")] <-
    list(op, class, parents, roles, label, label)
  # Only a table that enters the pipeline is checked for repeated rows.
  if (!class %in% .pl_entry_classes) node$dup_rows <- NULL
  if (length(parents)) s$unplaced <- setdiff(s$unplaced, id)
  s$nodes[[id]] <- .pl_place_node(s, node)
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
  # What is kept to go by is not what runs: a statement can hold values that
  # are not in memory (.pl_taken_expr()).
  given <- expr
  expr <- .pl_taken_expr(given)
  s$stmt_seq <- s$stmt_seq + 1L
  id <- paste0("s", s$stmt_seq)
  s$stmts[[id]] <- list(
    id = id, seq = s$stmt_seq, script = s$script, expr = expr,
    # The lines of a script are text from outside; see .pl_valid_text().
    code = .pl_valid_text(code) %||%
      (if (is.null(expr)) NA_character_ else .pl_deparse(expr, 2000L)),
    line1 = line1, line2 = line2,
    seq0 = s$node_seq, nodes = character(), op_counts = list(),
    overflow = FALSE, bound_before = s$bound, lost_before = s$lost,
    t0 = .pl_now(), duration = NA_real_,
    warnings = character(), n_warnings = 0L, error = NULL,
    assigned = character(), calls = calls
  )
  if (!rlang::is_reference(expr, given)) s$stmts[[id]]$unread_call <- TRUE
  s$stmt_stack <- c(s$stmt_stack, id)
  s$stmt <- id
  invisible(id)
}

.pl_stmt_close <- function(s, expr = NULL) {
  id <- s$stmt
  if (is.null(id)) return(invisible(NULL))
  stmt <- s$stmts[[id]]
  if (!is.null(expr) && is.null(stmt$expr)) {
    stmt$expr <- .pl_taken_expr(expr)
    stmt$code <- .pl_deparse(stmt$expr, 2000L)
    if (!rlang::is_reference(stmt$expr, expr)) stmt$unread_call <- TRUE
  }
  stmt$duration <- .pl_now() - stmt$t0
  s$stmts[[id]] <- stmt

  was_paused <- s$paused
  s$paused <- TRUE
  t1 <- .pl_now()
  tryCatch(.pl_lines_over(s, stmt), error = function(e) {
    .pl_note(s, "could not follow the lines of a statement", e)
  })
  .pl_keep_seed(tryCatch(.pl_scan(s), error = function(e) {
    .pl_note(s, "statement scan failed", e)
  }))
  s$stmts[[id]]$notes <- NULL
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
  # A table read lazily and used inside the statement is gone by now. What
  # its reader met while it was used is asked for here.
  for (id in intersect(s$stmts[[sid]]$nodes, names(s$probs))) .pl_met_problems(s, id)
  if (identical(.pl$session, s)) {
    masked <- .pl_reseat_shims()
    if (length(masked)) {
      s$displaced[[length(s$displaced) + 1L]] <- list(stmt = sid, masked = masked)
    }
  }
  if (isTRUE(s$messages)) .pl_say(s, sid)
  invisible(NULL)
}

# What an assignment sets, and to what. `x <- y <- f(z)` gives both of them the table.
.pl_targets <- function(expr) {
  tg <- .audit_assign_targets(expr)
  while (!isTRUE(tg$inplace) && rlang::is_call(tg$value, c("<-", "=", "<<-"), n = 2L)) {
    if (is.symbol(tg$value[[2L]])) tg$targets <- c(tg$targets, as.character(tg$value[[2L]]))
    tg$value <- tg$value[[3L]]
  }
  tg
}

# Bind variable names to nodes and adopt whatever the hooks did not see.
.pl_scan <- function(s) {
  sid  <- s$stmt
  stmt <- s$stmts[[sid]]
  env  <- s$env
  expr <- stmt$expr
  tg   <- if (is.null(expr)) NULL else .pl_targets(expr)

  static <- character()
  if (!is.null(tg) && !is.null(tg$value)) {
    syms <- .audit_value_symbols(tg$value)
    before <- stmt$bound_before
    static <- unique(unlist(before[intersect(syms, names(before))],
                            use.names = FALSE))
    static <- static[vapply(static, function(id) !is.null(s$nodes[[id]]),
                            logical(1L))]
    if (any(syms %in% stmt$lost_before)) static <- c(static, NA)
  }

  live <- character()
  lost <- character()
  for (nm in .pl_env_names(env)) {
    value <- get0(nm, envir = env, inherits = FALSE)
    # Asked of every variable after every statement.
    if (!.pl_any_table(value)) next
    # A table that is itself in a form of some package's has no column to look
    # at once the session is closing. It is left as it was last seen.
    if (isTRUE(s$closing) && !.pl_plain_list(value)) {
      live <- c(live, nm)
      next
    }
    addr <- rlang::obj_address(value)
    cur <- s$bound[[nm]]
    # Present before auditing started and still the same object: a table to
    # account for once a step was given it. One that can be followed is bound
    # to its name then, and one that cannot is on record.
    if (is.null(cur) && identical(s$seen[[nm]], addr) && !.pl_unfollowed(s, addr)) {
      live <- c(live, nm)
      next
    }
    # A table of which nothing can be read is put on record and not followed:
    # the name no longer holds a table the audit knows.
    if (!.pl_followable(s, value, paste0("`", nm, "`"), name = nm)) {
      lost <- c(lost, nm)
      next
    }
    live <- c(live, nm)
    # Every table the script holds is asked, after every statement, whether
    # it is one the audit knows: a look that enters no list column.
    fp <- .pl_fp(value, deep = FALSE)
    if (!is.null(cur)) {
      node <- s$nodes[[cur]]
      if (!is.null(node) && identical(node$addr, addr) && .pl_same(node, fp)) next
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
    if (is.null(id) || id %in% s$unplaced) {
      is_target <- !is.null(tg) && nm %in% tg$targets
      target <- list(
        inplace = is_target && isTRUE(tg$inplace),
        value = if (is_target) tg$value else NULL,
        label = .pl_stmt_label(expr, tg, is_target, s$stmts[[sid]])
      )
      id <- .pl_adopt(s, value, fp, where = "stmt", name = nm, target = target,
                      static = if (is_target) static else character(), id = id)
    }
    .pl_bind(s, nm, id, value)
    stmt <- s$stmts[[sid]]
    stmt$assigned <- union(stmt$assigned, nm)
    s$stmts[[sid]] <- stmt
  }

  gone <- setdiff(names(s$bound), live)
  if (length(gone)) s$bound[gone] <- NULL
  s$seen <- s$seen[intersect(names(s$seen), live)]
  s$lost <- lost
  s$unplaced <- character()
  # A table is known by its step from now on.
  s$made[live] <- NULL
  .pl_listed_items(s)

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
    # In a block or a loop that may be about anything.
    several <- rlang::is_call(expr, c("{", "if", "for", "while", "repeat"))
    head <- if (!several) .pl_head_name(expr)
    return(if (!is.null(head)) paste0(head, "()"))
  }
  if (isTRUE(tg$inplace) && is.call(expr) && length(expr) >= 3L) {
    return(paste0(.pl_deparse(expr[[2L]], 80L), " <- \u2026"))
  }
  value <- .pl_given(tg$value)
  # A block that ends with a name says how its value was made further up.
  if (is.null(value) || (is.symbol(value) && !is.symbol(tg$value))) return(NULL)
  head <- .pl_head_name(value)
  if (!is.null(head)) paste0(head, "()") else .pl_deparse(value, 70L)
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
  # What a reader was pointed at is asked nothing unless it is in memory. It is
  # then not known which file that was.
  if (.pl_is_away(path)) return(other(paste0("<", path$type, ">"), "unread"))
  if (!.pl_in_memory(path)) return(other(paste0("<", typeof(path), ">"), "unread"))
  if (inherits(path, "tidyaudit_source")) {
    return(other(if (identical(path$kind, "command")) "<command>" else "<inline data>",
                 path$kind))
  }
  # readr and its relatives read `I()`, raw bytes and any text holding a line
  # break as the data itself; no file is named by text with a line break in it.
  # The bytes are compared, for a path need not be valid text.
  if (is.raw(path) || inherits(path, "AsIs") ||
      (is.character(path) && any(grepl("[\r\n]", path, useBytes = TRUE)))) {
    return(other("<inline data>", "inline"))
  }
  if (!is.character(path) || length(path) != 1L || is.na(path)) {
    return(other(paste0("<", class(path)[[1L]], ">")))
  }
  # An empty name is how base writers are told to print.
  if (!nzchar(path)) return(other("<console>"))
  # A copy, for the reason given at .pl_col_names(): a script may keep its paths
  # in a data.table, and change them in place once it has read a file.
  path <- path[seq_along(path)]
  if (grepl("^(https?|ftp|s3|gs)://", path, useBytes = TRUE)) {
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
# The writer's frame may still hold it. Many writers turn their input into
# something of their own as they go (write.table() makes text of its dates, in
# a copy, and arrow a Table of the whole), and then it is found the way it was
# passed: in the variable the call names, or, when the call wraps a tracked
# verb, in the result that verb has just left waiting.
.pl_written <- function(s, rec, spec, frame, orig) {
  expr <- .pl_arg_expr(rec, orig, spec$data, rec$caller)
  value <- .pl_frame_get(frame, spec$data, raw = TRUE)
  own <- .pl_is_df(value) && .pl_attributes_in_memory(value)
  met <- own && !is.null(.pl_find(s, .pl_fp(value, deep = FALSE)))
  if (!met) {
    # The variable may hold another table by now, and the function that was
    # called may be one of the script's own.
    fits <- function(nrow, names) {
      !own || (identical(.pl_nrow(value), nrow) && identical(.pl_col_names(value), names))
    }
    given <- .pl_passed(expr, rec$caller)
    if (.pl_is_df(given) && (!.pl_attributes_in_memory(given) ||
                             fits(.pl_nrow(given), .pl_col_names(given)))) {
      value <- given
      own <- FALSE
    } else {
      made <- .pl_just_made(s, rec, expr)
      if (!is.null(made)) return(made)
    }
  }
  if (!.pl_any_table(value)) return(NULL)
  # A table of which nothing can be read is not followed into the file.
  if (!.pl_followable(s, value, paste0("what ", spec$fn, "() wrote"))) return(NULL)
  rec$writes <- TRUE
  id <- .pl_resolve(s, value, rec = rec, hint = expr)
  node <- s$nodes[[id]]
  if (identical(node$op, "source") && is.null(node$name)) s$unplaced <- union(s$unplaced, id)
  # saveRDS() writes a table as it is. The others may have changed it by now.
  if (own && !met && !identical(spec$fn, "saveRDS")) {
    s$nodes[[id]] <- .pl_writers_copy(s$nodes[[id]])
  }
  list(id = id, nrow = .pl_nrow(value), ncol = .pl_ncol(value))
}

# The step of a table that is known only as the writer left it. A writer makes
# text of dates and the like: what type the columns were is not known.
.pl_writers_copy <- function(node) {
  node$writers_copy <- TRUE
  if (length(node$changes)) node$changes$types <- list()
  node
}

# What an argument was given, when that can be had without running anything:
# the value of a variable, of `..1`, of `get("d")` or of `dplyr::storms`, an
# element of a plain list or environment (`l$orders`, `l[[i]]`), or a table that
# do.call() has put into the call. Anything else is the `tidyaudit_missing`
# marker.
.pl_passed <- function(expr, env) {
  if (rlang::is_call(expr, c("::", ":::"), n = 2L)) {
    return(.pl_package_value(as.character(expr[[2L]]), as.character(expr[[3L]])))
  }
  if (rlang::is_call(expr, "get", n = 1L, ns = "") &&
      identical(.pl_safe_value(expr[[1L]], env, raw = TRUE), base::get)) {
    name <- .pl_safe_value(expr[[2L]], env)
    expr <- if (rlang::is_string(name) && nzchar(name)) as.symbol(name)
  }
  if (is.symbol(expr)) {
    at <- sub("^[.][.]([0-9]+)$", "\\1", as.character(expr))
    if (identical(at, as.character(expr))) return(.pl_safe_value(expr, env, raw = TRUE))
    # The call has read what is behind `..1`, so the value is there.
    quo <- as.list(.pl_capture(env, raw = TRUE))[as.integer(at)][[1L]]
    read <- rlang::is_quosure(quo) && identical(rlang::quo_get_env(quo), emptyenv())
    return(if (read) rlang::quo_get_expr(quo) else .pl_missing)
  }
  if (!rlang::is_call(expr, c("$", "[["), n = 2L)) {
    return(if (.pl_is_df(expr)) expr else .pl_missing)
  }
  holder <- .pl_passed(expr[[2L]], env)
  at <- expr[[3L]]
  if (is.symbol(at)) at <- if (rlang::is_call(expr, "$")) as.character(at) else .pl_safe_value(at, env)
  # A class can give anything for `$`, and have a method for what is asked here.
  if (is.object(holder) || is.object(at) || !(is.character(at) || is.numeric(at)) ||
      length(at) != 1L) {
    return(.pl_missing)
  }
  if (is.environment(holder)) {
    return(if (is.character(at)) .pl_frame_get(holder, at, raw = TRUE))
  }
  if (!is.list(holder) || !.pl_attributes_in_memory(holder)) return(.pl_missing)
  tryCatch(.subset2(holder, at), error = function(e) .pl_missing)
}

# What a package holds by a name, or the `tidyaudit_missing` marker if that cannot be
# had without running anything: some make theirs anew at each look.
.pl_package_value <- function(pkg, name) {
  ns <- tryCatch(asNamespace(pkg), error = function(e) NULL)
  if (is.null(ns)) return(.pl_missing)
  for (env in list(ns, ns[[".__NAMESPACE__."]]$lazydata)) {
    if (is.environment(env) && exists(name, envir = env, inherits = FALSE)) {
      return(.pl_frame_get(env, name, raw = TRUE) %||% .pl_missing)
    }
  }
  .pl_missing
}

# The result of the tracked verb that is the argument `expr` of a call, when it
# has not gone anywhere else, as .pl_written() returns it. NULL if there is none.
.pl_just_made <- function(s, rec, expr) {
  waiting <- .pl_dangling(s, rec$seq0)
  if (length(waiting) != 1L) return(NULL)
  # The call has to be the verb's own, or end with it: `filter(d, x)$col` hands
  # on a column, not the table.
  verb <- .pl_given(expr)
  while (rlang::is_call(verb, "%>%", n = 2L)) verb <- .pl_given(verb[[3L]])
  node <- s$nodes[[waiting]]
  if (!is.call(verb) || !identical(.audit_call_name(verb[[1L]]), node$op) ||
      !.pl_follows(verb, rec$caller)) return(NULL)
  assign(waiting, TRUE, envir = s$consumed)
  list(id = waiting, nrow = node$nrow, ncol = node$ncol)
}

# TRUE if the function that a call names is one that the audit follows, and not one
# of the script's own with the same name.
.pl_follows <- function(call, env) {
  name <- .audit_call_name(call[[1L]])
  if (!length(.pl_by_name[[name]])) return(FALSE)
  if (is.call(call[[1L]])) {
    return(paste0(as.character(call[[1L]][[2L]]), "::", name) %in% .pl_by_name[[name]])
  }
  !is.function(.pl_safe_value(as.symbol(name), env, raw = TRUE))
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
  # A path given by a value that is not in memory is not read: the table went
  # to a file the audit cannot name, and what is said of files (one written
  # twice, an input overwritten) was not looked at for it.
  if (.pl_is_away(path)) {
    node <- s$nodes[[id]]
    node$wrote_away <- unique(c(node$wrote_away, spec$fn))
    s$nodes[[id]] <- node
  }
  # Adding to a file keeps what was in it; anything else replaces it. Which of
  # the two it was matters to a file that this run has written already.
  append <- .pl_frame_flag(frame, "append")
  if (is.na(append) && length(known$written_by)) {
    node <- s$nodes[[id]]
    node$append_away <- unique(c(node$append_away, spec$fn))
    s$nodes[[id]] <- node
  }
  f <- .pl_file(s, path)
  f$written_by <- union(f$written_by, id)
  s$files[[f$key]] <- f
  s$io[[length(s$io) + 1L]] <- list(
    type = "write", op = spec$fn, node = id, file = f$id, stmt = s$stmt,
    script = s$script, nrow = written$nrow, ncol = written$ncol,
    overwrote_input = overwrote, append = append
  )
  invisible(NULL)
}
