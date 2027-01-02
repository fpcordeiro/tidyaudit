# Pipeline audit: what the lines of a block do.
#
# The audit looks at the variables of a script when a statement is over. A loop, or any
# other block, is one statement, and by its end most of what its lines made is gone:
#
#   for (f in files) {
#     d <- read.csv(f)
#     d <- d[d$ok, ]
#   }
#
# So a block is run with a note of the audit's before each of its lines, which says no more
# than that this one comes next. The lines stay as they are, and so does the value of the
# block. It tells what each variable was made from, and no table is kept for it.
#
# What is known is in `s$made`, by variable: the steps it was made from (`from`), the object
# it held then (`at`), whether that was a table or a list of tables (`kind`), and the last
# steps before the line and in it (`seq0`, `seq1`). Once the variable holds another object,
# something else has set it, and nothing is known. A table in a list or an environment goes by
# no name: those are in `s$items`, by address.

# The calls whose lines are followed, those that are handed code to run, and those that give a
# variable the value of a block: `d <- tryCatch({ x <- f(); x[1:3, ] }, ...)`. Not a part of
# what the variable holds: an error of `d$v <- { ... }` gives the whole call.
.pl_block_calls <- c("{", "if", "for", "while", "repeat")
.pl_block_takers <- c("try", "tryCatch", "suppressWarnings", "suppressMessages")
.pl_block_sets <- c("<-", "=", "<<-")

# A loop is followed for this many turns, and then runs its lines without the notes. It can
# have a million turns, and of one statement only so many steps are kept (`max_stmt_nodes`).
# One in another loop begins anew in each turn of that one, up to ten times as many in all.
.pl_max_turns <- 200L

# The code of a statement as it is run: the script's own, and for a block with the notes.
.pl_with_notes <- function(s, code, env) {
  name <- function(code) {
    if (is.call(code) && is.symbol(code[[1L]])) as.character(code[[1L]]) else ""
  }
  known <- c(.pl_block_calls, .pl_block_takers, .pl_block_sets)
  # The blocks that `tryCatch()` and the like are handed. Only what is in braces: the
  # message of `try()` quotes what it was given, as far as the first brace. An error in
  # `finally` gives the whole call, so such a call is run as it is.
  blocks <- function(code) {
    !"finally" %in% names(code) & vapply(as.list(code), function(arg) {
      identical(name(arg), "{") || name(arg) %in% .pl_block_takers && has_lines(arg)
    }, logical(1L))
  }
  has_lines <- function(code) {
    fn <- name(code)
    if (!fn %in% known) return(FALSE)
    if (fn %in% .pl_block_sets) {
      return(length(code) == 3L && is.symbol(code[[2L]]) && has_lines(code[[3L]]))
    }
    fn %in% .pl_block_calls || any(blocks(code))
  }
  if (!identical(env, s$env)) return(code)
  notes <- new.env(parent = emptyenv())
  notes$session <- s
  if (!has_lines(code)) {
    # It is a line itself. Only what it takes out of a list has to be looked at before it runs.
    notes$code <- list(s$stmts[[s$stmt]]$expr)
    s$stmts[[s$stmt]]$notes <- notes
    .pl_next_line(notes, 1L)
    return(code)
  }
  # A script can have a function of its own by one of these names.
  known <- Filter(function(fn) identical(get0(fn, envir = env), get(fn, envir = baseenv())), known)
  if (!all(.pl_block_calls %in% known)) return(code)

  call_to <- function(...) as.call(list(...))
  around <- new.env(parent = emptyenv())
  kept <- list()
  keep <- function(code) {
    kept[length(kept) + 1L] <<- list(code)
    length(kept)
  }
  # These go into the code. They are short, since a traceback can show them.
  next_line <- function(k) .pl_next_line(notes, k)
  next_turn <- function(turns, k) .pl_next_turn(notes, turns, k)
  look_at <- function(k) .pl_asked(notes, k)
  # A line that has lines of its own sets nothing but by those. A block that has a function
  # of its own by one of these names is run as it is.
  note <- function(line, whole = NULL) {
    if (has_lines(line)) return(call_to(next_line, keep(NULL)))
    line <- part_of(whole, line)
    if (any(.pl_targets(.pl_assignment(line))$targets %in% known)) stop("not R's own")
    call_to(next_line, keep(line))
  }
  # Where R cannot go by the value of a condition, its error gives the whole call. So the
  # value is looked at before, and the error gives the call as the script has it. `[[<-`
  # evaluates it where it stands, with no function in between.
  #
  # It is a line of its own: `while (nrow(d <- next_page()) > 0)`. That of a loop is asked
  # in every turn, and looked at as a line as long as the loop is followed.
  asked <- function(part, code, turns = NULL) {
    if (identical(part, TRUE) || identical(part, FALSE)) return(part)
    line <- note(part)
    if (!is.null(turns)) line <- call("if", call_to(`[[`, turns, "on"), line)
    call("{", line, call_to(`[[<-`, notes, "value", part), call_to(look_at, keep(code)))
  }
  # A branch and the body of a loop can do without braces. `at` is where the line stands
  # that they are part of: R tells a function which it calls from there.
  braced <- function(code, at, whole = NULL) {
    if (identical(name(code), "{")) return(followed(code, whole = whole))
    if (!is.call(code) && is.null(whole)) return(code)
    out <- call("{", note(code, whole), followed(code, at, whole))
    if (!is.null(at)) attr(out, "srcref") <- rep(list(at), 3L)
    out
  }
  # The body of a loop: with the notes as long as its turns are followed, then as it is.
  # What a loop goes through is what its variable is made from.
  turned <- function(body, turns, sets, at) {
    turn <- call_to(next_turn, turns, if (!is.null(sets)) keep(sets))
    call("if", call("if", call_to(`[[`, turns, "on"), turn, FALSE), braced(body, at), body)
  }
  # A block can be part of a line: it gives the value of `d <- if (...) ... else ...`. Then
  # `whole` puts one of its lines where the block is, and that is what the last one does.
  part_of <- function(whole, line) {
    if (is.null(whole)) return(line)
    if (!name(line) %in% .pl_block_sets) return(whole(line))
    line[3L] <- list(part_of(whole, line[[3L]]))
    line
  }
  in_place <- function(code, i, whole) {
    function(line) {
      code[i] <- list(line)
      part_of(whole, code)
    }
  }
  followed <- function(code, at = NULL, whole = NULL) {
    if (!has_lines(code)) return(code)
    fn <- name(code)
    if (identical(fn, "{")) {
      lines <- as.list(code)[-1L]
      refs <- attr(code, "srcref")
      out <- as.call(c(code[[1L]], unlist(lapply(seq_along(lines), function(i) {
        whole <- if (i == length(lines)) whole
        list(note(lines[[i]], whole), followed(lines[[i]], refs[[i + 1L]], whole))
      }), recursive = FALSE)))
      attributes(out) <- attributes(code)
      attr(out, "srcref") <- refs[c(1L, rep(seq_along(lines) + 1L, each = 2L))]
      return(out)
    }
    out <- code
    last <- length(code)
    if (fn %in% .pl_block_sets) {
      out[[3L]] <- followed(code[[3L]], at, in_place(code, 3L, whole))
      return(out)
    }
    if (fn %in% .pl_block_takers) {
      for (i in which(blocks(code))) {
        out[[i]] <- followed(code[[i]], whole = if (!is.null(whole)) in_place(code, i, whole))
      }
      return(out)
    }
    if (identical(fn, "if")) {
      for (i in 3:last) out[i] <- list(braced(code[[i]], at, whole))
      out[[2L]] <- asked(code[[2L]], code)
      return(out)
    }
    turns <- new.env(parent = emptyenv())
    turns$on <- TRUE
    turns$n <- turns$all <- 0L
    around$inner <- c(around$inner, list(turns))
    outer <- around
    around <<- turns
    first <- length(kept) + 1L
    sets <- if (identical(fn, "for")) call("<-", code[[2L]], code[[3L]])
    out[[last]] <- turned(code[[last]], turns, sets, at)
    if (last > 2L) out[[last - 1L]] <- asked(code[[last - 1L]], code, if (is.null(sets)) turns)
    turns$sets <- unlist(lapply(kept[first:length(kept)], function(line) {
      .pl_targets(.pl_assignment(line))$targets
    }))
    around <<- outer
    out
  }
  # Code that is nested too deep for this is run as it is. So is code with a value written
  # into it that is not in memory: that one is not looked at.
  tryCatch({
    if (!.pl_in_memory(code)) stop("not in memory")
    out <- followed(code)
    notes$code <- kept
    notes$lines <- vector("list", length(kept))
    notes$far <- .pl_far_sets(code)
    s$stmts[[s$stmt]]$notes <- notes
    out
  }, error = function(e) code)
}

# The value of a condition, or what a loop goes through.
.pl_asked <- function(notes, k) {
  value <- notes$value
  # Nearly always so, and asked in every turn of a `while`.
  if (identical(value, TRUE) || identical(value, FALSE)) return(value)
  notes$value <- NULL
  code <- notes$code[[k]]
  loop <- rlang::is_call(code, "for")
  if (loop) {
    if (is.null(value) || is.atomic(value) || is.list(value)) return(value)
    # R sets the variable of a loop before it looks at what to go through.
    nm <- as.character(code[[2L]])
    env <- notes$session$env
    if (exists(nm, envir = env, inherits = FALSE) && bindingIsLocked(nm, env)) return(value)
    assign(nm, NULL, envir = env)
  }
  as_written <- function(cnd) {
    cnd$call <- code
    cnd
  }
  withCallingHandlers(
    if (loop) {
      for (i in value) break
      value
    } else {
      if (value) TRUE else FALSE
    },
    error = function(e) stop(as_written(e)),
    # Before R 4.2 a condition of several values was no error.
    warning = function(w) {
      warning(as_written(w))
      tryInvokeRestart("muffleWarning")
    }
  )
}

# What a line sets, and what it names.
#   part     it changes a part of what the variable holds: `d$v <- 1`
#   deep     it changes a part of what is in a list: `tables$north$v <- 1`
#   place    where in a list or an environment it changes something: `tables$north`
#   borrows  a step that ran in it gave it no more than a column, or helped to choose rows:
#            `b[b$id %in% dplyr::filter(a, ok)$id, ]`
#   names    the variables that are given to it as tables, of all that it mentions
#   picks    what it takes out of a variable by name or number: `tables$north`, `parts[[k]]`.
#            These go by their text in the other fields. `holders` has the variables
#   some     variables that it takes something out of, and nobody can tell what: `parts[ok]`,
#            `head(parts, 2)`
#   calls    the functions that it calls, and what can be one named as text:
#            `do.call("clean", list(d))`
#   inside   what stands in brackets. Mostly it chooses rows, but data.table joins a table that
#            stands there: `look[d]`
#   open     it calls a function that it takes from somewhere: `tools$clean(d)`. Or a handler
#            sets the same variable, and nobody can tell which of the two it was:
#            `tryCatch({ d <- f(x) }, error = function(e) d <<- old)`
#   own      what the variable held before can have gone in
#   says     every name in it
#   each     every name in each argument of `list()`, if that is what it calls
#
# `far` is what functions written in the same statement set outside of themselves.
.pl_read_line <- function(code, far = .pl_far_sets(code)) {
  code <- .pl_assignment(code)
  if (rlang::is_call(code, "%<>%", n = 2L)) {
    code <- call("<-", code[[2L]], call("%>%", code[[2L]], code[[3L]]))
  }
  tg <- .pl_targets(code)
  if (!length(tg$targets)) return(list(sets = character()))
  part <- isTRUE(tg$inplace)
  picks <- list()
  as_names <- function(code) {
    if (!is.call(code)) return(code)
    if (.pl_is_pick(code)) {
      picks[[deparse1(code)]] <<- code
      return(as.name(deparse1(code)))
    }
    parts <- as.list(code)
    calls <- vapply(parts, is.call, logical(1L))
    calls[[1L]] <- FALSE
    parts[calls] <- lapply(parts[calls], as_names)
    as.call(parts)
  }
  # A function is looked into when it is called.
  value <- if (!rlang::is_call(tg$value, "function")) as_names(.pl_unscoped(tg$value))
  root <- value
  while (rlang::is_call(root, c("[", "[[", "$", "@", "(", .pl_block_takers)) && length(root) > 1L) {
    root <- root[[2L]]
  }
  mentions <- calls <- texts <- some <- inside <- inner <- character()
  far <- any(tg$targets %in% far)
  open <- far
  walk <- function(code) {
    if (is.symbol(code)) mentions <<- c(mentions, setdiff(as.character(code), inner))
    if (is.character(code)) texts <<- c(texts, code)
    if (!is.call(code)) return()
    # What is set on the way is not what was there before.
    if (rlang::is_call(code, .pl_block_sets, n = 2L) && is.symbol(code[[2L]])) {
      walk(code[[3L]])
      inner <<- c(inner, as.character(code[[2L]]))
      return()
    }
    head <- code[[1L]]
    while (rlang::is_call(head, "(")) head <- head[[2L]]
    if (is.symbol(head)) {
      calls <<- c(calls, as.character(head))
    } else if (!rlang::is_call(head, c("::", ":::"))) {
      if (!rlang::is_call(head, "function")) open <<- TRUE
      walk(head)
    }
    args <- as.list(code)[-1L]
    if (rlang::is_call(code, c("$", "[[", "[")) && is.symbol(args[[1L]])) {
      some <<- c(some, as.character(args[[1L]]))
    }
    if (rlang::is_call(code, .pl_choosers)) {
      some <<- c(some, as.character(Filter(is.symbol, args)))
    }
    if (rlang::is_call(code, "[") && length(args) > 1L && is.symbol(args[[2L]])) {
      inside <<- c(inside, setdiff(as.character(args[[2L]]), ""))
    }
    # After `$` comes the name of a column.
    if (rlang::is_call(code, c("$", "@", "::", ":::"))) args <- args[1L]
    for (arg in args) if (!rlang::is_missing(arg)) walk(arg)
  }
  walk(value)
  # In `dplyr::storms` there is no variable.
  names <- intersect(c(.audit_value_symbols(value), .audit_value_symbols(.pl_as_calls(value))),
                     mentions)
  holders <- vapply(picks, function(code) as.character(code[[2L]]), character(1L))
  vars <- unique(c(setdiff(mentions, names(picks)), holders))
  into <- place <- if (part) code[[2L]]
  while (length(place) > 1L && !.pl_is_pick(place)) place <- place[[2L]]
  # `setNames(list(x, y), names)` is a list as well.
  named <- rlang::is_call(tg$value, "setNames", n = 2L) && is.call(tg$value[[2L]])
  made <- if (named) tg$value[[2L]] else tg$value
  each <- if (!part && rlang::is_call(made, c("list", "lst"))) {
    lapply(seq_along(made)[-1L], function(i) all.names(made[i], unique = TRUE))
  }
  list(sets = tg$targets, part = part, deep = is.call(into) && is.call(into[[2L]]),
       borrows = part || is.symbol(root), names = names, mentions = unique(mentions),
       vars = vars, picks = picks, holders = holders, some = some,
       calls = unique(c(calls, texts)), inside = inside, open = open,
       own = part || far || any(tg$targets %in% vars), says = all.names(value, unique = TRUE),
       place = if (.pl_is_pick(place)) place, each = each)
}

# Functions that leave out some of a list.
.pl_choosers <- c("head", "tail", "Filter", "Find", "keep", "discard", "detect", "pluck")

# `tables$north`, `tables[["north"]]`, `parts[[2]]` or `parts[[k]]`.
.pl_is_pick <- function(code) {
  if (!rlang::is_call(code, c("$", "[["), n = 2L) || !is.symbol(code[[2L]])) return(FALSE)
  at <- code[[3L]]
  is.numeric(at) || (is.symbol(at) || is.character(at)) && all(nchar(at, "bytes") %in% 1:200)
}

# Code with its operators written as calls, which are looked into for the tables they are given:
# `data.frame(id = new$id, change = new$v - old$v)`. So is a data.table join:
# `look[d, on = "id"]`.
.pl_as_calls <- function(code) {
  if (!is.call(code)) return(code)
  parts <- as.list(code)
  if (rlang::is_call(code, "[") && "on" %in% names(parts)) parts <- parts[1:3]
  if (length(parts) < length(code) || rlang::is_call(code, .audit_operator_ops)) {
    parts[[1L]] <- quote(list)
  }
  calls <- vapply(parts, is.call, logical(1L))
  parts[calls] <- lapply(parts[calls], .pl_as_calls)
  as.call(parts)
}

# The assignment that a line makes, be it in `try(d <- f(x))` or `nrow(d <- f(x)) > 0`. NULL
# if it makes none, or has lines of its own.
.pl_assignment <- function(code) {
  if (rlang::is_call(code, c("<-", "=", "<<-", "assign", "%<>%"))) return(code)
  if (!is.call(code) || rlang::is_call(code, c("function", .pl_block_calls))) return(NULL)
  for (part in as.list(code)[-1L]) {
    found <- if (!missing(part)) .pl_assignment(part)
    if (!is.null(found)) return(found)
  }
  NULL
}

# What the functions in some code set outside of themselves: `function(e) d <<- old`. Not
# so `d <<- NULL`, which leaves no table.
.pl_far_sets <- function(code, inside = FALSE) {
  if (!is.call(code) || !"<<-" %in% all.names(code, unique = TRUE)) return(character())
  tg <- if (inside && rlang::is_call(code, "<<-")) .pl_targets(code)
  sets <- if (isTRUE(tg$inplace) || is.language(tg$value)) tg$targets
  inside <- inside || rlang::is_call(code, "function")
  for (part in as.list(code)) if (!missing(part)) sets <- c(sets, .pl_far_sets(part, inside))
  sets
}

# The variables of a function that are its own: it sets them, and has not read them before.
.pl_own_vars <- function(code) {
  own <- read <- character()
  walk <- function(code) {
    if (is.symbol(code)) read <<- c(read, as.character(code))
    if (!is.call(code)) return()
    parts <- as.list(code)[-1L]
    if (rlang::is_call(code, c("<-", "=", "for")) && is.symbol(code[[2L]])) {
      walk(code[[3L]])
      own <<- c(own, setdiff(as.character(code[[2L]]), read))
      parts <- parts[-(1:2)]
    }
    for (part in parts) if (!missing(part)) walk(part)
  }
  walk(code)
  unique(own)
}

# A line without the names that mean something else inside a function written in it: its
# parameters and its own variables. NULL stands for those.
.pl_unscoped <- function(code) {
  if (!is.call(code)) return(code)
  # As a list: a call is walked from its beginning for each of its parts.
  parts <- as.list(code)
  inner <- if (rlang::is_call(code, "function")) 3L else if (rlang::is_call(code, "local")) 2L
  if (!is.null(inner) && length(parts) >= inner) {
    own <- c(if (inner == 3L) names(parts[[2L]]), .pl_own_vars(parts[[inner]]))
    nothing <- stats::setNames(vector("list", length(own)), own)
    parts[inner] <- list(do.call(substitute, list(parts[[inner]], nothing)))
  }
  calls <- vapply(parts, is.call, logical(1L))
  parts[calls] <- lapply(parts[calls], .pl_unscoped)
  as.call(parts)
}

# Before line `k` of a block: the one that ran last is over. With `loop` it is the variable
# of a loop that is set.
.pl_next_line <- function(notes, k, loop = FALSE) {
  s <- notes$session
  if (isTRUE(notes$off) || !identical(.pl$session, s)) return(invisible(NULL))
  t0 <- .pl_now()
  on.exit({
    s$paused <- FALSE
    s$overhead <- s$overhead + (.pl_now() - t0)
  })
  s$paused <- TRUE
  .pl_own_code(s, "warning between the lines of a block", tryCatch({
    .pl_line_over(s, notes)
    line <- notes$lines[[k]] %||% .pl_read_line(notes$code[[k]], notes$far)
    notes$lines[[k]] <- line
    if (length(line$sets)) {
      line$loop <- loop
      line$held <- .pl_held(s, unique(c(line$sets, line$vars)))
      line$picked <- .pl_picked(s, line)
      line$at <- if (!is.null(line$place)) .pl_pick_at(s, line$place)
      line$seq0 <- s$node_seq
      notes$now <- line
      if (!line$part) for (nm in line$sets) .pl_keep_item(s, nm, line$held[[nm]])
    }
  }, error = function(e) {
    # A limit that the script has set ran out. That it did so here is chance.
    if (.pl_time_is_up(e)) stop(e)
    notes$off <- TRUE
    said <- "could not follow the lines of a statement"
    if (!.pl_note_text(s, said, e) %in% s$notes) .pl_note(s, said, e)
  }))
  invisible(NULL)
}

.pl_time_is_up <- function(e) {
  said <- c("reached elapsed time limit", "reached CPU time limit",
            "reached session elapsed time limit", "reached session CPU time limit")
  conditionMessage(e) %in% c(said, gettext(said, domain = "R"))
}

# Before a turn of a loop. FALSE once it has had too many to follow: what its lines set is
# not known from then on, and another object can come to lie where one of those was.
.pl_next_turn <- function(notes, turns, k = NULL) {
  turns$n <- turns$n + 1L
  turns$all <- turns$all + 1L
  turns$on <- turns$n <= .pl_max_turns && turns$all <= 10L * .pl_max_turns
  for (inner in turns$inner) {
    inner$n <- 0L
    inner$on <- TRUE
  }
  if (!turns$on) {
    notes$now <- NULL
    notes$session$made[turns$sets] <- NULL
  } else if (!is.null(k)) {
    .pl_next_line(notes, k, loop = TRUE)
  }
  turns$on
}

.pl_line_over <- function(s, notes) {
  line <- notes$now
  notes$now <- NULL
  if (!is.null(line)) .pl_note_made(s, line)
  invisible(NULL)
}

# A statement is over: so is its last line, or the one line that it is. At the prompt
# nothing could be looked at before it ran.
.pl_lines_over <- function(s, stmt) {
  if (!is.null(stmt$notes)) return(.pl_line_over(s, stmt$notes))
  if (is.null(stmt$expr)) return(invisible(NULL))
  line <- .pl_read_line(stmt$expr)
  line$seq0 <- stmt$seq0
  if (length(line$sets)) .pl_note_made(s, line)
}

# The objects that variables hold, by address. NA for one that cannot be looked at.
.pl_held <- function(s, names) {
  vapply(stats::setNames(nm = names), function(nm) {
    # Before R 4.6 it is an error to ask about a variable that does not exist.
    can <- exists(nm, envir = s$env, inherits = FALSE) && .pl_readable(s$env, nm)
    if (can) rlang::obj_address(get0(nm, envir = s$env, inherits = FALSE)) else NA_character_
  }, character(1L))
}

# Note what the variables that a line has set were made from. Each step has a role:
#   x     its result is what the variable is made of
#   ref   a table that the line names
#   col   a table that gave no more than a vector, which the line names
#   way   a table that a function uses without being given it. It counts as one that is named
#         where nothing else is known, and no line is drawn for it otherwise.
#   some  one of several, and nobody can tell which. No line is drawn for it.
# NA is for what is not known.
.pl_note_made <- function(s, line) {
  now <- .pl_held(s, line$sets)
  new <- .pl_dangling(s, line$seq0)
  as_is <- new[vapply(new, function(id) s$nodes[[id]]$addr %in% now, logical(1L))]
  # A function that writes the table it gives can have steps that are about something else.
  # There only those count that the line itself calls.
  written <- any(vapply(s$unplaced, function(id) isTRUE(s$nodes[[id]]$addr %in% now), logical(1L)))
  if (written) new <- Filter(function(id) s$nodes[[id]]$op %in% line$says, new)
  before <- NULL
  if (length(as_is)) {
    from <- c(x = as_is[[1L]])
  } else {
    of <- function(names) {
      told <- names %in% names(line$picked)
      from <- line$picked[names[told]]
      names <- names[!told]
      out_of <- names %in% names(line$holders)
      names[out_of] <- line$holders[names[out_of]]
      some <- c(line$some, names[out_of])
      unlist(c(unname(from), lapply(unique(names), function(nm) {
        .pl_made_of(s, nm, line$held, nm %in% some)
      })))
    }
    # What is put into a list is there as it is.
    table <- any(vapply(line$sets[!is.na(now)], function(nm) {
      .pl_any_table(get0(nm, envir = s$env, inherits = FALSE))
    }, logical(1L)))
    borrows <- line$borrows && (table || !line$part)
    joined <- vapply(line$inside, function(nm) {
      .pl_any_table(get0(nm, envir = s$env, inherits = FALSE))
    }, logical(1L))
    named <- of(union(line$names, line$inside[joined]))
    if (!length(new) && !length(named)) named <- .pl_by_way(of(line$mentions))
    # In `rbind(f(a), b)` the table `a` went into the result of a step in `f()`.
    if (line$part || !borrows) named <- named[!named %in% .pl_went_into(s, new, line$seq0)]
    names(new) <- rep(if (borrows) "ref" else "x", length(new))
    from <- c(character(), if (!borrows) new, named, if (borrows) new, .pl_used_by(s, line$calls))
    if (isTRUE(line$loop)) from <- .pl_one_of(from)
    if (line$open || any(line$calls %in% .pl_unseen_uses)) from <- c(from, x = NA)
    if (line$part) before <- of(line$sets)
  }
  known <- function(from) {
    # A vector can be a column of some table. That counts where no table is known.
    if (!all(is.na(from))) from <- from[names(from) != "vector"]
    if (!any(names(from) %in% .pl_drawn)) names(from)[names(from) == "way"] <- "ref"
    .pl_once(from)
  }
  for (i in seq_along(line$sets)) {
    nm <- line$sets[[i]]
    if (is.na(now[[i]])) next
    # A line that an error stopped has set nothing.
    if (!line$part && !isTRUE(line$loop) && identical(line$held[[nm]], now[[i]])) next
    kind <- .pl_kind_of(get0(nm, envir = s$env, inherits = FALSE), s$env)
    told <- if (identical(kind, "unread")) c(x = NA_character_) else known(c(before, from))
    places <- NULL
    if (identical(kind, "table") && !line$part && !length(as_is) &&
          !(is.null(s$items[[now[[i]]]]) && is.null(s$addr[[now[[i]]]]))) {
      # One that is known: `for (part in parts)`.
      fp <- .pl_known_by(get0(nm, envir = s$env, inherits = FALSE))
      told <- .pl_item_from(s, fp) %||% told
    } else if (identical(kind, "tables") || line$part && length(s$made[[nm]]$places)) {
      places <- .pl_places(get0(nm, envir = s$env, inherits = FALSE))
      # The lists that some of these tables were in before: `Filter(nrow, parts)`. Another one
      # is then made from some of what they had: `fix(tables, "north")`.
      lists <- if (line$part) nm else Filter(function(other) {
        any(setdiff(places, "") %in% .pl_places_before(s, other, line))
      }, line$vars)
      mixed <- !line$part && length(lists)
      .pl_note_items(s, nm, places, line, if (mixed) .pl_one_of(known(from)) else known(from))
      # A table that is no longer in the list counts no more.
      told <- c(before, from)
      for (other in lists) {
        old <- .pl_places_before(s, other, line)
        if (all(setdiff(old, "") %in% places) || .pl_some_gone(s, old, places, line)) {
          had <- .pl_made_of(s, other, line$held)
          told <- c(.pl_still_from(s, had, old, places), told[!told %in% had])
        }
      }
      told <- known(told)
    }
    s$made[[nm]] <- if (!is.null(kind)) {
      list(from = told, at = now[[i]], kind = kind, places = places, own = line$own,
           seq0 = line$seq0, seq1 = s$node_seq)
    }
  }
  invisible(NULL)
}

# A table in a list goes by no name: `bind_rows(parts)`. So what is known of it is kept by the
# object in `s$items`, and it is known again as a step knows its table.
.pl_keep_item <- function(s, name, at) {
  made <- s$made[[name]]
  if (!identical(made$kind, "table") || !identical(made$at, at)) return(invisible(NULL))
  fp <- .pl_known_by(get0(name, envir = s$env, inherits = FALSE))
  if (!is.null(fp)) {
    s$items[[at]] <- c(list(from = made$from), fp[c("nrow", "col_addr", "col_guard")])
  }
  invisible(NULL)
}

# A table that can be followed (see .pl_followable()), and what it is known again by.
.pl_is_table <- function(value) .pl_is_df(value) && .pl_attributes_in_memory(value)
.pl_known_by <- function(value) if (.pl_is_table(value)) .pl_fp(value, deep = FALSE)

.pl_item <- function(s, fp) {
  item <- s$items[[fp$addr]]
  if (!is.null(item) && .pl_same(item, fp)) item
}

.pl_item_from <- function(s, fp) {
  id <- .pl_find(s, fp)
  if (is.null(id) || id %in% s$unplaced) return(.pl_item(s, fp)$from)
  stats::setNames(id, if (is.null(s$nodes[[id]]$name)) "x" else "ref")
}

# What a line takes out of lists and environments by name or number, and what that was made
# from. This is asked before it runs: `parts[[k]] <- parts[[k]][ok, ]` puts another table
# there. Left out is what cannot be told, and what is no table.
.pl_picked <- function(s, line) {
  out <- list()
  for (pick in names(line$picks)) {
    name <- line$holders[[pick]]
    if (is.na(line$held[[name]])) next
    at <- .pl_pick_at(s, line$picks[[pick]])
    there <- .pl_there(get0(name, envir = s$env, inherits = FALSE), at,
                       partly = rlang::is_call(line$picks[[pick]], "$"))
    if (is.na(there)) next
    if (!there) {
      out[pick] <- list(NULL)
    } else if (.pl_any_table(.subset2(get0(name, envir = s$env, inherits = FALSE), at))) {
      fp <- .pl_known_by(.subset2(get0(name, envir = s$env, inherits = FALSE), at))
      out[[pick]] <- if (!is.null(fp)) .pl_item_from(s, fp)
    }
  }
  out
}

# The name or the number in `parts[[k]]`, or NULL.
.pl_pick_at <- function(s, code) {
  at <- code[[3L]]
  if (is.symbol(at)) {
    at <- as.character(at)
    if (rlang::is_call(code, "$")) return(at)
    if (is.na(.pl_held(s, at))) return(NULL)
    at <- get0(at, envir = s$env, inherits = FALSE)
  }
  one <- (is.character(at) || is.numeric(at)) && !is.object(at) && .pl_length(at) == 1L
  if (one && .pl_in_memory(at) && !is.na(at)) at
}

# Whether a list or an environment has something at a place. NA if that cannot be told without
# running code, or if it is neither. In a list, `parts$no` can also be `parts$north` (`partly`).
.pl_there <- function(holder, at, partly) {
  if (is.null(at)) return(NA)
  if (is.environment(holder)) {
    if (!is.character(at)) return(NA)
    if (!exists(at, envir = holder, inherits = FALSE)) return(FALSE)
    return(if (.pl_readable(holder, at)) TRUE else NA)
  }
  if (!.pl_is_list(holder)) return(NA)
  if (is.numeric(at)) return(if (at >= 1) at < .pl_length(holder) + 1 else NA)
  names <- as.character(attr(holder, "names", exact = TRUE))
  if (at %in% names) TRUE else if (partly && any(startsWith(names, at))) NA else FALSE
}

# A list that is nothing else, and of which all but its elements is in memory.
.pl_is_list <- function(value) {
  .pl_plain_list(value) && .pl_attributes_in_memory(value) && inherits(value, "list")
}

# The tables in a list or an environment that were not in it before the line. One can be that
# of a variable that the line names, or of a step. If not, a single one is made from all that
# the line names. Of several, each argument of `list()` has made one, and otherwise each is
# made from some of it. One that was changed where it is was made from what it was made from
# before, too.
.pl_note_items <- function(s, name, places, line, from) {
  old <- .pl_places_before(s, name, line)
  new <- which(!places %in% c("", old))
  # In an environment it has set one by its name. Any other that is new is not from this line.
  at <- if (is.environment(get0(name, envir = s$env, inherits = FALSE))) line$at
  several <- length(new) > 1L && is.null(at)
  each <- if (length(line$each) == length(places)) .pl_by_argument(s, line, from)
  if (several) from <- .pl_one_of(from)
  # Nobody knows which of them it has put there.
  if (line$part && anyNA(old)) from <- c(if (several) .pl_by_way(from, "some") else from, x = NA)
  # R can change one where it is: `names(tables$north)[1] <- "id"`.
  if (line$deep && !length(new)) new <- which(nzchar(places))
  keys <- .pl_keys(get0(name, envir = s$env, inherits = FALSE))
  held <- .pl_held(s, line$vars)
  # Where each of them was: by name in an environment, and by number in a list.
  there <- rep_len(NA_character_, length(places))
  if (is.character(keys)) there <- old[keys] else if (length(old) == length(places)) there <- old
  for (i in new) {
    fp <- .pl_known_by(.subset2(get0(name, envir = s$env, inherits = FALSE), keys[[i]]))
    nm <- names(held)[held %in% fp$addr]
    told <- if (length(nm)) .pl_made_of(s, nm[[1L]], held) else .pl_item_from(s, fp)
    before <- if (line$deep) s$items[[there[[i]]]]$from %||% c(x = NA_character_)
    if (is.null(told)) {
      other <- !is.null(at) && !identical(at, keys[[i]])
      told <- if (other) c(x = NA) else if (is.null(each)) from else each[[i]]
    }
    s$items[[fp$addr]] <- c(list(from = .pl_once(c(before, told))),
                            fp[c("nrow", "col_addr", "col_guard")])
  }
}

# What each argument of `list()` was made from, of all that went into the line. It goes by the
# names in it: of variables, and of the functions whose steps these are.
.pl_by_argument <- function(s, line, from) {
  unknown <- if (anyNA(from)) c(x = NA)
  of_vars <- lapply(line$each, function(says) {
    unlist(lapply(intersect(line$vars, says), function(nm) {
      .pl_made_of(s, nm, line$held, nm %in% c(line$some, line$holders))
    }))
  })
  ops <- vapply(from, function(id) {
    step <- s$nodes[[id]]
    if (isTRUE(step$seq > line$seq0)) step$op %||% NA_character_ else NA_character_
  }, "")
  can <- lapply(line$each, function(says) {
    # A function of the script's can have used all that no variable stands for.
    own <- any(intersect(says, line$calls) %in% .pl_env_names(s$env))
    ops %in% says | own & !from %in% unlist(of_vars)
  })
  several <- Reduce(`+`, can, 0L) > 1L
  Map(function(vars, can) {
    c(vars[vars %in% from], from[can & !several], .pl_by_way(from[can & several], "some"), unknown)
  }, of_vars, can)
}

# Where the tables were that a list had before the line. NA if it was not looked at then, which
# is never done at the prompt.
.pl_places_before <- function(s, name, line) {
  was <- s$made[[name]]
  known <- !is.null(was) && identical(was$at, line$held[[name]])
  if (known) was$places %||% character() else NA_character_
}

# What the tables in a list were made from, by what is known of each. NULL if that is not
# enough to tell.
.pl_from_items <- function(s, places) {
  if (length(places) >= .pl_max_turns) return(NULL)
  each <- lapply(unname(places), function(at) s$items[[at]]$from)
  told <- vapply(each, function(from) {
    !is.null(from) && !anyNA(from) && (any(names(from) %in% .pl_drawn) || !length(from))
  }, logical(1L))
  if (all(told)) .pl_once(c(character(), unlist(each)))
}

# Whether a list has lost a table in this line: one is gone, or gave way to one that was not
# made from it. `old` is where its tables were before.
.pl_some_gone <- function(s, old, places, line) {
  from <- function(places) unlist(lapply(places, function(at) s$items[[at]]$from))
  now <- from(setdiff(places, old))
  # It can have gone in by a step: `tables$a <- dplyr::filter(tables$a, ok)`.
  used <- .pl_went_into(s, now, line$seq0)
  lost <- Filter(function(at) !any(s$addr[[at]] %in% used), setdiff(old, c("", places)))
  !all(from(lost) %in% now)
}

# What a list is made from that had the tables at `old` and has those at `places`. `from` is
# what it was made from before. Once one of them is gone, only those count that are in it.
.pl_still_from <- function(s, from, old, places) {
  if (all(setdiff(old, "") %in% places)) return(from)
  each <- lapply(unname(places[nzchar(places)]), function(at) s$items[[at]]$from)
  c(unlist(each), if (length(places) >= .pl_max_turns) c(x = NA))
}

# What is in a list goes by number, and what is in an environment by name. Of many, the first.
.pl_keys <- function(holder) {
  utils::head(if (is.environment(holder)) {
    .pl_env_names(holder)
  } else if (.pl_is_list(holder)) {
    seq_len(.pl_length(holder))
  }, .pl_max_turns)
}

# Where the tables in a list or an environment are: "" for what is none.
.pl_places <- function(holder) {
  keys <- .pl_keys(holder)
  at <- character(length(keys))
  if (is.character(keys)) names(at) <- keys
  for (i in seq_along(keys)) {
    if (.pl_is_table(.subset2(holder, keys[[i]]))) {
      at[[i]] <- rlang::obj_address(.subset2(holder, keys[[i]]))
    }
  }
  at
}

# After a statement: keep what is known of the tables that a list holds. The others are gone,
# or a variable holds them, or they are in a list in a list, where they are not followed.
.pl_listed_items <- function(s) {
  if (!length(s$items)) return(invisible(NULL))
  held <- lapply(.pl_env_names(s$env), function(nm) {
    .pl_places(get0(nm, envir = s$env, inherits = FALSE))
  })
  s$items <- s$items[intersect(names(s$items), unlist(held))]
  invisible(NULL)
}

# Whether a value is a table, one that cannot be followed, or a list with tables in it. NULL
# for a function of the script's, which is looked into when it is called.
#
# A value of the script's is not put into a variable where a function is made: that one
# would keep hold of it, and R copies what is held when the script changes it.
.pl_kind_of <- function(value, env) {
  if (.pl_any_table(value)) return(if (.pl_is_table(value)) "table" else "unread")
  if (is.function(value) && identical(environment(value), env)) return(NULL)
  if (any(nzchar(.pl_places(value)))) "tables" else "other"
}

# The roles of the tables that a line is drawn for.
.pl_drawn <- c("x", "ref", "col")

# `from` as what may have gone in by way of something else.
.pl_by_way <- function(from, role = "way") {
  if (length(from)) names(from)[names(from) %in% .pl_drawn] <- role
  from
}

# Each of them once, by the role that says most.
.pl_once <- function(from) {
  from <- from[order(!names(from) %in% .pl_drawn)]
  from[!duplicated(from)]
}

# One thing out of several, and nobody can tell which one it is.
.pl_one_of <- function(from) {
  if (sum(names(from) %in% c(.pl_drawn, "some")) > 1L) .pl_by_way(from, "some") else from
}

# Everything that went into results of a line, from before it and in it.
.pl_went_into <- function(s, ids, seq0) {
  out <- character()
  while (length(ids)) {
    parents <- setdiff(unlist(lapply(ids, function(id) s$nodes[[id]]$parents)), out)
    out <- c(out, parents)
    ids <- Filter(function(id) isTRUE(s$nodes[[id]]$seq > seq0), parents)
  }
  out
}

# What a variable was made from, as far as it is known. `held` has the objects that the
# variables held before the line that names it. Of a list, `pick` is something in it.
.pl_made_of <- function(s, name, held = NULL, pick = FALSE) {
  env <- .pl_home_of(s$env, name)
  if (is.null(env)) return(NULL)
  unknown <- c(x = NA_character_)
  made <- s$made[[name]]
  id <- s$bound[[name]]
  if (is.null(made) && !is.null(id)) {
    made <- list(from = c(ref = id), at = s$nodes[[id]]$addr %||% "", kind = "table")
  }
  if (!is.null(made) && !is.null(held) && !identical(made$at, held[[name]])) return(unknown)
  if (!.pl_readable(env, name)) return(unknown)
  value <- get0(name, envir = env, inherits = FALSE)
  if (!is.null(made)) {
    from <- made$from
    if (identical(made$kind, "tables")) from <- .pl_from_items(s, made$places) %||% from
    if (identical(made$kind, "other")) from <- .pl_by_way(from, "col")
    if (is.environment(value)) {
      # A function that is given an environment can put tables in it, or remove some.
      now <- .pl_places(value)
      fewer <- sum(nzchar(now)) < sum(nzchar(made$places))
      if (fewer) from <- .pl_still_from(s, from, made$places, now)
      if (!all(now %in% c("", made$places))) from <- c(from, unknown)
    }
    if (pick && (identical(made$kind, "tables") || .pl_is_list(value))) from <- .pl_one_of(from)
    return(from)
  }
  if (is.null(value)) return(NULL)
  if (is.function(value)) return(.pl_used_by(s, name))
  if (!is.atomic(value)) return(unknown)
  # A file name or a number.
  if (!is.object(value) && .pl_length(value) <= 1L) NULL else c(vector = NA_character_)
}

# Where the script finds a variable: among its own, in what was there before it, or in what is
# attached. NULL for what comes with a package, and for what is nowhere.
.pl_home_of <- function(env, name) {
  packages <- "^(package|imports|tools):|^(base|Autoloads)$"
  while (!identical(env, emptyenv())) {
    if (exists(name, envir = env, inherits = FALSE)) {
      return(if (!grepl(packages, environmentName(env))) env)
    }
    env <- parent.env(env)
  }
}

# Those of `ids` that one of them or of the others goes back to.
.pl_above <- function(s, ids, others) {
  if (!length(ids)) return(ids)
  first <- min(.pl_seq(s, ids))
  seen <- character()
  todo <- union(ids, others)
  while (length(todo)) {
    todo <- setdiff(unlist(lapply(todo, function(id) s$nodes[[id]]$parents)), seen)
    seen <- c(seen, todo)
    todo <- todo[.pl_seq(s, todo) > first]
  }
  intersect(ids, seen)
}

# What the functions of the script among `names` may use that they are not given, and what the
# functions may that those call. NULL if none of them is a function.
.pl_used_by <- function(s, names) {
  unknown <- c(x = NA_character_)
  there <- ls(s$env, all.names = TRUE, sorted = FALSE)
  seen <- vars <- data <- used <- character()
  names <- intersect(names, there)
  while (length(names)) {
    if (!.pl_readable(s$env, names)) return(unknown)
    words <- list()
    for (nm in names) {
      f <- get0(nm, envir = s$env, inherits = FALSE)
      if (!is.function(f)) {
        data <- c(data, nm)
      } else if (!identical(environment(f), s$env)) {
        # One that another function made can hold what that one was given.
        made <- s$made[[nm]]
        if (!identical(made$at, rlang::obj_address(f))) return(unknown)
        used <- c(used, made$from)
      } else {
        words[[nm]] <- .pl_words(s, nm, f)
        if (words[[nm]]$unseen) return(unknown)
      }
    }
    seen <- c(seen, names)
    vars <- c(vars, unlist(lapply(words, `[[`, "vars"), use.names = FALSE))
    names <- setdiff(intersect(unlist(lapply(words, `[[`, "all"), use.names = FALSE), there), seen)
  }
  # `c(1, 2)` in a function is not about a table called `c`.
  for (nm in intersect(data, vars)) used <- c(used, .pl_made_of(s, nm))
  .pl_by_way(used)
}

# What a function names that it is not given and that is not its own. It is read once, and
# again when the script gives it other code.
.pl_words <- function(s, name, f) {
  known <- s$words[[name]]
  if (!is.null(known) && .pl_same_objects(known$body, body(f)) &&
        .pl_same_objects(known$formals, formals(f))) {
    return(known)
  }
  code <- as.call(c(as.name(name), as.list(f)))
  all <- setdiff(all.names(code, unique = TRUE), c(names(formals(f)), .pl_own_vars(body(f))))
  words <- list(all = all, vars = intersect(all.names(code, functions = FALSE, unique = TRUE), all),
                unseen = any(all %in% .pl_unseen_uses), body = body(f), formals = formals(f))
  s$words[[name]] <- words
  words
}

# What can use a variable without naming it.
.pl_unseen_uses <- c("get", "get0", "mget", "eval", "evalq", "eval_tidy", "environment",
                     "globalenv", "parent.frame", ".GlobalEnv", "UseMethod", "sqldf")
