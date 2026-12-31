# Pipeline audit: how far each of two runs got.
#
# PROTOTYPE. A run that an error stopped made no check after that. Nor did one that went
# on without the rest of a script, because the error was handled. What it never
# got to was not looked at, whatever the other run has there.
#
# How far it got is known by the statements that the two runs share. They are
# compared script by script, for a script that was left halfway says nothing of
# the one that sourced it. A run got past a statement of the other one if it has
# one of those that follow; where it was stopped between the same two that both
# have, it is not known to have got there.
#
# The comparison itself is in pipeline-drift.R. It is told here which statements
# of a run the other one missed, and which step of one stands for which of the
# other where one of them stopped.

# TRUE for a run that stopped, or left a script, before its end.
.pl_fell_short <- function(x) {
  isTRUE(x$failed) || any(vapply(c(x$statements, x$scripts), function(e) {
    !is.null(e$error) || !is.null(e$passed) || identical(e$status, "failed")
  }, logical(1L)))
}

# The statements of a run and then its scripts, and for each script the numbers
# of what ran in it, in order (`rows`): its statements, and the scripts they
# sourced. The scripts of the call itself are under "run". One that stopped was
# `left`, and one that ran a script which did fell `short`, too. It is `cut` if
# the statement that ran it stopped, in that script or further on.
#
# A statement is known in another run by its code, whatever its layout, and a
# script by its name and, if it was run more than once (`again`), as in a loop
# over files, by the file. Which statement ran a script is told by what the
# script did. If that is nothing, `other`, what is known of the other run, may
# say which one did there.
.pl_ran <- function(side, other = NULL) {
  x <- side$x
  text <- function(items, field, none = "") {
    vapply(items, function(e) e[[field]] %||% none, character(1L), USE.NAMES = FALSE)
  }
  scripts <- names(x$scripts)
  main <- c(scripts, "run")[[1L]]
  # Where R itself runs a script line by line, as under Rscript, a statement that
  # made no table is not on record. Up to the last one that is, it has a number
  # like the others, and a run that did not stop may have done one more.
  known <- grep("^s", c(names(x$statements), side$about), value = TRUE)
  more <- anyNA(x$scripts[[main]]$n_stmts) && !isTRUE(x$failed)
  no <- seq_len(max(0L, as.integer(substring(known, 2L))) + more)
  statements <- x$statements[sprintf("s%d", no)]
  parent <- text(x$scripts, "parent", "run")
  within <- c(text(statements, "script", main), parent)
  # Nor is one that was still running when the session ended. In a script that
  # another one ran, it comes right before what it ran.
  for (k in rev(which(!parent %in% c("run", main)))) {
    at <- match(scripts[[k]], within[no]) - 1L
    if (at %in% which(lengths(statements) == 0L)) within[[at]] <- parent[[k]]
  }
  code <- .pl_lazily_or_not(.pl_valid_text(text(statements, "code", NA_character_)))
  code <- gsub("#[^\n]*|\\s+", "", code)
  error <- text(statements, "error")
  passed <- text(statements, "passed")

  # A script comes right before its first statement. One without any on record
  # was run by a statement that goes with it (`may_run()`), the best that there is:
  # by what ran the script before it, or the first one after that. If there is
  # none, or it failed in a console, a line that is not on record ran it.
  # If it failed, the run may have stopped at any of them (`open`), and if an
  # option let an error pass there, that line may have run it (`gone`). But if the
  # run ended in it, it comes after all of them, and if it is its own error that
  # passed, right before the statement that has it (`off`).
  first <- match(scripts, within[no])
  upto <- rev(cummin(rev(ifelse(is.na(first), Inf, first))))
  name <- text(x$scripts, "name")
  sourced <- grepl("source", code, fixed = TRUE)
  names_one <- grepl("[^\"'/]\\.[rR][\"']", code)
  # How well each of some statements goes with a script: best if it runs it by its
  # name. Then come one that has the name in another call, or that ran it in the
  # other run, and one that is not on record, and last one that does not say what
  # it runs.
  may_run <- function(k, at) {
    lost <- is.na(code[at])
    its <- grepl(name[[k]], code[at], fixed = TRUE) | !lost & code[at] %in% other$ran[[name[[k]]]]
    2 * (its | lost & at > 1L) + (sourced[at] & (its | !names_one[at]))
  }
  failed <- text(x$scripts, "status") == "failed"
  console <- failed & parent == main & name[1L] %in% "<session>"
  open <- logical(length(no))
  maybe <- vector("list", length(scripts))
  gone <- logical(length(scripts))
  off <- match(text(x$scripts, "error", NA_character_), passed)
  off <- ifelse(scripts %in% x$error$script, length(no) + 1, off)
  place <- ifelse(is.na(first), off - 1 / (length(no) + 2), first - 0.5)
  at <- from <- 0
  for (k in seq_along(scripts)) {
    if (is.na(first[[k]]) && !isTRUE(place[[k]] > at)) {
      here <- which(within[no] == parent[[k]] & no < upto[[k]])
      gone[[k]] <- any(nzchar(passed[here[here > from]]))
      by <- here[here > at]
      if (console[[k]]) {
        place[[k]] <- at
      } else {
        by <- c(utils::tail(here[here < at], 1L), by)
        fit <- may_run(k, by)
        by <- by[fit == max(1, fit)]
        place[[k]] <- max(at, c(by, max(0, here))[[1L]] + 0.5)
      }
      open[by] <- open[by] | failed[[k]]
      maybe[[k]] <- by
    } else {
      from <- place[[k]]
    }
    at <- place[[k]]
  }
  # The last statement before it ran it (`by`). But after an error that an
  # option let pass, the next one to complete has the number of the one that
  # stopped, which has no other. What that one ran comes before it: up to the
  # step that has the error, or all if the next one runs no such script. And what
  # ran a script that could not be read stopped as well: if the last one before
  # it did not, the one that ran it is not on record.
  held <- split(no, within[no])
  by <- vapply(seq_along(scripts), function(k) {
    up <- held[[parent[[k]]]]
    c(0, up)[[findInterval(place[[k]], up) + 1L]]
  }, numeric(1L))
  upto <- tapply(no, error, max)[passed]
  # In a console every error does that, and nothing says so: there a script that
  # failed may have been the end of its line, if it was not run by its name in one
  # that completed.
  runs <- vapply(seq_along(scripts), function(k) c(may_run(k, by[[k]]), NA)[[1L]], numeric(1L))
  typed <- console & !is.na(first) & !runs %in% 3
  upto[by[typed]] <- place[typed]
  lost <- (place <= c(NA, upto)[by + 1L] | nzchar(c("", passed)[by + 1L]) & runs == 0) %in% TRUE
  # Of lines that stopped one after the other only the last error is on record,
  # so any script that failed there may have been the end of one. That also goes
  # for the last line of a run that failed.
  last <- max(0, which(within[no] == main))
  loose <- lost | console & is.na(first) | isTRUE(x$failed) & by == last
  back <- lost & !(is.na(first) & !is.na(off))
  place[back] <- by[back] - 1 / place[back]
  by[lost | !is.na(off) & !nzchar(c("", error)[by + 1L])] <- 0

  # The file of a turn is the first that was read in it, there or further in.
  turn <- replace(side$steps$turn, side$steps$turn == "<unread>", "")
  turn <- vapply(statements, function(st) {
    c(Filter(nzchar, turn[side$steps$id %in% st$nodes]), "")[[1L]]
  }, character(1L), USE.NAMES = FALSE)
  file <- vapply(split(turn, factor(within[no], scripts)), function(f) c(f[nzchar(f)], "")[[1L]],
                 character(1L))
  own <- file != ""
  # What stopped the run left every script around it. A session that ended there
  # and then, as under Rscript, has only the innermost on record as failed.
  # The statements that ran those stopped as well, on record or not, and so may
  # the one that ran a script of which that is not known.
  left <- stats::setNames(failed, scripts)
  stopped <- nzchar(error)
  at <- if (isTRUE(x$failed)) x$error$script %||% x$statements[[x$error$stmt %||% ""]]$script
  while (length(at) && at %in% scripts) {
    left[[at]] <- TRUE
    stopped[by[[match(at, scripts)]]] <- TRUE
    at <- x$scripts[[at]]$parent
  }
  cut <- lost | gone | vapply(seq_along(scripts), function(k) {
    any(stopped[c(by[[k]], maybe[[k]])])
  }, logical(1L))
  short <- left
  for (k in rev(seq_along(scripts))) {
    up <- parent[[k]]
    if (nzchar(file[[k]]) && isFALSE(own[up][[1L]])) file[[up]] <- file[[k]]
    if (short[[k]]) short[up] <- TRUE
  }

  o <- order(c(no, place))
  list(
    id = c(sprintf("s%d", no), scripts),
    script = rep(c(FALSE, TRUE), c(length(no), length(scripts))),
    code = c(chartr("'", "\"", code), name), file = c(character(length(no)), file),
    again = name[duplicated(name)], ran = split(code[by], name[by > 0]),
    error = c(error, character(length(scripts))),
    stopped = c(stopped, logical(length(scripts))),
    passed = c(nzchar(passed), lost & !name[1L] %in% "<session>"), open = c(open, left & loose),
    by = c(0 * no, by), cut = c(logical(length(no)), cut),
    left = c(logical(length(no)), left), short = c(logical(length(no)), short[scripts]),
    failed = isTRUE(x$failed), rows = split(o, within[o])
  )
}

# The number of the one of `b` that each one of `a` is, or NA: as many as can be
# paired in order, and of several that are alike the first.
.pl_pair_up <- function(a, b) {
  # Two runs of one script begin alike, and may do so for thousands of them.
  n <- min(length(a), length(b))
  alike <- sum(cumprod(a[seq_len(n)] == b[seq_len(n)]))
  to <- replace(rep(NA_integer_, length(a)), seq_len(alike), seq_len(alike))
  a <- a[seq_along(a) > alike]
  b <- b[seq_along(b) > alike]
  # The rest is one word made into another by taking letters out and putting
  # letters in, which takes room for each pair of them.
  pairs <- prod(length(a), length(b))
  if (!pairs || pairs > 2e7) return(to)
  both <- intersect(a, b)
  word <- function(x, other) intToUtf8(rev(match(x, both, nomatch = other)) + 2L)
  edits <- utils::adist(word(a, -1L), word(b, 0L), counts = TRUE,
                        costs = c(insertions = 1, deletions = 1, substitutions = 3))
  edits <- rev(strsplit(attr(edits, "trafos"), "")[[1L]])
  at <- 0L
  for (k in cumsum(edits != "I")[edits == "M"]) {
    at <- at + match(a[[k]], b[seq_along(b) > at])
    to[[alike + k]] <- alike + at
  }
  to
}

# The statements and scripts that two runs share: `to` gives those of `two` by
# those of `one`. And the ones of each run that the other did not get to, or did
# not get through, or may not have (`missed`). Where that is not known for want
# of a statement that both have, an edit may have made what one of them has
# there into what the other one has: such statements have one label (`near`).
.pl_shared <- function(one, two) {
  a <- .pl_ran(one)
  b <- .pl_ran(two, a)
  a <- .pl_ran(one, b)
  # Where each run is of one script, that is the same one, whatever its name.
  top <- list(a$rows[["run"]], b$rows[["run"]])
  if (all(lengths(top) == 1L)) a$code[top[[1L]]] <- b$code[top[[2L]]]
  # The scripts that are run for one file after the other. If the two runs have
  # none of these files in common, as with a date in the name, the order has to
  # do (`loose`).
  turns <- intersect(c(a$again, b$again), c(a$code[nzchar(a$file)], b$code[nzchar(b$file)]))
  both <- intersect(a$file, b$file[nzchar(b$file)])
  loose <- setdiff(turns, c(a$code[a$file %in% both], b$code[b$file %in% both]))
  marked <- function(run, none) {
    run$file[!run$code %in% setdiff(turns, loose)] <- NA
    run$mark <- paste(run$code, run$file, sep = "\r")
    # What has no code on record is like nothing else, and so is a turn that
    # stopped before it had read its file.
    run$mark[is.na(run$code) | run$file %in% ""] <- none
    run
  }
  a <- marked(a, "a")
  b <- marked(b, "b")
  to <- character()
  missed <- near <- list(one = character(), two = character())
  turned <- function(at, n) match(seq_len(n), at)

  # Pairs the statement at which `run` stopped, when it was edited since, or has
  # no code on record: it is the one after the same statement, if it begins in
  # the same way, and not a script, and none was lost there. Between the two there
  # may be some that are not on record.
  halted <- function(at, i, j, own, run) {
    e <- utils::tail(which(nzchar(run$error[j]) & !seq_along(j) %in% at), 1L)
    if (!length(e)) return(at)
    from <- max(0L, at[!is.na(at) & at < e])
    n <- e - from
    k <- max(0L, which(at == from)) + seq_len(n)
    mine <- own$code[i[k]]
    its <- run$code[j[from + seq_len(n)]]
    begins <- function(code) sub("(<-|=|\\().*", "", code[[n]])
    if (all(k <= length(i)) && all(is.na(c(mine[-n], its[-n]))) && !own$script[i[k[[n]]]] &&
        !any(own$passed[i[k]]) && (is.na(its[[n]]) || begins(mine) %in% begins(its))) {
      at[[k[[n]]]] <- e
    }
    at
  }

  # Where `run` ran a script again after it had failed, and the other one did
  # not, the one that got through is the one they share.
  again <- function(at, i, j, run) {
    n <- seq_along(j)
    for (k in which(!is.na(at) & run$left[j[at]])) {
      ok <- n > at[[k]] & cumsum(n > at[[k]] & n %in% at) == 0L & !run$left[j]
      at[[k]] <- c(which(ok & run$mark[j] == run$mark[j[at[[k]]]]), at[[k]])[[1L]]
    }
    at
  }

  # TRUE for what `run` may not have got to: it was stopped between the same two
  # that both have, or something was in a script that only `run` has there.
  behind <- function(at, j, run, cut) {
    n <- length(j)
    from <- cummax(ifelse(is.na(at), 0, at))
    upto <- rev(cummin(rev(ifelse(is.na(at), n + 1, at))))
    # Where an error option let a script go on, the statement that completed
    # next says that one was lost before it, and one may also have been lost
    # before what that one ran. What `run` has `open` says that one may have been
    # lost after it.
    stops <- c(if (cut) n + 0.5, which(run$passed[j]) - 0.5, which(run$open[j]) + 0.5,
               which(run$short[j] & !seq_along(j) %in% at))
    Reduce(`|`, lapply(stops, function(s) s > from & s < upto), logical(length(at)))
  }
  # And also for a statement it did not get through: one that stopped, or that
  # ran a script in which one did. One that was edited since is known by what it
  # ran: what ran the same script in `run` may have stopped at a later one (`cut`).
  unseen <- function(at, i, j, own, run, lost) {
    short <- own$script[i] & (lost | at %in% which(run$short[j] | run$cut[j]))
    (lost & is.na(at)) | at %in% which(run$stopped[j]) | i %in% own$by[i[short]]
  }
  # What ran in a script that was missed was missed.
  all_in <- function(run, rows) {
    inner <- run$id[rows[run$script[rows]]]
    c(run$id[rows], unlist(lapply(run$rows[inner], all_in, run = run)))
  }

  compare <- function(p, q, cut_p, cut_q) {
    i <- a$rows[[p]]
    j <- b$rows[[q]]
    at <- again(.pl_pair_up(a$mark[i], b$mark[j]), i, j, b)
    at <- turned(again(turned(at, length(j)), j, i, a), length(i))
    at <- turned(halted(turned(halted(at, i, j, a, b), length(j)), j, i, b, a), length(i))
    lost_a <- behind(at, j, b, cut_q)
    lost_b <- behind(turned(at, length(j)), i, a, cut_p)
    # A script that has another name now is known by its place between the
    # others, which does not tell how far a run got.
    n <- seq_along(j)
    for (k in which(is.na(at) & a$script[i])) {
      free <- b$script[j] & b$file[j] %in% a$file[[i[[k]]]] &
        n > max(0L, at[seq_len(k)], na.rm = TRUE) &
        n < min(length(j) + 1L, at[-seq_len(k)], na.rm = TRUE)
      at[[k]] <- which(free)[1L]
    }
    back <- turned(at, length(j))

    same <- which(!is.na(at))
    to[a$id[i[same]]] <<- b$id[j[at[same]]]
    un_a <- unseen(at, i, j, a, b, lost_a)
    un_b <- unseen(back, j, i, b, a, lost_b)
    # The order of such a loop may be another one if a run did not get through.
    un_a <- un_a | a$code[i] %in% intersect(loose, b$code[j[b$short[j] | b$cut[j]]])
    un_b <- un_b | b$code[j] %in% intersect(loose, a$code[i[a$short[i] | a$cut[i]]])
    missed$one <<- c(missed$one, all_in(a, i[un_a]))
    missed$two <<- c(missed$two, all_in(b, j[un_b]))
    gap_a <- ifelse(is.na(at), cumsum(!is.na(at)), NA)
    gap_b <- ifelse(is.na(back), cumsum(!is.na(back)), NA)
    for (g in stats::na.omit(unique(c(gap_a[un_a], gap_b[un_b])))) {
      near$one[all_in(a, i[gap_a %in% g])] <<- paste(p, g)
      near$two[all_in(b, j[gap_b %in% g])] <<- paste(p, g)
    }
    for (k in same[a$script[i[same]]]) {
      m <- at[[k]]
      compare(a$id[[i[[k]]]], b$id[[j[[m]]]],
              a$left[[i[[k]]]] || lost_b[[m]], b$left[[j[[m]]]] || lost_a[[k]])
    }
  }
  compare("run", "run", a$failed, b$failed)
  list(to = to, missed = missed, near = near)
}

# Two runs as they are asked about each other (.pl_side()), each with the step of the
# other one that every step of its own stands for (`map`). Where one of them fell short of
# its end, the other has the statements that it `missed` as well, and "" for the run as a
# whole.
.pl_sides <- function(x, baseline, flags = list(), old = list()) {
  files <- .pl_called_files(x, baseline)
  told_by <- .pl_told_by(x, baseline)
  short <- c(now = .pl_fell_short(x), then = .pl_fell_short(baseline))
  both <- if (any(short)) intersect(files$now, files$then)
  told <- function(now, then) {
    sides <- .pl_open_files(now, then)
    sides <- .pl_turns(sides$now, sides$then, both)
    # What the steps do, but for the values in it when one of the runs did not read them.
    if (any(sides$now$steps$hides, sides$then$steps$hides)) {
      text <- .pl_as_shown(sides$now$steps$does, sides$then$steps$does)
      sides$now$steps$shape <- text$a
      sides$then$steps$shape <- text$b
    }
    sides
  }
  sides <- told(.pl_side(x, flags, files$now, told_by$now),
                .pl_side(baseline, old, files$then, told_by$then))
  if (any(short)) {
    shared <- .pl_shared(sides$now, sides$then)
    sides$now$missed <- c(if (short[["then"]]) "", shared$missed$one)
    sides$then$missed <- c(if (short[["now"]]) "", shared$missed$two)
    sides <- told(.pl_unnamed(sides$now, files$now, told_by$now),
                  .pl_unnamed(sides$then, files$then, told_by$then))
    sides <- .pl_in_place(sides$now, sides$then, shared)
    sides$now$errors <- shared$to
    its <- c(names(baseline$statements), names(baseline$scripts))
    sides$then$errors <- stats::setNames(nm = its)
    # Where both stopped, an error is also known by what it says if neither run has the
    # code of the statement on record.
    last <- function(run) run$statements[[run$error$stmt %||% ""]]
    what <- c("code", "error")
    if (is.na(last(x)$code %||% "") && identical(last(x)[what], last(baseline)[what])) {
      sides$now$errors[[last(x)$id]] <- last(baseline)$id
    }
  }
  map <- .pl_line_up(sides$now, sides$then, sides$map)
  if (any(short)) {
    # Two tables that have no name yet go by their verb, as a finding in them does.
    k <- match(map, sides$then$steps$id)
    alike <- which(sides$now$steps$title == sides$then$steps$title[k] &
                     (names(map) %in% sides$now$late | map %in% sides$then$late))
    sides$now$steps$place[alike] <- sides$then$steps$place[k[alike]] <- unname(map[alike])
  }
  sides$now$map <- map
  sides$then$map <- stats::setNames(names(map), map)[!is.na(map)]
  sides
}

# Where a run stopped, a step of a statement that both have is known by that
# first (`map`), and by the rest of what it does only among the steps of that
# statement:
#
#   in one that a run did not get through   it has to do the same: what only one of
#                                           the runs did there can have been edited
#                                           or never have been reached, and nothing
#                                           on record says which
#   in one that is a loop over files        it has to be done to the data of the same
#                                           file, if both have any (it is `loose` if
#                                           not)
#   in one that may be another one after    it has to have the same call, or to make
#   an edit                                 the same table when no other step made one
#                                           of that name. The call counts first, for
#                                           which turn of a loop has the table that
#                                           kept the name depends on how far the loop
#                                           got
#
# For the same reason a table that was `left` by such a statement stands for
# none if there were too many steps to keep the others. At the steps that are
# `dark` the other run may not have looked, though it got there.
.pl_in_place <- function(now, then, shared) {
  to <- shared$to
  ours <- c(to, shared$near$one)
  its <- c(stats::setNames(nm = to), shared$near$two)
  a <- now$steps
  b <- then$steps
  a$at <- ours[a$stmt]
  b$at <- its[b$stmt]
  half <- to[names(to) %in% now$missed | to %in% then$missed]
  cut <- c(half, unlist(shared$near))
  left <- intersect(cut, c(ours[.pl_too_many(now$x)], its[.pl_too_many(then$x)]))
  loop <- c(a$at[nzchar(a$turn)], b$at[nzchar(b$turn)])
  both <- paste(a$at, a$file)[nzchar(a$file)]
  loose <- setdiff(loop, c(b$at[paste(b$at, b$file) %in% both], NA))
  does <- function(s) paste(s$at, s$op, s$does, sep = "\r")
  common <- intersect(does(a), does(b))
  twice <- unlist(lapply(list(a, b), function(s) {
    made <- paste(s$at, s$table)[s$named]
    made[duplicated(made)]
  }))
  # What only one of the runs did in a statement that stopped.
  alone <- function(s) s$at %in% half & !s$reads & !does(s) %in% common
  within <- function(s, none) {
    is_half <- s$at %in% half
    unsure <- s$at %in% unlist(shared$near)
    torn <- is_half | unsure
    place <- ifelse(is.na(s$at) | s$at %in% left | alone(s), paste(none, s$id), s$at)
    file <- ifelse(s$at %in% setdiff(loop, loose), s$file, "")
    told <- ifelse(does(s) %in% common, s$does, "")
    place[torn] <- paste(place, file, ifelse(s$reads, "", s$op), told, sep = "\r")[torn]
    s$title <- ifelse(is_half, "", ifelse(unsure, s$call, s$title))
    s$file[unsure & !s$reads] <- paste(s$file, s$does)[unsure & !s$reads]
    s$table[unsure & paste(s$at, s$table) %in% twice] <- ""
    for (what in c("title", "op", "does", "table", "file")) {
      some <- what == "title" | nzchar(s[[what]])
      s[[what]][some] <- paste(place, s[[what]], sep = "\r")[some]
    }
    list(steps = s)
  }
  map <- .pl_line_up(within(a, "now"), within(b, "then"))
  # A step of a statement that both have does the same to the same table, also
  # when that was given no name. So does one of a statement that stopped.
  k <- match(map, b$id)
  ended <- function(run) names(Filter(function(st) !is.null(st$error), run$statements))
  stopped <- a$at %in% half | a$stmt %in% ended(now$x) | b$stmt[k] %in% ended(then$x)
  same <- !is.na(k) & (a$at %in% to | stopped)
  now$steps$does[same] <- then$steps$does[k[same]] <- paste("as at", map[same])
  now$steps$place[same] <- then$steps$place[k[same]] <- unname(map[same])
  # There a name that the other run does not have says nothing, as when it is that of the last
  # turn of a loop: that was another turn in the other run. The table goes by its verb in both,
  # and so does what was found in it.
  bare <- which(!is.na(k) & stopped & a$table != b$table[k])
  verb <- vapply(now$x$nodes[a$id[bare]], `[[`, character(1L), "op", USE.NAMES = FALSE)
  now$steps$title[bare] <- then$steps$title[k[bare]] <- verb
  now$steps$table[bare] <- then$steps$table[k[bare]] <- ""
  now$steps$named[bare] <- then$steps$named[k[bare]] <- FALSE
  now$known <- .pl_called(now, a$id[bare])
  then$known <- .pl_called(then, map[bare])
  # No rule looked at what was made for a call that then stopped.
  given_up <- function(run) names(Filter(function(node) isTRUE(node$abandoned), run$nodes))
  # What only one of the runs did can be what the other one did before an edit, by the same verb.
  either <- function(s, other) {
    s$id[alone(s) & paste(s$at, s$op) %in% paste(other$at, other$op)[alone(other)]]
  }
  now$dark <- c(a$id[(a$at %in% loose | map %in% given_up(then$x)) & a$stmt %in% now$missed],
                either(a, b), .pl_in_the_dark(now, a$at, then$x, its, cut))
  then$dark <- c(b$id[(b$at %in% loose | b$id %in% map[a$id %in% given_up(now$x)]) &
                        b$stmt %in% then$missed],
                 either(b, a), .pl_in_the_dark(then, b$at, now$x, ours, cut))
  list(now = now, then = then, map = map)
}

# The findings of a run with the names that the tables of the steps `ids` have by now.
.pl_called <- function(side, ids) {
  title <- stats::setNames(side$steps$title, side$steps$id)[ids]
  lapply(side$known, function(f) {
    if (length(f$node) && f$node %in% ids) f$table <- title[[f$node]]
    f
  })
}

# The statements of a run that made too many steps to keep them (.pl_overflow()).
.pl_too_many <- function(x) names(Filter(function(st) isTRUE(st$overflow), x$statements))

# The steps of a run at which the other one, `x`, did not look, though it got
# there. What runs inside a call is out of sight when that one is through, and in
# the open where one of them was `cut` off. And of a statement that made too many
# steps to keep them only the tables it left are on record. Two runs that are
# both through have the same ones. `at` says where the steps are, and `its` where
# the statements of `x` are.
.pl_in_the_dark <- function(mine, at, x, its, cut) {
  # A table that no verb made is all that is looked at inside a call.
  loose <- function(nodes) vapply(nodes, function(n) anyNA(n$pkg), logical(1L))
  inner <- Filter(function(n) !is.null(n$nested_in), x$nodes)
  inner <- vapply(inner[loose(inner)], `[[`, character(1L), "stmt")
  lost <- at %in% its[.pl_too_many(x)] &
    (at %in% cut | !mine$steps$stmt %in% .pl_too_many(mine$x))
  hidden <- at %in% its[inner] & at %in% cut & loose(mine$x$nodes[mine$steps$id])
  mine$steps$id[!is.na(at) & (lost | hidden)]
}

# The tables of a run that the other one did not get to: those that were given
# their name by a statement that it did not get through, unless they have that
# name there too.
.pl_out_of_reach <- function(mine, other) {
  Filter(function(id) {
    to <- unname(mine$map[id])
    !identical(if (!is.na(to)) other$x$nodes[[to]]$name, mine$x$nodes[[id]]$name)
  }, mine$steps$id[mine$since %in% mine$missed])
}

# A side of the comparison whose tables have no name yet if they were given it
# further down, by a statement that the other run did not get through. `since`
# is the statement that gave the table of each step its name, or made it. What a
# table went into there is no name for it either: `filter -> totals`. The steps that
# go by less than they did are `late`.
.pl_unnamed <- function(side, files, told_by) {
  side$since <- vapply(side$steps$id, .pl_named_at, character(1L), x = side$x)
  yet <- side$steps$id[side$since %in% side$missed & side$since != side$steps$stmt]
  x <- side$x
  x$nodes[yet] <- lapply(x$nodes[yet], function(node) node[names(node) != "name"])
  after <- side$steps$id[side$steps$stmt %in% side$missed]
  into <- x$children[setdiff(names(x$children), after)]
  out <- split(unlist(into) %in% after, rep(seq_along(into), lengths(into)))
  x$children[names(into)] <- Map(function(ids, out) ids[!out], into, out)
  title <- side$steps$title
  side$steps <- .pl_steps(x, files, told_by)
  side$late <- side$steps$id[side$steps$title != title]
  side
}

# TRUE when a run never got to step `id` of the run `mine`: no step of its own stands for
# that one (`to`), or none that says anything (`said`), and the statement is one that it
# missed. Or it may not have looked there, though it got there (.pl_in_the_dark()).
.pl_out_of_sight <- function(mine, id, to, said) {
  id %in% mine$dark || ((is.na(to) || said == "no step") &&
                          mine$steps$stmt[match(id, mine$steps$id)] %in% mine$missed)
}

# The statements that finding `f` of the run `mine` is about, when these are not the one that
# made its table: those that it names, or that gave the table a name it was looked at for and
# that it does not have in the other run. For one about the run as a whole it is "".
.pl_said_at <- function(f, mine, other, map) {
  if (!is.null(f$stmt)) return(f$stmt)
  if (!length(f$node)) return("")
  called <- setdiff(.pl_named_for(mine$x$nodes, f, f$node),
                    .pl_named_for(other$x$nodes, f, unname(map[f$node])))
  unlist(lapply(called, .pl_named_at, x = mine$x, id = f$node))
}

# The names of the table of step `id` that a finding is about. A declared key is
# checked when a table is given the name it was declared for, and only one that
# has a name is said to be still grouped.
.pl_named_for <- function(nodes, f, id) {
  node <- if (length(id) && !is.na(id)) nodes[[id]]
  switch(f$code,
         key_absent = , key_invalid = c(node$key$name, names(node$more_keys)),
         still_grouped = node$name)
}

# The statement that gave the table of step `id` the name `name`. It may come
# later than the one that made it: `a <- parts[[1]]` names a table out of a
# list, and `a <- d` is one more name for `d`. Of several it is the last.
.pl_named_at <- function(x, id, name = x$nodes[[id]]$name) {
  made <- x$nodes[[id]]$stmt %||% ""
  if (is.null(name) || name %in% x$statements[[made]]$assigned) return(made)
  gave <- Filter(function(st) {
    name %in% st$assigned && !any(vapply(x$nodes[st$nodes], function(n) {
      identical(n$name, name)
    }, logical(1L)))
  }, x$statements)
  if (length(gave)) gave[[length(gave)]]$id else made
}
