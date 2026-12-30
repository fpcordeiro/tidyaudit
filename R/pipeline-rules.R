# Pipeline audit: the rule by which a step leaves out rows.
#
# Two runs are compared step by step (pipeline-drift.R). That nothing was found in a table says
# something of the one it was made of when all of that one is in it, or when both runs left out
# rows by the same rule: what got through in one would then have got through in the other. That
# the calls are the same is not enough. `filter(x, v > k)` keeps other rows when `k` is another
# number, and `filter(x, v > mean(v))` when other rows are in the table.
#
# So a rule is known when a call has nothing in it but columns, as they were read or made by such
# a rule, values that the script says, and functions that look at one row at a time. Of anything
# else it is not known, which is NA, and no two of those are the same. Nothing is evaluated.

# The verbs that can go by one, and the argument that takes their table.
.pl_rule_verbs <- c(
  filter = ".data", filter_out = ".data", subset = "x", "[" = "x", drop_na = "data",
  mutate = ".data", transmute = ".data", transform = "_data"
)

# Functions with a TRUE or FALSE for each value, whatever the others are.
.pl_tests <- c(
  "!", "&", "|", "xor", "==", "!=", "<", "<=", ">", ">=", "%in%", "is.na", "is.nan",
  "is.finite", "is.infinite", "between", "near", "nzchar", "grepl", "startsWith", "endsWith",
  "str_detect", "str_starts", "str_ends"
)

# And with a value for each.
.pl_by_row <- c(
  .pl_tests, "(", "+", "-", "*", "/", "^", "%%", "%/%", "~", "abs", "sqrt", "exp", "log", "log2",
  "log10", "log1p", "round", "signif", "floor", "ceiling", "trunc", "sign", "pmin", "pmax",
  "as.character", "as.numeric", "as.double", "as.integer", "as.logical", "ifelse", "if_else",
  "case_when", "coalesce", "na_if", "replace_na", "nchar", "toupper", "tolower", "trimws",
  "substr", "substring", "sub", "gsub", "paste", "paste0", "sprintf", "str_length",
  "str_to_lower", "str_to_upper", "str_trim", "str_squish", "str_sub", "str_replace",
  "str_replace_all", "str_remove", "str_remove_all", "year", "month", "day"
)

# These have as many values as this argument of theirs. Of a column that is another argument
# some of them take the first value only, as `grepl(g, txt)` does.
.pl_led_by <- c(
  ifelse = "test", substr = "x", grepl = "x", sub = "x", gsub = "x", trimws = "x"
)

# Functions that are known for values of the script only. A date in a text is read in the way
# that the first ones of a column can be.
.pl_of_types <- c("cols", "cols_only", "locale", paste0("col_", c(
  "character", "date", "datetime", "double", "guess", "integer", "logical", "number", "skip"
)))
.pl_of_values <- c("c", ":", "seq", "list", "$", "[[", "as.Date", "ymd", "mdy", "dmy", "regex",
                   "fixed", .pl_of_types)

# What a piece of code makes: "row" for a value for each row of a table, made of what is in that
# row, "one" for a value that is the same whatever is in the table, "several" for more of them,
# "nested" when one of these can be several itself, and NA for anything else. The code names
# columns as they are (`columns`), or as part of a table (`tables`, by its name). `known` says the
# same of the names that stand for a value of the script. What else is called like a function
# here may be one of the script's own (`masked`).
.pl_makes <- function(e, columns = NULL, tables = list(), known = character(), masked = NULL) {
  if (is.name(e)) return(if (as.character(e) %in% columns) "row" else known[as.character(e)][[1L]])
  if (!is.call(e)) return(if (is.atomic(e) && length(e) == 1L) "one" else NA_character_)
  fn <- .audit_call_name(e[[1L]])
  if (fn %in% masked || .pl_has_gaps(e)) return(NA_character_)
  if (fn %in% names(.pl_led_by)) {
    e <- tryCatch(match.call(get(fn, envir = baseenv()), e), error = function(cnd) quote(none()))
  }
  args <- as.list(e)[-1L]
  if (!length(args)) return(if (fn %in% .pl_of_types) "one" else NA_character_)
  if (fn == "$") {
    its <- if (is.name(args[[1L]])) tables[[as.character(args[[1L]])]]
    if (as.character(args[[2L]])[[1L]] %in% its) return("row")
    args <- args[1L]
  }
  if (fn == "!" && rlang::is_call(args[[1L]], "!")) {
    # What `!!` puts there comes from the script, whatever the columns are called.
    columns <- NULL
    tables <- list()
  }
  if (fn %in% .pl_for_columns) {
    # `across(where(is.character), trimws)` is `trimws(.x)` for each of these.
    if (length(args) != 2L || !.pl_selects(args[[1L]], columns)) return(NA_character_)
    f <- args[[2L]]
    its <- c(".x", ".")
    if (rlang::is_call(f, "function")) {
      its <- names(f[[2L]])
      if (length(its) != 1L) return(NA_character_)
      f <- f[[3L]]
    } else {
      f <- if (rlang::is_call(f, "~", n = 1L)) f[[2L]] else as.call(list(f, quote(.x)))
    }
    return(.pl_makes(f, c(columns, its), tables, known, masked))
  }
  makes <- vapply(args, .pl_makes, character(1L), columns, tables, known, masked)
  if (anyNA(makes)) return(NA_character_)
  one_text <- "collapse" %in% names(args)
  if (!"row" %in% makes) {
    if (!fn %in% c(.pl_by_row, .pl_of_values)) return(NA_character_)
    if ("nested" %in% makes || (fn == "list" && "several" %in% makes)) return("nested")
    if (fn %in% c("$", "[[")) return("one")
    many <- fn %in% c("c", ":", "seq", "list") || ("several" %in% makes && !one_text)
    return(if (many) "several" else "one")
  }
  # `id %in% parent` looks at the other rows, and several values are taken in turns.
  if (fn == "%in%") return(if (makes[[2L]] != "row") "row" else NA_character_)
  if (!fn %in% .pl_by_row || !all(makes %in% c("row", "one")) || one_text) return(NA_character_)
  led <- .pl_led_by[fn]
  if (is.na(led)) return("row")
  alone <- fn %in% c("ifelse", "substr") || sum(makes == "row") == 1L
  if (alone && isTRUE(makes[led] == "row")) "row" else NA_character_
}

# TRUE when an argument of a call was left out, as in `x[1, ]`.
.pl_has_gaps <- function(e) any(vapply(as.list(e), rlang::is_missing, logical(1L)))

# The ones that do the same to several columns, and TRUE when it is said which, by name or type.
.pl_for_columns <- c("across", "if_any", "if_all")
.pl_selects <- function(e, columns) {
  vars <- all.names(e, functions = FALSE)
  types <- paste0("is.", c("character", "numeric", "integer", "double", "logical", "factor"))
  all(vars %in% c(columns, types)) && all(setdiff(all.names(e), vars) %in% c(
    "c", "-", "!", ":", "where", "everything", "starts_with", "ends_with", "contains", "matches"
  ))
}

# The names and the texts in a piece of code, without the functions that are called by name.
.pl_words_in <- function(e) {
  if (rlang::is_missing(e)) return(NULL)
  if (is.character(e)) return(e)
  if (is.name(e)) return(as.character(e))
  if (is.call(e) && is.name(e[[1L]])) e <- as.list(e)[-1L]
  if (is.call(e) || is.expression(e) || is.list(e)) unlist(lapply(as.list(e), .pl_words_in))
}

# The names to which a piece of code gives something, as an argument as well: `k` in `k <- 1`,
# `k$a[2] <- 1`, `e$k <- 1`, `for (k in 1:3) {}`, `function(k) k` and `with(list(k = 1), k)`.
.pl_names_given <- function(e) {
  if (!is.call(e) && !is.pairlist(e)) return(NULL)
  out <- names(e)
  if (length(e) > 2L && rlang::is_call(e, c("<-", "<<-", "=", "for", "%<>%", "%<-%"))) {
    of <- e[[2L]]
    while (is.call(of) && length(of) > 1L && !rlang::is_call(e, "%<-%")) {
      if (rlang::is_call(of, c("$", "[["), n = 2L)) out <- c(out, .pl_words_in(of[[3L]]))
      of <- of[[2L]]
    }
    out <- c(out, .pl_words_in(of))
  }
  c(out, unlist(lapply(seq_along(e), function(i) {
    if (!rlang::is_missing(e[[i]])) .pl_names_given(e[[i]])
  })))
}

# One text for all of these, with the names they have, and NA when one of them is.
.pl_one_text <- function(...) {
  parts <- c(...)
  if (anyNA(parts)) NA_character_ else rlang::hash(list(rlang::names2(parts), unname(parts)))
}

# A text of code as calls, and NULL when it was cut off.
.pl_parsed <- function(text) {
  tryCatch(parse(text = text, keep.source = FALSE), error = function(e) NULL)
}

# The words of a text of code, whatever they are.
.pl_words_of <- function(text, pattern = "[\\w.]+") {
  if (length(text)) unlist(regmatches(text, gregexpr(pattern, text, perl = TRUE)))
}

# The names that the statements of a run give something to (`given`), and those that stand for a
# value of the script: they are given one once, at top level, by code that says what it is. Of
# these, what they stand for (`text`), what that is (`makes`) and which statement says so (`at`).
# Of the functions among them, the verb whose table they give (`gives`, see .pl_verb_of()), and
# the statement that makes them.
.pl_script_values <- function(code) {
  parsed <- lapply(code, .pl_parsed)
  cut <- code[vapply(parsed, is.null, logical(1L))]
  # A long one is not on record in full. When it makes a function it is taken to do no more than
  # that, and to give nothing to a name further down that is not given something before.
  makes_one <- grepl("^[\\w.]+\\s*(<-|=)\\s*function\\b", cut, perl = TRUE)
  given <- c(
    unlist(lapply(parsed, function(e) unlist(lapply(e, .pl_names_given)))),
    .pl_words_of(cut, "[\\w.]+(?=\\s*(<<?-|=(?!=)))"),
    .pl_words_of(.pl_words_of(cut, "\\bfunction\\s*\\([^)]*"))
  )
  out <- list(given = given, text = character(), makes = character(), at = integer(),
              gives = character(), gives_at = integer())
  # These can give something to any name, or say where that can be done.
  any_name <- c("load", "assign", "with", "list2env", "eval", "evalq", "eval.parent",
                "delayedAssign", "makeActiveBinding", "sys.source", "env_poke", "environment",
                "as.environment", "globalenv", ".GlobalEnv", "parent.frame", "parent.env",
                "sys.frame", "sys.function", "topenv", "current_env", "caller_env", "global_env")
  words <- c(.pl_words_of(cut), unlist(lapply(parsed, function(e) {
    c(all.names(e), .pl_words_in(e))
  })))
  if (!all(makes_one) || any(any_name %in% words)) return(out)
  once <- setdiff(given, given[duplicated(given)])
  for (i in seq_along(parsed)) {
    e <- if (length(parsed[[i]]) == 1L) parsed[[i]][[1L]]
    if (!rlang::is_call(e, c("<-", "="), n = 2L) || is.call(e[[2L]])) next
    name <- as.character(e[[2L]])
    if (!name %in% once) next
    if (rlang::is_call(e[[3L]], "function")) {
      out$gives[[name]] <- .pl_verb_of(.pl_unpiped(e[[3L]][[3L]]), out)
      out$gives_at[[name]] <- i
    }
    makes <- .pl_makes(e[[3L]], known = out$makes, masked = setdiff(given, names(out$at)))
    if (is.na(makes)) next
    out$text[[name]] <- .pl_one_text(deparse(e[[3L]]), .pl_texts_in(e[[3L]], out$text))
    out$makes[[name]] <- makes
    out$at[[name]] <- i
  }
  out
}

# Of the `texts` that names stand for the ones of those in a piece of code, by name.
.pl_texts_in <- function(e, texts) texts[.pl_in_order(intersect(names(texts), all.names(e)))]
.pl_in_order <- function(names) sort(as.character(names), method = "radix")

# These for a run, and what of them is known at a step of it.
.pl_script <- function(x) {
  memo <- x$rules
  if (is.null(memo$script)) assign("script", .pl_script_values(memo$code), envir = memo)
  memo$script
}
.pl_script_at <- function(x, id) {
  script <- .pl_script(x)
  now <- match(x$nodes[[id]]$stmt %||% "", names(x$statements))
  by_then <- script$at < now
  known <- script$makes[which(by_then)]
  list(known = known, text = script$text[which(by_then)], given = script$given,
       masked = setdiff(script$given, names(known)),
       gives = script$gives[which(script$gives_at < now)])
}

# The rule by which step `id` of a run left out rows or made columns, as a text.
.pl_rule <- function(x, id) {
  memo <- x$rules
  # The steps above come first, for the columns that they made.
  todo <- id
  if (any(vapply(.pl_inputs(x, id), function(up) is.null(memo[[up]]), logical(1L)))) {
    todo <- c(intersect(names(x$nodes), .pl_upstream(x, id)), id)
  }
  for (one in todo) if (is.null(memo[[one]])) assign(one, .pl_rule_of(x, one), envir = memo)
  memo[[id]]
}

.pl_rule_of <- function(x, id) {
  node <- x$nodes[[id]]
  call <- .pl_call_of(node)
  verb <- if (is.null(call)) "" else .audit_call_name(call[[1L]])
  up <- unlist(node$parents)
  if (!verb %in% names(.pl_rule_verbs) || length(up) != 1L || isTRUE(node$inputs_omitted > 0L)) {
    return(NA_character_)
  }
  if (verb == "subset") {
    call <- tryCatch(match.call(subset.data.frame, call), error = function(e) call)
  }
  named <- names(call) %||% character(length(call))
  at <- c(which(named == .pl_rule_verbs[[verb]]), which(!nzchar(named))[-1L])[1L]
  if (is.na(at)) return(NA_character_)
  args <- as.list(call)[-c(1L, at)]
  above <- x$nodes[[up]]$col_names
  columns <- above
  if (verb == "[") {
    # `x[x$v > 1, ]`, but not `x[1:3, ]`, nor `x["v"]`. Which table that is goes by the name.
    of <- if (is.name(call[[at]])) as.character(call[[at]])
    if (length(args) < 2L || rlang::is_missing(args[[1L]]) ||
          !any(of %in% c(x$nodes[[up]]$name, x$nodes[[up]]$aliases))) return(NA_character_)
    if (rlang::is_call(args[[1L]], "which", n = 1L)) args[[1L]] <- args[[1L]][[2L]]
    if (!rlang::is_call(args[[1L]], .pl_tests)) return(NA_character_)
    columns <- NULL
  }
  # It leaves out no rows by these, and changes no values.
  beside <- switch(verb, subset = "select", filter = , filter_out = , mutate = , transmute = {
    c(".by", ".preserve", ".keep", ".before", ".after")
  })
  args <- args[!vapply(args, rlang::is_missing, logical(1L)) & !rlang::names2(args) %in% beside]
  if (verb == "drop_na" &&
        !all(vapply(args, function(a) !is.call(a) && as.character(a) %in% above, NA))) {
    return(NA_character_)
  }
  tables <- list(.data = above)
  if (is.name(call[[at]])) tables[[as.character(call[[at]])]] <- above

  script <- .pl_script_at(x, id)
  makes <- vapply(seq_along(args), function(i) {
    # What was made by the arguments before is there too.
    made <- if (verb %in% c("mutate", "transmute")) rlang::names2(args)[seq_len(i - 1L)]
    columns <- c(columns, made)
    .pl_makes(args[[i]], columns, tables, script$known, script$masked)
  }, character(1L))
  if (anyNA(makes)) return(NA_character_)
  its <- as.call(c(as.name(verb), args))
  # `drop_na()` goes by all columns when it is given none.
  all <- any(all.names(its) %in% .pl_for_columns) || (!length(args) && verb == "drop_na")
  uses <- .pl_in_order(if (all) above else intersect(above, .pl_words_in(its)))
  .pl_one_text(deparse(its), .pl_texts_in(its, script$text),
               vapply(uses, .pl_origin, character(1L), x = x, id = up))
}

# How the file of step `id` was read, as a text: the call without the path, and without what
# changes no values. NA when it does not say.
.pl_read_as <- function(x, id) {
  key <- .pl_env_key(id, "")
  if (!is.null(x$rules[[key]])) return(x$rules[[key]])
  node <- x$nodes[[id]]
  call <- .pl_call_of(node)
  if (is.null(call)) {
    # A long call is on record in full with its statement, if that is no longer.
    of <- .pl_calls_of(.pl_parsed(x$statements[[node$stmt %||% ""]]$code), node$op)
    call <- if (length(of) == 1L) of[[1L]]
  }
  out <- NA_character_
  if (!is.null(call)) {
    args <- as.list(call)[-1L]
    path <- rlang::names2(args) %in% c("file", "path", "input")
    if (!any(path)) path[which(!nzchar(rlang::names2(args)))[1L]] <- TRUE
    args <- args[!path & !rlang::names2(args) %in% c(
      "lazy", "altrep", "progress", "show_col_types", "num_threads", "n_max", "guess_max", "id"
    )]
    script <- .pl_script_at(x, id)
    said <- vapply(seq_along(args), function(i) {
      if (rlang::is_missing(args[[i]])) return(FALSE)
      !is.na(.pl_makes(args[[i]], known = script$known, masked = script$masked)) ||
        (rlang::names2(args)[[i]] == "col_select" &&
           .pl_selects(args[[i]], setdiff(all.vars(args[[i]]), script$given)))
    }, logical(1L))
    its <- as.call(c(as.name(node$op), args))
    if (all(said)) out <- .pl_one_text(deparse(its), .pl_texts_in(its, script$text))
  }
  assign(key, out, envir = x$rules)
  out
}

# The calls of function `fn` in a piece of code.
.pl_calls_of <- function(e, fn) {
  if (rlang::is_missing(e) || !(is.call(e) || is.expression(e))) return(NULL)
  c(if (is.call(e) && .audit_call_name(e[[1L]]) == fn) list(e),
    unlist(lapply(as.list(e), .pl_calls_of, fn), recursive = FALSE))
}

# Where column `col` of the table of step `id` comes from: what it is called in the file it was
# read from, with its type and how that was read, or the rule by which it was made. NA when
# neither is known.
#
# Of a join it is known for what the first table brings, which is not changed there.
.pl_origin <- function(x, id, col) {
  way <- character()
  repeat {
    key <- .pl_env_key(id, col)
    out <- x$rules[[key]]
    if (!is.null(out)) break
    way <- c(way, key)
    node <- x$nodes[[id]]
    up <- unique(c(unlist(node$parents), x$via_file[[id]]))
    if (identical(node$class, "read")) {
      # Of a file that the run wrote itself it is not known.
      if (length(up)) break
      type <- .subset2(x$columns[[node$cols[[match(col, node$col_names)]]]], "type")
      # The values of a factor go by all that are in the file.
      out <- if (!identical(type, "factor")) .pl_one_text(col, type, .pl_read_as(x, id))
      break
    }
    joined <- identical(node$class, "join") && length(up) == 2L &&
      .pl_join_type(node) %in% c("left", "inner", "semi", "anti") &&
      (col %in% node$diag$by_x || !col %in% x$nodes[[up[[2L]]]]$col_names)
    if (joined) up <- up[1L]
    called <- if (length(up) == 1L) .pl_called_above(x, up, id, col) else NA
    call <- .pl_call_of(node)
    verb <- if (is.null(call)) "" else .audit_call_name(call[[1L]])
    makes <- verb %in% c("mutate", "transmute", "transform")
    if (is.na(called) || (makes && !.pl_passed_on(x, id, up, col))) {
      # It is made there, if that is what it says.
      made <- is.na(called) || col %in% names(call) || any(all.names(call) %in% .pl_for_columns)
      out <- if (made) .pl_one_text(col, .pl_rule(x, id))
      break
    }
    if (!joined && !verb %in% names(.pl_rule_verbs) && !.pl_chooses(node, col) &&
          !.pl_passed_on(x, id, up, col)) break
    id <- up
    col <- called
  }
  out <- out %||% NA_character_
  for (key in way) assign(key, out, envir = x$rules)
  out
}

# Functions that hand on the table they are given, and those that call another one for each of
# several files or tables. The last ones put together what that gave.
.pl_around <- c(
  "(", "{", "suppressWarnings", "suppressMessages", "try", "as.data.frame", "as_tibble"
)
.pl_for_each <- c("lapply", "map")
.pl_for_each_and_bind <- c("map_dfr", "map_df")

# Code with `x %>% f(y)` in it written as `f(x, y)`.
.pl_unpiped <- function(e) {
  if (!is.call(e)) return(e)
  for (i in seq_along(e)) if (is.call(e[[i]])) e[[i]] <- .pl_unpiped(e[[i]])
  if (!rlang::is_call(e, "%>%", n = 2L)) return(e)
  f <- e[[3L]]
  if (!is.call(f) || nzchar(.audit_call_name(f)) || rlang::is_call(f, "(")) {
    return(as.call(list(f, e[[2L]])))
  }
  if (.pl_has_gaps(f) || rlang::is_call(f, "{")) return(e)
  at <- vapply(as.list(f), identical, logical(1L), quote(.))
  if (!any(at)) return(as.call(append(as.list(f), list(e[[2L]]), 1L)))
  f[at] <- list(e[[2L]])
  f
}

# The verb, one of `verbs`, whose table a piece of code gives as the verb made it, and NA when it
# gives anything else or that is not known: `read_csv(f)`, `suppressWarnings(read_csv(f))`, and
# `one(f)` where the script has `one <- function(f) read_csv(f)`.
.pl_verb_of <- function(e, script, verbs = .pl_followed) {
  while (is.call(e)) {
    fn <- .audit_call_name(e[[1L]])
    if (fn %in% script$given) fn <- script$gives[fn]
    if (!fn %in% .pl_around) return(if (fn %in% verbs) unname(fn) else NA_character_)
    e <- if (length(e) == 2L || (length(e) > 2L && fn != "{")) e[[2L]]
  }
  NA_character_
}

# The same for a function that is called for each of several files or tables.
.pl_verb_of_each <- function(f, script, verbs = .pl_followed) {
  if (rlang::is_call(f, "function")) return(.pl_verb_of(f[[3L]], script, verbs))
  if (rlang::is_call(f, "~", n = 1L)) return(.pl_verb_of(f[[2L]], script, verbs))
  .pl_verb_of(as.call(list(f)), script, verbs)
}

# The verbs whose tables a piece of code gives, each as the verb made it, and NA for one that may
# be no more than a part of such a table. One that is called for `each` of several files or tables
# has that for a name. A name in the code gives none, as its table was made before. What a dot
# stands for, which `%>%` hands on, is not known.
.pl_tables_made <- function(e, script, verbs = .pl_followed) {
  if (!is.call(e)) return(if (identical(e, quote(.))) NA_character_)
  if (.pl_has_gaps(e)) return(NA_character_)
  fn <- setdiff(.audit_call_name(e[[1L]]), script$given)
  if (identical(fn, "list")) {
    made <- lapply(unname(as.list(e))[-1L], .pl_tables_made, script = script, verbs = verbs)
    return(unlist(made))
  }
  if (length(e) > 2L && any(fn %in% .pl_for_each)) {
    return(c(each = .pl_verb_of_each(e[[3L]], script, verbs)))
  }
  .pl_verb_of(e, script, verbs)
}

# TRUE when all that a piece of code does is to put tables one below the other, as in
# `rbind(a, b)` and `do.call(rbind, lapply(files, read_csv))`: names, and what `verbs` gave.
# `script` has the names that the script gives something to (.pl_script_at()). The columns
# `cols` are to be the ones of the tables.
.pl_only_stacks <- function(code, script = NULL, verbs = .pl_readers, cols = character()) {
  e <- .pl_unpiped(if (length(code) == 1L) code[[1L]])
  own <- script$given
  while (is.call(e) && length(e) > 1L) {
    given <- rlang::is_call(e, c("<-", "="), n = 2L) && !is.call(e[[2L]])
    if (!given && !rlang::is_call(e, setdiff(.pl_around, c("{", own)))) break
    e <- e[[if (given) 3L else 2L]]
  }
  if (!is.call(e) || .pl_has_gaps(e)) return(FALSE)
  one_of <- function(f, fns) {
    (if (is.character(f)) f else .audit_call_name(f)) %in% setdiff(fns, own)
  }
  whole <- function(e) !anyNA(.pl_tables_made(e, script, verbs))
  stacks <- c("rbind", "bind_rows", "rbindlist", "vec_rbind", "list_rbind")
  if (.pl_id_column(e) %in% c(cols, NA)) return(FALSE)
  if (one_of(e[[1L]], stacks)) return(all(vapply(as.list(e)[-1L], whole, logical(1L))))
  if (length(e) < 3L) return(FALSE)
  if (one_of(e[[1L]], .pl_for_each_and_bind)) {
    return(!is.na(.pl_verb_of_each(e[[3L]], script, verbs)))
  }
  # Of two tables that a function is given, does it do no more than stack both?
  both <- function(f) {
    if (!rlang::is_call(f, "function")) return(one_of(f, stacks))
    does <- f[[3L]]
    is.call(does) && one_of(does[[1L]], stacks) &&
      !any(vapply(as.list(does)[-1L], is.call, logical(1L))) &&
      all(names(f[[2L]]) %in% all.vars(does))
  }
  one_of(e[[1L]], c("do.call", "Reduce")) && length(e) == 3L && both(e[[2L]]) && whole(e[[3L]])
}

# The column in which a call that stacks tables says which of them a row is from, and NA when
# the call does not have its name.
.pl_id_column <- function(call) {
  called <- unlist(lapply(c(".id", "names_to", "idcol"), function(arg) call[[arg]]))
  if (is.null(called)) return("")
  if (is.character(called) && length(called) == 1L) called else NA_character_
}
