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
  na.omit = "object", mutate = ".data", transmute = ".data", transform = "_data"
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

# Functions that are known for values of the script only. A date in a text is read in the way
# that the first ones of a column can be.
.pl_of_values <- c("c", ":", "seq", "list", "$", "[[", "as.Date", "ymd", "mdy", "dmy")

# What a piece of code makes: "row" for a value for each row of a table, made of what is in that
# row, "one" for a value that is the same whatever is in the table, "several" for more of them,
# and NA for anything else. The code names columns as they are (`columns`), or as part of a table
# (`tables`, by its name). `known` says the same of the names that stand for a value of the
# script. What else is called like a function here may be one of the script's own (`masked`).
.pl_makes <- function(e, columns = NULL, tables = list(), known = character(), masked = NULL) {
  if (is.name(e)) return(if (as.character(e) %in% columns) "row" else known[as.character(e)][[1L]])
  if (!is.call(e)) return(if (is.atomic(e) && length(e) == 1L) "one" else NA_character_)
  fn <- .audit_call_name(e[[1L]])
  args <- as.list(e)[-1L]
  if (!length(args) || fn %in% masked || "collapse" %in% names(args) ||
        any(vapply(args, rlang::is_missing, logical(1L)))) return(NA_character_)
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
  if (!"row" %in% makes) {
    if (!fn %in% c(.pl_by_row, .pl_of_values)) return(NA_character_)
    if (fn %in% c("$", "[[")) return("one")
    return(if (fn %in% c("c", ":", "seq", "list") || "several" %in% makes) "several" else "one")
  }
  # `id %in% parent` looks at the other rows, and several values are taken in turns.
  if (fn == "%in%") return(if (makes[[2L]] != "row") "row" else NA_character_)
  if (fn %in% .pl_by_row && !"several" %in% makes) "row" else NA_character_
}

# The ones that do the same to several columns, and TRUE when it is said which, by name or type.
.pl_for_columns <- c("across", "if_any", "if_all")
.pl_selects <- function(e, columns) {
  vars <- all.names(e, functions = FALSE)
  types <- paste0("is.", c("character", "numeric", "integer", "double", "logical", "factor"))
  all(vars %in% c(columns, types)) && all(setdiff(all.names(e), vars) %in% c(
    "c", "-", "!", ":", "where", "everything", "starts_with", "ends_with", "contains", "matches"
  ))
}

# The names to which a piece of code gives something, as an argument as well: `k` in `k <- 1`,
# `k$a[2] <- 1`, `for (k in 1:3) {}`, `function(k) k` and `with(list(k = 1), k)`.
.pl_names_given <- function(e) {
  if (!is.call(e) && !is.pairlist(e)) return(NULL)
  out <- names(e)
  if (length(e) > 2L && rlang::is_call(e, c("<-", "<<-", "=", "for", "%<>%", "%<-%"))) {
    of <- e[[2L]]
    while (is.call(of) && length(of) > 1L && !rlang::is_call(e, "%<-%")) of <- of[[2L]]
    out <- c(out, if (is.character(of)) of else all.names(of, functions = FALSE))
  }
  c(out, unlist(lapply(seq_along(e), function(i) {
    if (!rlang::is_missing(e[[i]])) .pl_names_given(e[[i]])
  })))
}

# One text for all of these, NA when one of them is.
.pl_one_text <- function(...) {
  parts <- c(...)
  if (anyNA(parts)) NA_character_ else rlang::hash(unname(parts))
}

# The names that the statements of a run give something to (`given`), and those that stand for a
# value of the script: they are given one once, at top level, by code that says what it is. Of
# these, what they stand for (`text`), what that is (`makes`) and which statement says so (`at`).
.pl_script_values <- function(side) {
  code <- lapply(side$code, function(text) {
    tryCatch(parse(text = text, keep.source = FALSE), error = function(e) NULL)
  })
  given <- unlist(lapply(seq_along(code), function(i) {
    if (!is.null(code[[i]])) return(unlist(lapply(code[[i]], .pl_names_given)))
    # A long one is not on record in full. When it makes a function, that is all it does.
    first <- regexpr("^[\\w.]+(?=\\s*(<-|=)\\s*function\\b)", side$code[[i]], perl = TRUE)
    if (first > 0L) regmatches(side$code[[i]], first) else NA_character_
  }))
  out <- list(given = given, text = character(), makes = character(), at = integer())
  # These can give something to any name.
  any_name <- c("load", "assign", "list2env", "eval", "evalq", "delayedAssign", "sys.source",
                "makeActiveBinding", "globalenv", ".GlobalEnv")
  if (anyNA(given) || any(any_name %in% unlist(lapply(code, all.names)))) return(out)
  once <- setdiff(given, given[duplicated(given)])
  for (i in seq_along(code)) {
    e <- if (length(code[[i]]) == 1L) code[[i]][[1L]]
    if (!rlang::is_call(e, c("<-", "="), n = 2L) || !as.character(e[[2L]])[[1L]] %in% once) next
    name <- as.character(e[[2L]])[[1L]]
    value <- e[[3L]]
    makes <- .pl_makes(value, known = out$makes, masked = setdiff(given, names(out$at)))
    if (is.na(makes)) next
    its <- names(out$text) %in% all.names(value)
    out$text[[name]] <- .pl_one_text(deparse(value), out$text[its])
    out$makes[[name]] <- makes
    out$at[[name]] <- i
  }
  out
}

# The rule by which step `id` of a run left out rows or made columns, as a text.
.pl_rule <- function(side, id) {
  memo <- side$rules
  if (is.null(memo$script)) assign("script", .pl_script_values(side), envir = memo)
  # The steps above come first, for the columns that they made.
  todo <- id
  if (any(vapply(.pl_inputs(side$x, id), function(up) is.null(memo[[up]]), logical(1L)))) {
    todo <- c(intersect(names(side$x$nodes), .pl_upstream(side$x, id)), id)
  }
  for (one in todo) if (is.null(memo[[one]])) assign(one, .pl_rule_of(side, one), envir = memo)
  memo[[id]]
}

.pl_rule_of <- function(side, id) {
  x <- side$x
  node <- x$nodes[[id]]
  call <- .pl_call_of(node)
  verb <- if (is.null(call)) "" else .audit_call_name(call[[1L]])
  up <- unlist(node$parents)
  if (!verb %in% names(.pl_rule_verbs) || length(up) != 1L || .pl_untold_input(side, id)) {
    return(NA_character_)
  }
  named <- names(call) %||% character(length(call))
  at <- c(which(named == .pl_rule_verbs[[verb]]), which(!nzchar(named))[-1L])[1L]
  if (is.na(at)) return(NA_character_)
  args <- as.list(call)[-c(1L, at)]
  above <- .pl_valid_text(x$nodes[[up]]$col_names)
  columns <- c(above, if (verb %in% c("mutate", "transmute")) .pl_valid_text(node$col_names))
  if (verb == "[") {
    # `x[x$v > 1, ]`, but not `x[1:3, ]`, nor `x["v"]`. Which table that is goes by the name.
    of <- if (is.name(call[[at]])) as.character(call[[at]])
    if (length(args) < 2L || rlang::is_missing(args[[1L]]) ||
          !any(of %in% c(x$nodes[[up]]$name, x$nodes[[up]]$aliases))) return(NA_character_)
    if (rlang::is_call(args[[1L]], "which", n = 1L)) args[[1L]] <- args[[1L]][[2L]]
    if (!rlang::is_call(args[[1L]], .pl_tests)) return(NA_character_)
    args <- args[!vapply(args, rlang::is_missing, logical(1L))]
    columns <- NULL
  }
  if (verb == "drop_na" && !all(vapply(args, function(a) as.character(a)[[1L]] %in% above, NA))) {
    return(NA_character_)
  }
  tables <- list(.data = above)
  if (is.name(call[[at]])) tables[[as.character(call[[at]])]] <- above
  # It leaves out no rows by that.
  if (verb == "subset") args$select <- NULL

  script <- side$rules$script
  known <- script$makes[script$at < match(node$stmt, names(x$statements))]
  makes <- vapply(args, .pl_makes, character(1L), columns, tables, known,
                  setdiff(script$given, names(known)))
  if (anyNA(makes)) return(NA_character_)
  its <- as.call(c(as.name(verb), args))
  # `drop_na()` goes by all columns when it is given none.
  all <- any(all.names(its) %in% .pl_for_columns) || (!length(args) && verb != "mutate")
  uses <- if (all) above else intersect(above, .pl_words_in(its))
  .pl_one_text(deparse(its), script$text[names(script$text) %in% all.names(its)],
               vapply(uses, .pl_origin, character(1L), side = side, id = up))
}

# The names and the texts in a piece of code.
.pl_words_in <- function(e) {
  if (is.character(e)) return(e)
  if (is.name(e)) return(as.character(e))
  if (is.call(e)) unlist(lapply(as.list(e), .pl_words_in))
}

# Where column `col` of the table of step `id` comes from: what it is called in the file it was
# read from, with its type, or the rule by which it was made. NA when neither is known.
#
# Of a join it is known for what the first table brings, which is not changed there.
.pl_origin <- function(side, id, col) {
  x <- side$x
  way <- character()
  repeat {
    key <- .pl_env_key(id, col)
    out <- side$rules[[key]]
    if (!is.null(out)) break
    way <- c(way, key)
    node <- x$nodes[[id]]
    up <- unique(c(unlist(node$parents), x$via_file[[id]]))
    reads <- identical(node$class, "read")
    if (!length(up) && reads) {
      type <- .subset2(x$columns[[node$cols[[match(col, .pl_valid_text(node$col_names))]]]], "type")
      # The values of a factor go by all that are in the file.
      out <- if (!identical(type, "factor")) .pl_one_text(col, type) else NA_character_
      break
    }
    joined <- identical(node$class, "join") && length(up) == 2L &&
      .pl_join_type(node) %in% c("left", "inner", "semi", "anti") &&
      (col %in% node$diag$by_x || !col %in% .pl_valid_text(x$nodes[[up[[2L]]]]$col_names))
    if (joined) up <- up[1L]
    called <- if (length(up) == 1L) .pl_called_above(x, up, id, col) else NA
    call <- .pl_call_of(node)
    verb <- if (is.null(call)) "" else .audit_call_name(call[[1L]])
    makes <- verb %in% c("mutate", "transmute", "transform")
    if (is.na(called) || (makes && !.pl_passed_on(x, id, up, col))) {
      # It is made there, if that is what it says.
      made <- is.na(called) || col %in% names(call) || any(all.names(call) %in% .pl_for_columns)
      out <- if (made) .pl_one_text(col, .pl_rule(side, id)) else NA_character_
      break
    }
    if (!joined && !reads && !verb %in% names(.pl_rule_verbs) && !.pl_chooses(node, col) &&
          !.pl_passed_on(x, id, up, col)) {
      out <- NA_character_
      break
    }
    id <- up
    col <- called
  }
  for (key in way) assign(key, out, envir = side$rules)
  out
}
