# Pipeline audit: intercepting verbs without changing user code.
#
# PROTOTYPE. Auditing must not require edits to a script, so tracked functions
# (dplyr/tidyr verbs, readers, writers) are intercepted by *masking*, the same
# mechanism R uses when one attached package masks another:
#
# * An environment is attached at the top of the search path. It holds one
#   active binding per tracked function name, replacements for `::` and
#   `source()`, and stand-ins for the few base functions the audit has to know
#   about: `library()` and `require()`, `quit()` and `q()`.
# * Each binding resolves, at lookup time, to whatever the user would have
#   called without auditing. If that is a tracked function, the binding returns
#   an instrumented clone; otherwise it returns the original untouched. So
#   `filter()` stays `stats::filter()` until dplyr is attached, and a function
#   of the same name from an untracked package passes straight through.
# * A clone has the same formals, environment and body as the original, plus an
#   entry hook and an exit hook. No frame is added, so non-standard evaluation,
#   S3 dispatch, `parent.frame()` and the calls that warnings and errors name
#   are those of an unaudited run.
#
# Nothing in another package's namespace is modified. Package-internal calls
# resolve through their own imports and never reach the shims, so only calls
# written in the user's code are recorded. One is looked at: the call of vroom
# that a reader of readr makes, for the path that vroom then has in memory (see
# .pl_reader_colon()).

# Package-level state for the pipeline tracer. `session` is the active
# recording (or NULL); `shim_env` the attached environment (or NULL).
.pl <- new.env(parent = emptyenv())
.pl$session  <- NULL
.pl$shim_env <- NULL
.pl$shims    <- new.env(parent = emptyenv())
.pl$tags     <- new.env(parent = emptyenv())
.pl$last     <- NULL
.pl$attaching <- 0L
.pl$attach_open <- list()
# TRUE from the moment a package is attached by a library() call the audit did
# not stand in for, until that call has returned (see .pl_reattach_hook()).
.pl$transparent <- FALSE
# NULL, or the constants a deparsed call may show (see .pl_deparse()).
.pl$literals <- NULL
# NULL, or what .pl_registered_methods() last found, with what it read. Kept
# from one audit to the next: it is checked against what is registered every
# time it is used.
.pl$registered <- NULL
# What .pl_registered() works out from the names in each table of methods.
.pl$tables <- NULL
# The stand-in for source() while the shims are attached (see .pl_source()).
.pl$source_shim <- NULL

.pl_shim_name <- "tidyaudit:shims"

# Returned by `returnValue()` when a tracked call exits through an error.
.pl_missing <- structure(list(), class = "tidyaudit_missing")


# -- Tracked functions --------------------------------------------------------

# One entry per tracked function, keyed "pkg::fn".
#   class  operation family, which selects the diagnostics that are computed
#   data   formals holding data-frame inputs (NULL = the first formal)
#   dots   TRUE when the data frames arrive through `...`
#   path   formal holding the file path of a reader or writer
.pl_specs <- local({
  specs <- list()
  add <- function(pkg, fns, class, data = NULL, dots = FALSE, path = NULL) {
    for (fn in fns) {
      key <- paste0(pkg, "::", fn)
      specs[[key]] <<- list(key = key, pkg = pkg, fn = fn, class = class,
                            data = data, dots = dots, path = path)
    }
  }

  add("dplyr", c("filter", "filter_out"), "filter")
  add("dplyr", c("slice", "slice_head", "slice_tail", "slice_min", "slice_max",
                 "slice_sample", "sample_n", "sample_frac"), "slice")
  add("dplyr", "distinct", "distinct")
  add("dplyr", c("mutate", "transmute", "add_count", "add_tally"), "mutate")
  add("dplyr", c("select", "rename", "rename_with", "relocate"), "select")
  add("dplyr", "arrange", "arrange")
  add("dplyr", c("group_by", "ungroup", "rowwise"), "group")
  add("dplyr", c("summarise", "summarize", "reframe", "count", "tally"),
      "summarise")
  add("dplyr", c("left_join", "right_join", "inner_join", "full_join",
                 "semi_join", "anti_join", "cross_join", "nest_join"),
      "join", data = c("x", "y"))
  add("dplyr", c("union", "union_all", "intersect", "setdiff"), "setop",
      data = c("x", "y"))
  add("dplyr", c("rows_insert", "rows_append", "rows_update", "rows_patch",
                 "rows_upsert", "rows_delete"), "setop", data = c("x", "y"))
  add("dplyr", c("bind_rows", "bind_cols"), "bind", dots = TRUE)
  add("dplyr", "collect", "collect")

  add("tidyr", c("pivot_longer", "pivot_wider", "gather", "spread", "nest",
                 "unnest", "unnest_longer", "unnest_wider", "complete",
                 "expand", "separate_rows", "separate_longer_delim",
                 "uncount"), "reshape")
  add("tidyr", c("separate", "separate_wider_delim", "separate_wider_regex",
                 "separate_wider_position", "unite", "extract"), "mutate")
  add("tidyr", c("replace_na", "fill"), "fill")
  add("tidyr", "drop_na", "drop_na")

  add("janitor", c("clean_names", "remove_empty", "remove_constant"), "select")

  add("readr", c("read_csv", "read_csv2", "read_tsv", "read_delim",
                 "read_table", "read_fwf", "read_rds"), "read", path = "file")
  add("readr", c("write_csv", "write_csv2", "write_tsv", "write_delim",
                 "write_excel_csv", "write_excel_csv2", "write_rds"),
      "write", data = "x", path = "file")
  add("utils", c("read.csv", "read.csv2", "read.delim", "read.delim2",
                 "read.table"), "read", path = "file")
  # write.csv() re-dispatches to write.table() in the caller's frame, so the
  # inner call is the one that is recorded.
  add("utils", "write.table", "write", data = "x", path = "file")
  add("base", "readRDS", "read", path = "file")
  add("base", "saveRDS", "write", data = "object", path = "file")
  add("readxl", c("read_excel", "read_xlsx", "read_xls"), "read", path = "path")
  add("writexl", "write_xlsx", "write", data = "x", path = "path")
  add("haven", c("read_dta", "read_sav", "read_xpt", "read_stata",
                 "read_spss"), "read", path = "file")
  add("haven", "read_sas", "read", path = "data_file")
  add("haven", c("write_dta", "write_sav", "write_xpt"), "write",
      data = "data", path = "path")
  add("arrow", c("read_parquet", "read_feather", "read_csv_arrow"), "read",
      path = "file")
  add("arrow", c("write_parquet", "write_feather"), "write", data = "x",
      path = "sink")
  add("data.table", "fread", "read", path = "input")
  add("data.table", "fwrite", "write", data = "x", path = "file")
  add("vroom", "vroom", "read", path = "file")
  add("vroom", "vroom_write", "write", data = "x", path = "file")

  # Base verbs that are data-frame centric. rbind()/cbind() are left to the
  # statement-level fallback: they are called far too often on vectors and
  # matrices to be worth a hook on every call.
  add("base", "merge", "join", data = c("x", "y"))
  add("base", "subset", "filter")
  add("base", "transform", "mutate")

  # tidylog masks dplyr/tidyr with thin wrappers; record at that level so
  # audited scripts that also log are still traced.
  for (key in names(specs)) {
    spec <- specs[[key]]
    if (spec$pkg %in% c("dplyr", "tidyr")) {
      spec$key <- paste0("tidylog::", spec$fn)
      spec$pkg <- "tidylog"
      specs[[spec$key]] <- spec
    }
  }
  specs
})

# The readers, and all of these that give a table.
.pl_readers <- unique(unlist(lapply(.pl_specs, function(s) if (s$class == "read") s$fn)))
.pl_followed <- unique(unlist(lapply(.pl_specs, function(s) if (s$class != "write") s$fn)))

# Tracked keys by bare function name, for resolving an unqualified call.
.pl_by_name <- local({
  keys <- names(.pl_specs)
  split(keys, vapply(.pl_specs, function(s) s$fn, character(1L)))
})

# The spec key that owns function object `fn` under `name`, or NULL. Identity
# is checked against what the package provides under that name, so unrelated
# functions of the same name are ignored.
.pl_owner <- function(name, fn) {
  for (key in .pl_by_name[[name]]) {
    pkg <- .pl_specs[[key]]$pkg
    if (!isNamespaceLoaded(pkg)) next
    orig <- get0(name, envir = asNamespace(pkg), inherits = FALSE)
    # A function the package re-exports is not defined in its namespace:
    # dplyr's union(), intersect() and setdiff() come from generics.
    if (is.null(orig)) {
      orig <- tryCatch(getExportedValue(pkg, name), error = function(e) NULL)
    }
    if (!is.null(orig) && identical(orig, fn)) return(key)
  }
  NULL
}


# -- Instrumentation ----------------------------------------------------------

# An instrumented stand-in for `fn`, cached per function object.
.pl_shim_for <- function(key, fn) {
  cached <- .pl$shims[[key]]
  if (!is.null(cached) && identical(cached$orig, fn)) return(cached$shim)
  shim <- .pl_instrument(fn, key)
  .pl$shims[[key]] <- list(orig = fn, shim = shim)
  shim
}

# Same function, with hooks at entry and exit. `returnValue()` yields the
# result even when the body is a single UseMethod() call.
.pl_instrument <- function(fn, key, enter = .pl_hook_enter, exit = .pl_hook_exit) {
  if (is.primitive(fn) || is.null(body(fn))) return(fn)
  hook <- bquote(on.exit(
    .(exit)(.(key), environment(), returnValue(default = .(.pl_missing))),
    add = TRUE
  ))
  shim <- fn
  body(shim) <- bquote({
    .(enter)(.(key), environment(), sys.call(), parent.frame())
    .(hook)
    .(.pl_keep_hook(body(fn), hook))
  })
  shim
}

# A body that sets an exit handler of its own without `add = TRUE`, or clears
# them all with a bare `on.exit()`, would take the audit's handler away with
# the rest. Every such call in the body is followed by one that puts it back,
# so the function keeps its own frame and nothing stands between it and its
# caller. Where a call turns out to have added after all (`add` was written as
# an expression) the audit's handler is registered twice, which is why it has
# to do nothing the second time it runs.
.pl_keep_hook <- function(expr, hook) {
  if (!is.call(expr)) return(expr)
  head <- expr[[1L]]
  # Code that runs elsewhere, or not at all: a function defined in the body
  # has exit handlers of its own, and a quoted call is data.
  inert <- c("function", "quote", "bquote", "substitute", "expression", "~")
  if (is.symbol(head) && as.character(head) %in% inert) return(expr)
  if (identical(head, quote(on.exit)) || identical(head, quote(base::on.exit))) {
    matched <- tryCatch(
      match.call(function(expr = NULL, add = FALSE, after = TRUE) NULL, expr),
      error = function(e) NULL
    )
    if (!is.null(matched) && isTRUE(matched$add)) return(expr)
    return(call("{", expr, hook))
  }
  for (i in seq_along(expr)) {
    part <- expr[[i]]
    if (!missing(part) && is.call(part)) expr[[i]] <- .pl_keep_hook(part, hook)
  }
  expr
}


# -- The attached environment -------------------------------------------------

# What `name` would resolve to without the shims, instrumented if tracked.
.pl_lookup <- function(name, env) {
  from <- parent.env(env)
  val <- get0(name, envir = from, inherits = TRUE, ifnotfound = .pl_missing)
  if (.pl_is_missing(val)) {
    # Whatever defined the name when the shims went up is gone since.
    stop(sprintf("object '%s' not found", name), call. = FALSE)
  }
  if (!is.function(val)) {
    # A variable shadows the function. Calls skip non-functions, so answer
    # with the function a call would reach; a plain variable reference never
    # gets here because the variable is found before the search path.
    fval <- get0(name, envir = from, mode = "function", inherits = TRUE)
    if (is.null(fval)) return(val)
    val <- fval
  }
  .pl_stand_in(name, val)
}

# Replacement for `::` so that `dplyr::filter(...)` is traced as well.
.pl_double_colon <- function(pkg, name) {
  pkg <- as.character(substitute(pkg))
  name <- as.character(substitute(name))
  val <- getExportedValue(pkg, name)
  if (is.function(val)) .pl_stand_in(name, val) else val
}

# `::` as the readers of readr find it, in their own frame while they run: all that they do is
# to call vroom::vroom(), which makes text in memory of the path that it is given. So the audit
# does not have to read a path of the script's to know which file it was (.pl_listed_path()).
.pl_reader_colon <- function(pkg, name) {
  pkg <- as.character(substitute(pkg))
  name <- as.character(substitute(name))
  val <- getExportedValue(pkg, name)
  if (pkg == "vroom" && name == "vroom") .pl_stand_in(name, val) else val
}

# The instrumented stand-in for `val` if it is a function we follow.
#
# Finding what a name means is R's work, done before this is called, and what
# R says while doing it is the script's to hear. Working out what stands in
# for it is the audit's own; see .pl_own_code().
.pl_stand_in <- function(name, val) {
  s <- .pl$session
  if (is.null(s)) return(val)
  .pl_own_code(s, paste0("warning while standing in for ", name), .pl_stand_in_for(name, val))
}

.pl_stand_in_for <- function(name, val) {
  if (.pl$transparent) {
    if (.pl_library_running()) return(val)
    .pl$transparent <- FALSE
  }
  # What is followed is told by being that very function. One that holds a
  # value that is not in memory is the script's own, and is not compared with
  # any (.pl_is_fn()).
  if (!.pl_in_memory(val)) return(val)
  if (name %in% .pl_attachers && .pl_is_attacher(name, val)) {
    return(.pl_attacher_for(name, val))
  }
  # `base::source()` is source() by another spelling.
  if (identical(name, "source") && !is.null(.pl$source_shim) &&
      identical(val, get("source", envir = baseenv()))) {
    return(.pl$source_shim)
  }
  if (name %in% .pl_quitters && identical(val, get(name, envir = baseenv()))) {
    return(.pl_quitter_for(name, val))
  }
  key <- .pl_owner(name, val)
  if (is.null(key)) val else .pl_shim_for(key, val)
}

# library() and require() are followed for one reason: the shims step aside
# while a package attaches, so the package lands exactly where it would have
# and R prints exactly the masking messages it would have printed. They are
# put back on top afterwards.
.pl_attachers <- c("library", "require")

# The conflicted package puts its own library() and require() in front of
# base's. They re-attach conflicted's environment at the top of the search
# path when they finish, so the shims have to go back on top after them too.
.pl_is_attacher <- function(name, fn) {
  if (identical(fn, get(name, envir = baseenv()))) return(TRUE)
  is.function(fn) && !is.primitive(fn) && isNamespaceLoaded("conflicted") &&
    .pl_env_within(environment(fn), asNamespace("conflicted"))
}

.pl_attacher_for <- function(name, fn) {
  key <- paste0("base::", name)
  cached <- .pl$shims[[key]]
  if (!is.null(cached) && identical(cached$orig, fn)) return(cached$shim)
  shim <- .pl_instrument(fn, key, enter = .pl_attach_enter, exit = .pl_attach_exit)
  .pl$shims[[key]] <- list(orig = fn, shim = shim)
  shim
}

# quit() and q() are followed so that a script that ends the session says how:
# with which status, and whether `.Last()` is to run. See .pl_session_exit().
.pl_quitters <- c("quit", "q")

.pl_quitter_for <- function(name, fn) {
  key <- paste0("base::", name)
  cached <- .pl$shims[[key]]
  if (!is.null(cached) && identical(cached$orig, fn)) return(cached$shim)
  # Something else has taken the place of base's function; leave it be.
  if (!identical(names(formals(fn)), c("save", "status", "runLast"))) return(fn)
  shim <- function(save, status, runLast) {
    # Evaluated once each, in the order quit() itself takes them.
    force(save)
    force(status)
    force(runLast)
    .pl_quitting(list(status = status, runLast = runLast))
    # Reached only when the session did not end after all.
    on.exit(.pl_quitting(NULL), add = TRUE)
    fn(save, status, runLast)
  }
  formals(shim) <- formals(fn)
  .pl$shims[[key]] <- list(orig = fn, shim = shim)
  shim
}

# The calls to library() and require() that are under way are kept by their
# frames, so that an exit handler that runs a second time (see
# .pl_keep_hook()) finds its call closed already.
#
# Taking the stand-ins away and putting them back is the audit's own work
# around a call that is the script's; see .pl_own_code().
.pl_attach_enter <- function(key, frame, call, caller) {
  s <- .pl$session
  if (is.null(s)) return(invisible(NULL))
  .pl_own_code(s, "warning while a package was attached", {
    .pl$attach_open <- c(.pl$attach_open, list(frame))
    .pl$attaching <- length(.pl$attach_open)
    if (.pl$attaching == 1L) .pl_detach_shims()
  })
  invisible(NULL)
}

.pl_attach_exit <- function(key, frame, value) {
  mine <- vapply(.pl$attach_open, identical, logical(1L), frame)
  if (!any(mine)) return(invisible(NULL))
  .pl$attach_open <- .pl$attach_open[!mine]
  .pl$attaching <- length(.pl$attach_open)
  s <- .pl$session
  if (.pl$attaching == 0L && !is.null(s)) {
    .pl_own_code(s, "warning while a package was attached", .pl_attach_shims())
  }
  invisible(NULL)
}

.pl_attach_shims <- function() {
  # Called through get() so the shim environment can be created empty, which
  # attach() only does for NULL; the bindings are then defined in place.
  attach_fn <- get("attach", envir = baseenv())
  env <- attach_fn(NULL, pos = 2L, name = .pl_shim_name, warn.conflicts = FALSE)
  rest <- parent.env(env)
  for (name in c(names(.pl_by_name), .pl_attachers, .pl_quitters)) {
    # A name nothing on the search path defines gets no stand-in, so that a
    # reference to it fails exactly as it does without the audit. The shims
    # are rebuilt whenever a package is attached, which is when that changes.
    if (!exists(name, envir = rest, inherits = TRUE)) next
    local({
      nm <- name
      makeActiveBinding(nm, function() .pl_lookup(nm, env), env)
    })
  }
  assign("::", .pl_double_colon, envir = env)
  .pl$source_shim <- .pl_source_shim()
  assign("source", .pl$source_shim, envir = env)
  .pl$shim_env <- env
  # Under Rscript the environment also tells how the session ends; see
  # .pl_last().
  if (isTRUE(.pl$session$watch_exit)) .pl_watch_exit()
  invisible(env)
}

# Taking something off the search path goes through its names: R's detach()
# reads those of everything attached, and there is no other way.
.pl_detach_shims <- function() {
  while (.pl_shim_name %in% search()) {
    detach(.pl_shim_name, character.only = TRUE)
  }
  .pl$shim_env <- NULL
  .pl$source_shim <- NULL
  invisible(NULL)
}

# Attaching a tracked package after auditing starts would mask the shims.
# library() and require() are handled above; this covers packages attached by
# other means (attachNamespace(), pacman, a package's own .onAttach).
#
# R runs this hook as soon as the package is on the search path. When it was
# put there by a library() call made inside another package (pacman::p_load(),
# librarian::shelf()), that call goes on to list what the new package masks
# and what masks it, and would find the stand-ins sitting on top of every verb
# it has just attached. So until that call returns, the stand-ins answer with
# the functions they stand for, and library() reports what it reports without
# the audit.
.pl_reattach_hook <- function(...) {
  s <- .pl$session
  if (is.null(s) || .pl$attaching > 0L) return(invisible(NULL))
  .pl_own_code(s, "warning while a package was attached", tryCatch({
    if (!.pl_same_env(parent.env(globalenv()), .pl$shim_env)) {
      .pl_detach_shims()
      .pl_attach_shims()
    }
    .pl$transparent <- TRUE
  }, error = function(e) NULL))
  invisible(NULL)
}

# TRUE while a call to base R's own library() is on the stack.
.pl_library_running <- function() {
  for (k in seq_len(sys.nframe())) {
    if (.pl_runs(k, "library")) return(TRUE)
  }
  FALSE
}

# Anything can attach an environment in front of the shims once they are in
# place: attach(), devtools::load_all(), a package that manages the search
# path. Tracked names it defines would then be called without being seen. The
# shims are therefore put back on top at every statement boundary. Returns the
# tracked names that were masked in the meantime, so that the gap can be
# reported; character(0) when nothing was hidden.
#
# This is asked twice for every statement, and goes by what is attached and not
# by how it is called: a script can give what it attaches any name.
.pl_reseat_shims <- function() {
  if (is.null(.pl$session) || .pl$attaching > 0L) return(character())
  env <- parent.env(globalenv())
  if (.pl_same_env(env, .pl$shim_env)) return(character())
  masked <- character()
  tracked <- names(.pl_by_name)
  while (!identical(env, emptyenv()) && !.pl_same_env(env, .pl$shim_env)) {
    masked <- c(masked, intersect(tracked, ls(env, all.names = TRUE)))
    env <- parent.env(env)
  }
  # Detached altogether: nothing was being followed.
  if (identical(env, emptyenv())) masked <- "every tracked function"
  .pl_detach_shims()
  .pl_attach_shims()
  unique(masked)
}

.pl_tracked_pkgs <- function() {
  unique(vapply(.pl_specs, function(s) s$pkg, character(1L)))
}

.pl_install_shims <- function() {
  .pl$attaching <- 0L
  .pl$attach_open <- list()
  .pl$transparent <- FALSE
  .pl_detach_shims()
  .pl_attach_shims()
  for (pkg in c(.pl_tracked_pkgs(), "tidyverse")) {
    setHook(packageEvent(pkg, "attach"), .pl_reattach_hook, action = "append")
  }
  invisible(NULL)
}

.pl_remove_shims <- function() {
  .pl_detach_shims()
  .pl$attach_open <- list()
  .pl$attaching <- 0L
  .pl$transparent <- FALSE
  for (pkg in c(.pl_tracked_pkgs(), "tidyverse")) {
    event <- packageEvent(pkg, "attach")
    hooks <- Filter(function(h) !.pl_is_fn(h, .pl_reattach_hook), getHook(event))
    setHook(event, hooks, action = "replace")
  }
  # Clones close over nothing session-specific, but dropping them releases the
  # originals and guarantees a fresh start for the next run.
  rm(list = ls(.pl$shims, all.names = TRUE), envir = .pl$shims)
  invisible(NULL)
}
