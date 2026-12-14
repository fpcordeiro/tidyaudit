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
#   S3 dispatch, `parent.frame()` and error calls behave as in an unaudited run.
#
# Nothing in another package's namespace is modified. Package-internal calls
# resolve through their own imports and never reach the shims, so only calls
# written in the user's code are recorded.

# Package-level state for the pipeline tracer. `session` is the active
# recording (or NULL); `shim_env` the attached environment (or NULL).
.pl <- new.env(parent = emptyenv())
.pl$session  <- NULL
.pl$shim_env <- NULL
.pl$shims    <- new.env(parent = emptyenv())
.pl$tags     <- new.env(parent = emptyenv())
.pl$last     <- NULL
.pl$attaching <- 0L
# NULL, or the constants a deparsed call may show (see .pl_deparse()).
.pl$literals <- NULL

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

.pl_instrument <- function(fn, key, enter = .pl_hook_enter, exit = .pl_hook_exit) {
  if (is.primitive(fn) || is.null(body(fn))) return(fn)
  # A body that registers its own exit handler without `add = TRUE` would
  # replace ours, so those functions get a separate outer frame instead.
  if ("on.exit" %in% all.names(body(fn))) {
    .pl_wrap(fn, key, enter, exit)
  } else {
    .pl_clone(fn, key, enter, exit)
  }
}

# Same function, with hooks at entry and exit. `returnValue()` yields the
# result even when the body is a single UseMethod() call.
.pl_clone <- function(fn, key, enter, exit) {
  shim <- fn
  body(shim) <- bquote({
    .(enter)(.(key), environment(), sys.call(), parent.frame())
    on.exit(
      .(exit)(.(key), environment(), returnValue(default = .(.pl_missing))),
      add = TRUE
    )
    .(body(fn))
  })
  shim
}

# An outer frame owns the hooks and evaluates the original call in the
# caller's frame, so `parent.frame()` inside the function is unchanged. The
# inner clone only reports its own frame, which is where the arguments live.
.pl_wrap <- function(fn, key, enter, exit) {
  inner <- fn
  body(inner) <- bquote({
    .(.pl_hook_frame)(environment())
    .(body(fn))
  })
  # The outer function never touches its arguments (the call is re-evaluated
  # from sys.call()), so it can advertise the original formals to args() and
  # editor autocompletion.
  outer <- function(...) NULL
  formals(outer) <- formals(fn)
  body(outer) <- bquote({
    .(enter)(.(key), environment(), sys.call(), parent.frame())
    on.exit(
      .(exit)(.(key), environment(), returnValue(default = .(.pl_missing))),
      add = TRUE
    )
    .tidyaudit_call <- sys.call()
    .tidyaudit_call[[1L]] <- .(inner)
    eval(.tidyaudit_call, parent.frame())
  })
  environment(outer) <- baseenv()
  outer
}


# -- The attached environment -------------------------------------------------

# What `name` would resolve to without the shims, instrumented if tracked.
.pl_lookup <- function(name, env) {
  from <- parent.env(env)
  val <- get0(name, envir = from, inherits = TRUE, ifnotfound = .pl_missing)
  if (inherits(val, "tidyaudit_missing")) {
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

# The instrumented stand-in for `val` if it is a function we follow.
.pl_stand_in <- function(name, val) {
  if (is.null(.pl$session)) return(val)
  if (name %in% .pl_attachers && .pl_is_attacher(name, val)) {
    return(.pl_attacher_for(name, val))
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
  if (!is.function(fn) || is.primitive(fn)) return(FALSE)
  home <- tryCatch(environmentName(topenv(environment(fn))), error = function(e) "")
  identical(home, "conflicted")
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

.pl_attach_enter <- function(key, frame, call, caller) {
  if (is.null(.pl$session)) return(invisible(NULL))
  .pl$attaching <- .pl$attaching + 1L
  if (.pl$attaching == 1L) .pl_detach_shims()
  invisible(NULL)
}

.pl_attach_exit <- function(key, frame, value) {
  if (.pl$attaching < 1L) return(invisible(NULL))
  .pl$attaching <- .pl$attaching - 1L
  if (.pl$attaching == 0L && !is.null(.pl$session)) .pl_attach_shims()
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
  assign("source", .pl_source, envir = env)
  .pl$shim_env <- env
  # Under Rscript the environment also tells how the session ends; see
  # .pl_last().
  if (isTRUE(.pl$session$watch_exit)) .pl_watch_exit()
  invisible(env)
}

.pl_detach_shims <- function() {
  while (.pl_shim_name %in% search()) {
    detach(.pl_shim_name, character.only = TRUE)
  }
  .pl$shim_env <- NULL
  invisible(NULL)
}

# Attaching a tracked package after auditing starts would mask the shims.
# library() and require() are handled above; this covers packages attached by
# other means (attachNamespace(), pacman, a package's own .onAttach).
.pl_reattach_hook <- function(...) {
  if (is.null(.pl$session) || .pl$attaching > 0L) return(invisible(NULL))
  tryCatch({
    if (!identical(match(.pl_shim_name, search()), 2L)) {
      .pl_detach_shims()
      .pl_attach_shims()
    }
  }, error = function(e) NULL)
  invisible(NULL)
}

# Anything can attach an environment in front of the shims once they are in
# place: attach(), devtools::load_all(), a package that manages the search
# path. Tracked names it defines would then be called without being seen. The
# shims are therefore put back on top at every statement boundary. Returns the
# tracked names that were masked in the meantime, so that the gap can be
# reported; character(0) when nothing was hidden.
.pl_reseat_shims <- function() {
  if (is.null(.pl$session) || .pl$attaching > 0L) return(character())
  path <- search()
  pos <- match(.pl_shim_name, path)
  if (identical(pos, 2L)) return(character())
  masked <- character()
  if (is.na(pos)) {
    # Detached altogether: nothing was being followed.
    masked <- "every tracked function"
  } else {
    tracked <- names(.pl_by_name)
    for (k in seq.int(2L, pos - 1L)) {
      masked <- c(masked, intersect(tracked, ls(pos.to.env(k), all.names = TRUE)))
    }
  }
  .pl_detach_shims()
  .pl_attach_shims()
  unique(masked)
}

.pl_tracked_pkgs <- function() {
  unique(vapply(.pl_specs, function(s) s$pkg, character(1L)))
}

.pl_install_shims <- function() {
  .pl$attaching <- 0L
  .pl_detach_shims()
  .pl_attach_shims()
  for (pkg in c(.pl_tracked_pkgs(), "tidyverse")) {
    setHook(packageEvent(pkg, "attach"), .pl_reattach_hook, action = "append")
  }
  invisible(NULL)
}

.pl_remove_shims <- function() {
  .pl_detach_shims()
  for (pkg in c(.pl_tracked_pkgs(), "tidyverse")) {
    event <- packageEvent(pkg, "attach")
    hooks <- Filter(function(h) !identical(h, .pl_reattach_hook), getHook(event))
    setHook(event, hooks, action = "replace")
  }
  # Clones close over nothing session-specific, but dropping them releases the
  # originals and guarantees a fresh start for the next run.
  rm(list = ls(.pl$shims, all.names = TRUE), envir = .pl$shims)
  invisible(NULL)
}
