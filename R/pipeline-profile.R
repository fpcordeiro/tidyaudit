# Pipeline audit: table and column profiles.
#
# PROTOTYPE. Every node carries a profile of its table: one summary per column.
# Column summaries live in a pool and are shared between nodes. A verb that
# leaves a column untouched returns the very same vector, so a column that is
# one of the input's columns, by its address and its guard, reuses the input's
# summary rather than being recomputed. That makes the common verbs (mutate,
# select, rename, group_by) nearly free to profile, and keeps the report small.

.pl_default_opts <- function() {
  list(
    # Above this many rows, distribution statistics (quantiles, distinct
    # counts, top values, string checks) use an evenly spaced sample, and the
    # counts they give are scaled up to the column and reported as estimates.
    # Row counts, missing counts, ranges, sums and means stay exact.
    sample_above   = 200000L,
    sample_size    = 100000L,
    top_n          = 8L,
    # Record data values in the audit: the smallest and largest value, the
    # quartiles and totals of each column, its most frequent categories,
    # example keys, and what warnings and errors say. Set to FALSE for an audit
    # that holds names, types, and counts and shares of rows, and no value.
    values         = TRUE,
    max_stmt_nodes = 150L,
    max_parents    = 12L,
    max_variants   = 5000L,
    filter_na_rows = 5000000L,
    join_checks    = TRUE,
    # Whole-row duplicate counts are taken for tables entering the pipeline,
    # up to this many cells.
    dup_cells      = 5000000L,
    # Text columns with at most this many distinct values keep their full
    # value set, so that a later run can tell which categories are new.
    max_levels     = 30L
  )
}

# What the columns of a table are known by: where each one lives, and its
# guard. Where it lives is not enough. An input may be gone by the time a step
# is recorded, and another vector live where one of its columns did.
.pl_vector_key <- function(fp) paste(fp$col_addr, fp$col_guard, sep = "\r")

.pl_profile <- function(s, value, fp, parents) {
  # Vector -> pooled profile id, from the inputs of this step.
  known <- character()
  for (pid in parents) {
    p <- s$nodes[[pid]]
    if (is.null(p) || !identical(p$nrow, fp$nrow)) next
    ids <- p$cols
    names(ids) <- .pl_vector_key(p)
    known <- c(known, ids)
  }

  n <- length(fp$col_addr)
  # Each column's profile in the inputs, if it has one: the first input that
  # holds the same vector. Looked up for all columns at once, because a name
  # is found in a vector by reading the vector from its start.
  addr <- unname(fp$col_addr)
  found <- match(.pl_vector_key(fp), names(known))
  # `[` finds neither a missing name nor an empty one, whatever the names are.
  found[is.na(addr) | !nzchar(addr)] <- NA
  ids <- unname(known)[found]
  cols <- character(n)
  n_na <- 0
  # What the gate said of each column when this table was looked at: NULL
  # when every one of them can be read (pipeline-gate.R).
  look <- fp$look
  left <- integer()
  for (j in seq_len(n)) {
    id <- ids[[j]]
    ok <- is.null(look) || look$ok[[j]]
    # A column the inputs carried while it was not in memory has a profile
    # that says so and nothing else. It is the very same vector, and may be
    # in memory by now: it is then examined here, once, for this step and the
    # ones after it. The steps before it stay as they were recorded.
    was <- NA_character_
    if (!is.na(id) && ok && .pl_is_unexamined(s$colprof[[id]])) {
      was <- id
      id <- get0(id, envir = s$late, inherits = FALSE) %||% NA_character_
    }
    if (is.na(id)) {
      col <- .subset2(value, j)
      prof <- if (ok) {
        tryCatch(
          .pl_profile_column(col, s$opts),
          error = function(e) {
            # Nothing is known of the values, but the missing ones can usually
            # still be counted.
            list(type = class(col)[[1L]], kind = "other",
                 n_na = tryCatch(as.integer(.column_na_count(col)),
                                 error = function(e) NA_integer_))
          }
        )
      } else {
        # Not read. Its type is known from what kind of vector it is.
        # The class is read only if it is in memory too.
        .pl_unexamined(look$why[[j]],
                       type = if (.pl_class_in_memory(col)) {
                         tryCatch(class(col)[[1L]], error = function(e) typeof(col))
                       } else {
                         typeof(col)
                       },
                       form = look$form[[j]])
      }
      s$col_seq <- s$col_seq + 1L
      id <- paste0("c", s$col_seq)
      assign(id, prof, envir = s$colprof)
      if (!is.na(was) && !.pl_is_unexamined(prof)) assign(was, id, envir = s$late)
    }
    cols[[j]] <- id
    p <- s$colprof[[id]]
    if (.pl_is_unexamined(p)) {
      left <- c(left, j)
    } else {
      k <- p$n_na
      if (!is.null(k) && !is.na(k)) n_na <- n_na + k
    }
  }

  groups <- .pl_groups(value)
  list(
    cols = cols,
    # The missing cells of the table are the sum over its columns only when
    # every column was counted.
    n_na = if (length(left)) .pl_unexamined(.pl_why_cols(.pl_col_called(fp, left))) else n_na,
    groups = if (length(groups)) groups else NULL,
    tbl_class = class(value)[[1L]]
  )
}

# What the columns at places `at` of a table are called, or their places
# where they have no name.
.pl_col_called <- function(fp, at) {
  nms <- names(fp$col_addr) %||% character(length(fp$col_addr))
  nameless <- is.na(nms) | !nzchar(nms)
  nms[nameless] <- paste("column", which(nameless))
  nms[at]
}

# Text the audit can match, cut and write out. A string that is not valid in
# its encoding (a file in Latin-1 read as UTF-8, say) makes most of R's string
# functions fail or warn. One such column name, message or line of code would
# cost the run every finding, and its report. So the bytes that are no
# character are spelled out, the way R writes them in its own messages:
# `caf<e9>`. Text that is valid is returned as it is.
#
# This is for text that is shown or matched against a pattern. What the audit
# has to find again in the data is kept as the data has it: the name of a
# column is recorded as it is, and written out like this only where it is put
# into a finding, a line or the report.
.pl_valid_text <- function(x) {
  if (!is.character(x) || !length(x)) return(x)
  enc <- Encoding(x)
  # Text marked as bytes is refused by the same functions.
  bad <- !validEnc(x) | enc == "bytes"
  if (!any(bad)) return(x)
  # Each string is read as what it says it is: UTF-8, or the session's own.
  utf8 <- bad & enc == "UTF-8"
  rest <- bad & !utf8
  if (any(utf8)) x[utf8] <- iconv(x[utf8], "UTF-8", "UTF-8", sub = "byte")
  if (any(rest)) x[rest] <- iconv(x[rest], "", "UTF-8", sub = "byte")
  x
}

.pl_trunc <- function(x, n = 60L) {
  x <- .pl_valid_text(as.character(x))
  long <- !is.na(x) & nchar(x) > n
  x[long] <- paste0(substr(x[long], 1L, n - 1L), "\u2026")
  x
}

# Text that analysts and export tools write where a value is missing.
.pl_na_words <- c("na", "n/a", "#n/a", "n.a.", "nan", "null", "nil", "none",
                  "missing", "unknown", "undefined", "?", "-", "--", ".")

.pl_date_pattern <- paste0(
  "^(\\d{4}[-/.]\\d{1,2}[-/.]\\d{1,2}|\\d{1,2}[-/.]\\d{1,2}[-/.]\\d{2,4})",
  "([ T]\\d{1,2}:\\d{2}(:\\d{2})?.*)?$"
)

# Normal form used to spot values that differ only by case or spacing.
.pl_normalize <- function(x) {
  tolower(trimws(gsub("[[:space:]]+", " ", as.character(x))))
}

# A value of this many bytes or more is read the long way. A pattern that has
# to step back over some ten million characters makes R warn that it gave up,
# and which values make a pattern do that is not the same for the patterns
# used here as for trimws(). Below this, neither has that far to step back.
.pl_long_text <- 1e6

# `.pl_normalize(x) %in% .pl_na_words`, without putting every value into its
# normal form. Most values need none: text that is printable ASCII from end to
# end and neither starts nor ends with a space has no white space to take off
# its ends, in any locale, and any space inside it rules it out, since no such
# word has one. Its normal form is then its lower case, and only a value as
# short as the longest of the words can be one of them. Everything else, down
# to a tab or an accent, goes the long way.
.pl_na_word <- function(x) {
  out <- logical(length(x))
  easy <- grepl("^(?! )[\\x20-\\x7e]+(?<! )\\z", x, perl = TRUE, useBytes = TRUE)
  short <- easy & nchar(x, type = "bytes") <= max(nchar(.pl_na_words))
  if (any(short)) out[short] <- tolower(x[short]) %in% .pl_na_words
  if (!all(easy)) out[!easy] <- .pl_normalize(x[!easy]) %in% .pl_na_words
  out
}

.pl_profile_column <- function(x, opts) {
  n <- NROW(x)
  p <- list(type = class(x)[[1L]], kind = "other", n_na = 0L)

  if (is.data.frame(x) || is.matrix(x) ||
      (is.list(x) && !inherits(x, "POSIXlt"))) {
    p$kind <- "nested"
    p$n_na <- .column_na_count(x)
    return(p)
  }
  if (inherits(x, "POSIXlt")) x <- as.POSIXct(x)

  miss <- is.na(x)
  n_na <- sum(miss)
  p$n_na <- n_na
  if (n == 0L || n_na == n) return(p)

  values <- isTRUE(opts$values)
  sampled <- n > opts$sample_above
  scale <- 1
  if (sampled) {
    idx <- unique(round(seq(1, n, length.out = opts$sample_size)))
    xs <- x[idx]
    xs <- xs[!miss[idx]]
    p$approx <- TRUE
    # A count taken in the sample stands for this many times as many rows.
    if (length(xs)) scale <- (n - n_na) / length(xs)
  } else {
    xs <- if (n_na) x[!miss] else x
  }
  # Rows in the column, from rows counted in the sample: an estimate.
  est <- function(k) if (sampled) round(k * scale) else k

  if (is.numeric(x) && !is.factor(x)) {
    p$kind <- "num"
    v <- if (n_na) x[!miss] else x
    v <- as.numeric(v)
    rng <- range(v)
    if (values) {
      p$min <- rng[[1L]]
      p$max <- rng[[2L]]
      p$mean <- mean(v)
      p$sum <- p$mean * length(v)
    }
    # What the smallest and largest value rule out is not counted: a column
    # of prices has no zero to find, and none that is negative or infinite.
    # Only for a vector without a class. Of one with a class nothing is known
    # but what its methods say, so it is asked everything, as before.
    bare <- !is.object(x)
    # No zero outside the range, nothing negative above zero, nothing
    # infinite between two finite ends.
    no_zero <- bare && (isTRUE(rng[[1L]] > 0) || isTRUE(rng[[2L]] < 0))
    no_neg <- bare && isTRUE(rng[[1L]] >= 0)
    finite <- bare && is.finite(rng[[1L]]) && is.finite(rng[[2L]])
    p$n_zero <- if (no_zero) 0L else sum(v == 0)
    p$n_neg <- if (no_neg) 0L else sum(v < 0)
    p$n_inf <- if (finite) 0L else sum(is.infinite(v))
    # NaN counts as missing above; kept apart because it has a different
    # cause (0/0, Inf - Inf) from a value that was never recorded. With
    # nothing missing there is none.
    p$n_nan <- if (!is.double(x) || (bare && n_na == 0L)) 0L else sum(is.nan(x))
    xs <- as.numeric(xs)
    fin <- if (finite) xs else xs[is.finite(xs)]
    if (length(fin)) {
      qs <- stats::quantile(fin, c(0.25, 0.5, 0.75), names = FALSE)
      if (values) {
        p$q25 <- qs[[1L]]
        p$median <- qs[[2L]]
        p$q75 <- qs[[3L]]
      }
      p$whole <- (bare && is.integer(x)) || all(fin == floor(fin))
      # Whole numbers this large are identifiers that a double cannot hold.
      p$inexact <- is.double(x) && p$whole && max(abs(fin)) > 2^53
      # What the rules need to know about the values is settled here, where
      # the values are, so that it is known even when they are not recorded: a
      # largest value written only with nines and far above the rest, values
      # that are otherwise not negative, a smallest one that is a usual code
      # for "missing".
      top <- rng[[2L]]
      p$nines <- is.finite(top) && top >= 99 &&
        grepl("^9+$", format(top, scientific = FALSE)) &&
        top > 3 * max(abs(qs[[3L]]), 1)
      p$mostly_positive <- qs[[1L]] >= 0
      p$code_min <- rng[[1L]] %in% c(-1, -9, -99, -999, -9999, -99999)
    }
    p$n_distinct <- dplyr::n_distinct(xs)
    if (!sampled) p$unique <- n_na == 0L && p$n_distinct == n
    return(p)
  }

  if (is.character(x) || is.factor(x)) {
    p$kind <- "chr"
    if (is.factor(xs)) {
      counts <- tabulate(xs, nbins = nlevels(xs))
      vals <- levels(xs)
      vals <- vals[counts > 0L]
      counts <- counts[counts > 0L]
    } else {
      vals <- unique(xs)
      counts <- tabulate(match(xs, vals), nbins = length(vals))
    }
    p$n_distinct <- length(vals)
    if (!sampled) p$unique <- n_na == 0L && p$n_distinct == n
    # From here on `counts` are rows of the column: exact, or estimated from
    # the rows of the sample.
    counts <- est(counts)
    # A factor can have a missing value among its levels. It is a value like
    # the others and is counted with them, but a comparison with it has no
    # answer: it is not an empty string, and no more in the way of a number
    # than an empty string is.
    absent <- is.na(vals)
    empty <- !absent & vals == ""
    p$n_empty <- sum(counts[empty])
    # R warns here about text that is not valid in its encoding, and what
    # follows fails on it or goes its own way. The shorter routes below are
    # for text R reads without a word, in a vector without a class, and of
    # no great length (see `.pl_long_text`).
    plain <- !is.object(vals) && !any(Encoding(vals) == "bytes") &&
      all(nchar(vals, type = "bytes", keepNA = FALSE) < .pl_long_text)
    padded <- withCallingHandlers(
      grepl("^[[:space:]]|[[:space:]]$", vals, perl = TRUE),
      warning = function(w) plain <<- FALSE
    )
    p$n_padded <- sum(counts[padded])

    # Nothing but the characters trimws() takes off.
    blank <- !empty & if (plain) {
      grepl("^[ \t\r\n]+$", vals, perl = TRUE)
    } else {
      !nzchar(trimws(vals))
    }
    p$n_blank <- sum(counts[blank])

    # Numbers stored as text, usually because of a stray "N/A" or "-".
    num <- suppressWarnings(as.numeric(vals))
    is_num <- !is.na(num) | empty | absent
    # A share of the rows that hold a value. With none among the rows that
    # were read, nothing was found, as for every count above.
    total <- sum(counts)
    share <- function(found) if (total > 0) sum(counts[found]) / total else 0
    p$num_share <- share(is_num)

    # Words that stand in for a missing value without being one.
    # With few enough values their normal form is needed below in any case.
    stand_in <- if (plain && length(vals) > opts$max_variants) {
      .pl_na_word(vals)
    } else {
      .pl_normalize(vals) %in% .pl_na_words
    }
    if (any(stand_in)) {
      p$n_na_like <- sum(counts[stand_in])
      if (isTRUE(opts$values)) {
        i <- which(stand_in)
        i <- utils::head(i[order(-counts[i])], 4L)
        p$na_like <- list(values = .pl_trunc(vals[i], 20L), counts = counts[i])
      }
    }
    looks_date <- grepl(.pl_date_pattern, vals, perl = TRUE)
    p$date_share <- share(looks_date)
    if (isTRUE(opts$values) && length(vals) <= opts$max_levels) {
      p$levels <- .pl_trunc(vals)
    }

    if (length(vals) <= opts$max_variants) {
      norm <- .pl_normalize(vals)
      keep <- nzchar(norm)
      groups <- split(seq_along(vals)[keep], norm[keep])
      groups <- groups[lengths(groups) > 1L]
      p$n_variant_groups <- length(groups)
      if (length(groups) && isTRUE(opts$values)) {
        size <- vapply(groups, function(i) sum(counts[i]), numeric(1L))
        groups <- groups[order(-size)]
        p$variants <- lapply(utils::head(groups, 3L), function(i) {
          i <- i[order(-counts[i])]
          i <- utils::head(i, 4L)
          list(values = .pl_trunc(vals[i], 40L), counts = counts[i])
        })
        names(p$variants) <- NULL
      }
    }
    if (isTRUE(opts$values)) {
      ord <- utils::head(order(-counts), opts$top_n)
      p$top <- list(values = .pl_trunc(vals[ord]), counts = counts[ord])
      if (p$num_share >= 0.9 && p$num_share < 1) {
        bad <- order(-counts * !is_num)
        bad <- bad[!is_num[bad]]
        p$not_numeric <- .pl_trunc(utils::head(vals[bad], 4L), 30L)
      }
    }
    return(p)
  }

  if (is.logical(x)) {
    p$kind <- "lgl"
    p$n_true <- sum(x, na.rm = TRUE)
    p$n_distinct <- length(unique(xs))
    return(p)
  }

  if (inherits(x, c("Date", "POSIXct"))) {
    p$kind <- "date"
    v <- if (n_na) x[!miss] else x
    rng <- range(v)
    fmt <- if (inherits(x, "Date")) "%Y-%m-%d" else "%Y-%m-%d %H:%M:%S"
    if (values) {
      p$min <- format(rng[[1L]], fmt)
      p$max <- format(rng[[2L]], fmt)
    }
    now <- if (inherits(x, "Date")) Sys.Date() else Sys.time()
    old <- if (inherits(x, "Date")) as.Date("1900-01-01") else
      as.POSIXct("1900-01-01", tz = "UTC")
    p$n_future <- sum(v > now)
    p$n_ancient <- sum(v < old)
    p$n_distinct <- dplyr::n_distinct(xs)
    if (!sampled) p$unique <- n_na == 0L && p$n_distinct == n
    return(p)
  }

  p
}

# TRUE when column `i` of table `a` and column `j` of table `b` are the very
# same vector: the same place in memory, and the same guard.
.pl_same_vector <- function(a, i, b, j) {
  at_a <- a$col_addr[[i]]
  at_b <- b$col_addr[[j]]
  !is.null(at_a) && !is.null(at_b) && identical(unname(at_a), unname(at_b)) &&
    identical(a$col_guard[[i]], b$col_guard[[j]])
}

# What changed between a step's primary input and its output, from profiles
# alone. Value-level detail (how many cells changed) is added by the operation
# diagnostics, which still have the data.
.pl_changes <- function(s, parent, node) {
  if (is.null(parent)) return(NULL)
  a_names <- parent$col_names
  b_names <- node$col_names
  added   <- setdiff(b_names, a_names)
  removed <- setdiff(a_names, b_names)

  # A column that vanished and one that appeared holding the same vector.
  renamed <- list()
  if (length(added) && length(removed) && identical(parent$nrow, node$nrow)) {
    held <- .pl_vector_key(parent)[match(removed, a_names)]
    holds <- .pl_vector_key(node)
    for (to in added) {
      from <- removed[match(holds[[match(to, b_names)]], held)]
      if (length(from) && !is.na(from[[1L]])) {
        renamed[[length(renamed) + 1L]] <- list(from = from[[1L]], to = to)
      }
    }
    if (length(renamed)) {
      added <- setdiff(added, vapply(renamed, `[[`, character(1L), "to"))
      removed <- setdiff(removed, vapply(renamed, `[[`, character(1L), "from"))
    }
  }

  # A column without a name is not known again by it.
  common <- setdiff(intersect(a_names, b_names), NA)
  ia <- match(common, a_names)
  ib <- match(common, b_names)
  types <- list()
  nas <- list()
  nas_left <- character()
  modified <- character()
  for (k in seq_along(common)) {
    pa <- s$colprof[[parent$cols[[ia[[k]]]]]]
    pb <- s$colprof[[node$cols[[ib[[k]]]]]]
    # The type of a column is known whether or not it was read.
    if (!identical(pa$type, pb$type)) {
      types[[length(types) + 1L]] <- list(column = common[[k]], from = pa$type,
                                          to = pb$type)
    }
    # A count that was not taken on one side is set against nothing.
    counted <- !.pl_is_unexamined(pa) && !.pl_is_unexamined(pb)
    if (counted && !identical(pa$n_na, pb$n_na)) {
      nas[[length(nas) + 1L]] <- list(column = common[[k]], from = pa$n_na,
                                      to = pb$n_na)
    }
    # Another profile is another vector, but for a column that was examined
    # only once it had come into memory: that is the vector the input held,
    # known by where it lives and by its guard, without reading it.
    if (!identical(parent$cols[[ia[[k]]]], node$cols[[ib[[k]]]]) &&
        !.pl_same_vector(parent, ia[[k]], node, ib[[k]])) {
      modified <- c(modified, common[[k]])
      # Another vector, and no count on one side: whether the step added
      # missing values to the column was not looked at. Where none are missing
      # after it, it added none.
      none <- !.pl_is_unexamined(pb) && identical(pb$n_na, 0L)
      if (!counted && !none) nas_left <- c(nas_left, common[[k]])
    }
  }

  list(
    rows = c(parent$nrow, node$nrow),
    cols = c(parent$ncol, node$ncol),
    n_na = if (.pl_is_unexamined(parent$n_na) || .pl_is_unexamined(node$n_na)) {
      NULL
    } else {
      c(parent$n_na, node$n_na)
    },
    added = added,
    removed = removed,
    renamed = renamed,
    types = types,
    nas = nas,
    nas_left = nas_left,
    # Only meaningful when rows line up; a filter replaces every vector.
    modified = if (identical(parent$nrow, node$nrow)) modified else NULL
  )
}
