# ---------------------------------------------------------------------------
# Test data
# ---------------------------------------------------------------------------

df <- data.frame(
  id     = 1:10,
  amount = c(100, 200, 300, 400, 500, 600, 700, 800, 900, 1000),
  flag   = rep(c(TRUE, FALSE), 5),
  stringsAsFactors = FALSE
)

# ---------------------------------------------------------------------------
# filter_tap — basic with trail
# ---------------------------------------------------------------------------

test_that("filter_tap produces correct filter result", {
  trail <- audit_trail("ft_basic")
  result <- filter_tap(df, amount > 300, .trail = trail, .label = "big")

  expected <- dplyr::filter(df, amount > 300)
  expect_equal(result, expected)
})

test_that("filter_tap records enriched snapshot in trail", {
  trail <- audit_trail("ft_enriched")
  suppressMessages(
    result <- filter_tap(df, amount > 300, .trail = trail, .label = "big")
  )

  expect_equal(length(trail$snapshots), 1L)
  expect_equal(trail$labels, "big")

  snap <- trail$snapshots[[1]]
  expect_s3_class(snap, "audit_snap")
  expect_equal(snap$type, "filter")
  expect_equal(snap$label, "big")

  diag <- snap$diagnostics
  expect_equal(diag$filter_type, "keep")
  expect_equal(diag$n_dropped, 3L)
  expect_equal(diag$n_total, 10L)
  expect_equal(diag$pct_dropped, 30)
  expect_equal(diag$expr_label, "amount > 300")
})

test_that("filter_tap with stat tracks stat column", {
  trail <- audit_trail("ft_stat")
  suppressMessages(
    result <- filter_tap(df, amount > 500, .trail = trail, .label = "big",
                          .stat = amount)
  )

  diag <- trail$snapshots[[1]]$diagnostics
  expect_equal(diag$stat_col, "amount")
  expect_true(!is.null(diag$stat_dropped))
  expect_true(!is.null(diag$stat_total))
  expect_equal(diag$stat_total, sum(df$amount))
  expect_equal(diag$stat_dropped, sum(df$amount[df$amount <= 500]))
})

# ---------------------------------------------------------------------------
# filter_out_tap — inverse logic
# ---------------------------------------------------------------------------

test_that("filter_out_tap drops matching rows", {
  trail <- audit_trail("fot_basic")
  suppressMessages(
    result <- filter_out_tap(df, flag == FALSE,
                              .trail = trail, .label = "flagged")
  )

  expected <- dplyr::filter_out(df, flag == FALSE)
  expect_equal(result, expected)
})

test_that("filter_out_tap records enriched snapshot", {
  trail <- audit_trail("fot_enriched")
  suppressMessages(
    result <- filter_out_tap(df, amount > 500,
                              .trail = trail, .label = "small_only")
  )

  snap <- trail$snapshots[[1]]
  expect_equal(snap$type, "filter")

  diag <- snap$diagnostics
  expect_equal(diag$filter_type, "drop")
  expect_equal(diag$n_dropped, 5L)  # 600-1000 dropped
  expect_equal(diag$n_total, 10L)
  expect_equal(diag$pct_dropped, 50)
})

test_that("filter_out_tap with stat tracks dropped stat", {
  trail <- audit_trail("fot_stat")
  suppressMessages(
    result <- filter_out_tap(df, amount > 500,
                              .trail = trail, .label = "low",
                              .stat = amount)
  )

  diag <- trail$snapshots[[1]]$diagnostics
  expect_equal(diag$stat_total, sum(df$amount))
  expect_equal(diag$stat_dropped, sum(df$amount[df$amount > 500]))
})

# ---------------------------------------------------------------------------
# NULL trail — plain filter
# ---------------------------------------------------------------------------

test_that("filter_tap without trail performs plain dplyr::filter", {
  result <- filter_tap(df, amount > 300)
  expected <- dplyr::filter(df, amount > 300)
  expect_equal(result, expected)
})

test_that("filter_out_tap without trail performs plain dplyr::filter_out", {
  result <- filter_out_tap(df, amount > 300)
  expected <- dplyr::filter_out(df, amount > 300)
  expect_equal(result, expected)
})

test_that("filter taps keep empty conditions a no-op on every route", {
  d <- data.frame(x = 1:3)
  expect_identical(filter_out_tap(d), d)
  for (tap in list(filter_tap, filter_out_tap)) {
    for (tr in list(NULL, audit_trail())) {
      for (quiet in c(FALSE, TRUE)) {
        for (stat in list(NULL, quote(x))) {
          out <- suppressMessages(tap(
            d, !!!list(), .trail = tr, .quiet = quiet, .stat = !!stat
          ))
          expect_identical(out, d)
        }
      }
      if (!is.null(tr)) {
        expect_length(tr$snapshots, 4L)
        expect_identical(tr$snapshots[[1L]]$diagnostics$n_na_in_filter, 0L)
      }
    }
  }
})

test_that("filter taps forward grouping controls independently of diagnostics", {
  d <- data.frame(g = c("a", "b", "a", "b"), x = 1:4)
  groups <- "g"
  grouped <- dplyr::group_by(d, g)
  for (tap in list(filter_tap, filter_out_tap)) {
    verb <- if (identical(tap, filter_tap)) dplyr::filter else dplyr::filter_out
    expected <- verb(d, x > mean(x), .by = g)
    expect_identical(tap(d, x > mean(x), .by = g), expected)
    for (tr in list(NULL, audit_trail())) {
      expect_identical(
        tap(d, x > mean(x), .by = dplyr::all_of(groups), .trail = tr,
            .quiet = TRUE, .stat = x),
        expected
      )
      expect_identical(
        tap(grouped, g == "a", .preserve = TRUE, .trail = tr, .quiet = TRUE),
        verb(grouped, g == "a", .preserve = TRUE)
      )
      expect_error(
        tap(d, x > 2, .by = g, .preserve = TRUE, .trail = tr, .quiet = TRUE),
        "both"
      )
    }
  }
})

# ---------------------------------------------------------------------------
# NULL trail + diagnostic args → delegates to filter_keep/filter_drop
# ---------------------------------------------------------------------------

test_that("filter_tap without trail + .stat delegates to filter_keep", {
  output <- capture.output(
    result <- filter_tap(df, amount > 300, .stat = amount),
    type = "message"
  )
  expected <- dplyr::filter(df, amount > 300)
  expect_equal(result, expected)
  expect_true(any(grepl("Dropped|filter_keep", output)))
})

test_that("filter_out_tap without trail + .stat delegates to filter_drop", {
  output <- capture.output(
    result <- filter_out_tap(df, amount > 300, .stat = amount),
    type = "message"
  )
  expected <- dplyr::filter_out(df, amount > 300)
  expect_equal(result, expected)
  expect_true(any(grepl("Dropped|filter_drop", output)))
})

# ---------------------------------------------------------------------------
# NULL trail + .label → warns
# ---------------------------------------------------------------------------

test_that("filter_tap without trail + .label warns", {
  expect_warning(
    filter_tap(df, amount > 300, .label = "foo"),
    "ignored"
  )
})

test_that("filter_out_tap without trail + .label warns", {
  expect_warning(
    filter_out_tap(df, amount > 300, .label = "bar"),
    "ignored"
  )
})

# ---------------------------------------------------------------------------
# .warn_threshold
# ---------------------------------------------------------------------------

test_that("filter_tap warns when threshold exceeded", {
  trail <- audit_trail("ft_warn")
  expect_warning(
    suppressMessages(
      filter_tap(df, amount > 200, .trail = trail, .label = "w",
                  .warn_threshold = 0.1)
    ),
    "exceeds threshold"
  )
})

test_that("filter_tap does not warn when threshold not exceeded", {
  trail <- audit_trail("ft_nowarn")
  expect_no_warning(
    suppressMessages(
      filter_tap(df, amount > 900, .trail = trail, .label = "nw",
                  .warn_threshold = 0.95)
    )
  )
})

# ---------------------------------------------------------------------------
# .quiet
# ---------------------------------------------------------------------------

test_that("filter_tap .quiet suppresses diagnostic output", {
  trail <- audit_trail("ft_quiet")
  output <- capture.output(
    result <- filter_tap(df, amount > 300, .trail = trail, .label = "q",
                          .quiet = TRUE),
    type = "message"
  )
  # Only trail-level output should be absent
  expect_false(any(grepl("filter_tap:", output)))
})

# ---------------------------------------------------------------------------
# Label management
# ---------------------------------------------------------------------------

test_that("filter_tap auto-generates labels", {
  trail <- audit_trail("ft_autolbl")
  suppressMessages(
    filter_tap(df, amount > 300, .trail = trail)
  )
  expect_equal(trail$labels, "filter_1")
})

test_that("filter_out_tap auto-generates labels", {
  trail <- audit_trail("fot_autolbl")
  suppressMessages(
    filter_out_tap(df, amount > 300, .trail = trail)
  )
  expect_equal(trail$labels, "filter_out_1")
})

test_that("filter_tap rejects duplicate labels", {
  trail <- audit_trail("ft_dup")
  suppressMessages(
    filter_tap(df, amount > 300, .trail = trail, .label = "f")
  )
  expect_error(
    filter_tap(df, amount > 500, .trail = trail, .label = "f"),
    "already exists"
  )
})

test_that("filter_tap rejects invalid trail", {
  expect_error(
    filter_tap(df, amount > 300, .trail = "not_a_trail"),
    "audit_trail"
  )
})

# ---------------------------------------------------------------------------
# Change detection
# ---------------------------------------------------------------------------

test_that("filter_tap computes changes from previous snapshot", {
  trail <- audit_trail("ft_changes")
  df |> audit_tap(trail, "raw")
  suppressMessages(
    filter_tap(df, amount > 300, .trail = trail, .label = "filtered")
  )

  snap2 <- trail$snapshots[[2]]
  expect_true(!is.null(snap2$changes))
  expect_true(snap2$changes$row_delta < 0L)
})

# ---------------------------------------------------------------------------
# Pipeline capture
# ---------------------------------------------------------------------------

test_that("filter_tap captures pipeline", {
  trail <- audit_trail("ft_pipeline")
  suppressMessages(
    result <- df |>
      dplyr::mutate(x = 1) |>
      filter_tap(amount > 300, .trail = trail, .label = "f")
  )

  snap <- trail$snapshots[[1]]
  expect_true(!is.null(snap$pipeline))
  expect_true(length(snap$pipeline) > 0L)
})

# ---------------------------------------------------------------------------
# Mixed pipeline
# ---------------------------------------------------------------------------

test_that("mixed pipeline with audit_tap + join_tap + filter_tap works", {
  customers <- data.frame(id = c(1L, 5L, 7L), name = c("A", "B", "C"))

  trail <- audit_trail("mixed")
  suppressMessages(
    result <- df |>
      audit_tap(trail, "raw") |>
      left_join_tap(customers, by = "id", .trail = trail, .label = "joined") |>
      filter_tap(amount > 300, .trail = trail, .label = "big_only")
  )

  expect_equal(length(trail$snapshots), 3L)
  expect_equal(trail$snapshots[[1]]$type, "tap")
  expect_equal(trail$snapshots[[2]]$type, "join")
  expect_equal(trail$snapshots[[3]]$type, "filter")

  # Print should work
  output <- capture.output(print(trail), type = "message")
  expect_true(any(grepl("left_join", output)))
  expect_true(any(grepl("filter", output)))
})

# ---------------------------------------------------------------------------
# audit_diff across filter snapshots
# ---------------------------------------------------------------------------

test_that("audit_diff works between tap and filter snapshots", {
  trail <- audit_trail("diff_filter")
  df |> audit_tap(trail, "raw")
  suppressMessages(
    filter_tap(df, amount > 500, .trail = trail, .label = "big")
  )

  diff_obj <- audit_diff(trail, "raw", "big")
  expect_s3_class(diff_obj, "audit_diff")
  expect_true(diff_obj$row_delta < 0L)
})

# ---------------------------------------------------------------------------
# Multiple conditions
# ---------------------------------------------------------------------------

test_that("filter_tap handles multiple conditions", {
  trail <- audit_trail("ft_multi")
  suppressMessages(
    result <- filter_tap(df, amount > 300, flag == TRUE,
                          .trail = trail, .label = "multi")
  )

  expected <- dplyr::filter(df, amount > 300, flag == TRUE)
  expect_equal(result, expected)

  diag <- trail$snapshots[[1]]$diagnostics
  expect_true(grepl("&", diag$expr_label))
})

# ---------------------------------------------------------------------------
# n_na_in_filter
# ---------------------------------------------------------------------------

test_that("filter_tap counts NAs in filter condition", {
  df_na <- data.frame(
    id = 1:6,
    val = c(10, NA, 30, NA, 50, 60)
  )
  trail <- audit_trail("ft_na")
  suppressMessages(
    result <- filter_tap(df_na, val > 20, .trail = trail, .label = "naf")
  )

  diag <- trail$snapshots[[1]]$diagnostics
  expect_equal(diag$n_na_in_filter, 2L)
})

test_that("filter taps evaluate predicates once and preserve the RNG stream", {
  d <- data.frame(x = 1:8)
  calls <- 0L
  predicate <- function(x) {
    calls <<- calls + 1L
    stats::runif(length(x)) > 0.5
  }
  for (tap in list(filter_tap, filter_out_tap)) {
    verb <- if (identical(tap, filter_tap)) dplyr::filter else dplyr::filter_out
    set.seed(123)
    expected <- verb(d, predicate(x))
    next_draw <- stats::runif(1)

    calls <- 0L
    set.seed(123)
    result <- tap(d, predicate(x), .trail = audit_trail(), .quiet = TRUE)
    actual_draw <- stats::runif(1)
    expect_identical(result, expected)
    expect_identical(calls, 1L)
    expect_identical(actual_draw, next_draw)
  }
})

test_that("filter taps count combined missing predicates in the original group mask", {
  d <- data.frame(g = c("a", "b", "a", "b", "a"), x = 1:5)
  grouped <- dplyr::group_by(d, g)
  for (tap in list(filter_tap, filter_out_tap)) {
    tr <- audit_trail()
    verb <- if (identical(tap, filter_tap)) dplyr::filter else dplyr::filter_out
    result <- tap(grouped, dplyr::lag(x) > 0, .trail = tr, .quiet = TRUE)
    expect_identical(result, verb(grouped, dplyr::lag(x) > 0))
    expect_identical(tr$snapshots[[1]]$diagnostics$n_na_in_filter, 2L)

    # Only the first missing lag survives the second condition.
    result <- tap(d, dplyr::lag(x) > 0, x != 2, .by = g, .trail = tr, .quiet = TRUE)
    expect_identical(result, verb(d, dplyr::lag(x) > 0, x != 2, .by = g))
    expect_identical(tr$snapshots[[2]]$diagnostics$n_na_in_filter, 1L)
    expect_identical(tr$snapshots[[2]]$diagnostics$expr_label,
                     "dplyr::lag(x) > 0 & x != 2")

    tap(d, NA, .by = g, .trail = tr, .quiet = TRUE)
    tap(d[0, ], NA, .trail = tr, .quiet = TRUE)
    tap(d, NA, x > 2, .trail = tr, .quiet = TRUE)
    expect_identical(tr$snapshots[[3]]$diagnostics$n_na_in_filter, 5L)
    expect_identical(tr$snapshots[[4]]$diagnostics$n_na_in_filter, 0L)
    expect_identical(tr$snapshots[[5]]$diagnostics$n_na_in_filter, 3L)
  }
})

test_that("filter observation preserves injected environments and column selection", {
  d <- data.frame(x = c(1, 2, NA), observe = 1:3)
  threshold <- 99
  condition <- local({
    threshold <- 1
    rlang::quo(.data$x > .env$threshold)
  })
  tr <- audit_trail()
  out <- filter_tap(d, !!condition, .trail = tr, .quiet = TRUE)
  expect_identical(out, dplyr::filter(d, !!condition))
  expect_identical(tr$snapshots[[1]]$diagnostics$n_na_in_filter, 1L)
  expect_error(
    filter_tap(d, x + 1, .trail = tr, .quiet = TRUE),
    "x \\+ 1"
  )

  # No extra columns are exposed, and dplyr expands if_any() as usual.
  out <- filter_tap(
    d, dplyr::if_any(dplyr::everything(), is.na), .trail = tr, .quiet = TRUE
  )
  expect_identical(out, dplyr::filter(d, dplyr::if_any(dplyr::everything(), is.na)))
  expect_identical(tr$snapshots[[2]]$diagnostics$n_na_in_filter, NA_integer_)
})

test_that("a local assignment in a predicate cannot mask the next observer", {
  d <- data.frame(x = c(1, 2, NA))
  trail <- audit_trail()
  result <- filter_tap(d, { observe <- function(...) FALSE; TRUE }, x > 1,
                       .trail = trail, .quiet = TRUE)
  expect_identical(result, dplyr::filter(d, x > 1))
  expect_identical(trail$snapshots[[1]]$diagnostics$n_na_in_filter, 1L)
})

# ---------------------------------------------------------------------------
# Zero-row data
# ---------------------------------------------------------------------------

test_that("filter_tap handles zero-row data", {
  empty <- df[0, ]
  trail <- audit_trail("ft_empty")
  suppressMessages(
    result <- filter_tap(empty, amount > 300, .trail = trail, .label = "e")
  )
  expect_equal(nrow(result), 0L)
  expect_equal(trail$snapshots[[1]]$diagnostics$n_dropped, 0L)
  expect_equal(trail$snapshots[[1]]$diagnostics$pct_dropped, 0)
})

# ---------------------------------------------------------------------------
# Filter that drops all rows
# ---------------------------------------------------------------------------

test_that("filter_tap handles condition that drops all rows", {
  trail <- audit_trail("ft_all")
  suppressMessages(
    result <- filter_tap(df, amount > 99999, .trail = trail, .label = "none")
  )
  expect_equal(nrow(result), 0L)
  expect_equal(trail$snapshots[[1]]$diagnostics$n_dropped, 10L)
  expect_equal(trail$snapshots[[1]]$diagnostics$pct_dropped, 100)
})

# ---------------------------------------------------------------------------
# Grouped tibble
# ---------------------------------------------------------------------------

test_that("filter_tap preserves grouping", {
  grouped <- dplyr::group_by(df, flag)
  trail <- audit_trail("ft_grouped")
  suppressMessages(
    result <- filter_tap(grouped, amount > 300, .trail = trail, .label = "g")
  )
  expect_true(dplyr::is_grouped_df(result))
  expect_equal(dplyr::group_vars(result), "flag")
})

# ---------------------------------------------------------------------------
# Nested pipe chain
# ---------------------------------------------------------------------------

test_that("filter_tap and filter_out_tap work in nested pipes", {
  trail <- audit_trail("ft_nested")
  suppressMessages(
    result <- df |>
      audit_tap(trail, "raw") |>
      filter_tap(amount > 200, .trail = trail, .label = "f1") |>
      filter_out_tap(flag == FALSE, .trail = trail, .label = "f2")
  )

  expect_equal(length(trail$snapshots), 3L)
  expect_equal(trail$labels, c("raw", "f1", "f2"))
  # Correct ordering
  expect_equal(trail$snapshots[[1]]$index, 1L)
  expect_equal(trail$snapshots[[2]]$index, 2L)
  expect_equal(trail$snapshots[[3]]$index, 3L)
})

# ---------------------------------------------------------------------------
# print.audit_trail Type column rendering
# ---------------------------------------------------------------------------

test_that("print.audit_trail renders Type column for filter snapshots", {
  trail <- audit_trail("type_col")
  df |> audit_tap(trail, "raw")
  suppressMessages(
    filter_tap(df, amount > 300, .trail = trail, .label = "f")
  )
  output <- capture.output(print(trail), type = "message")
  # Should show filter info in the Type column
  expect_true(any(grepl("filter.*dropped.*rows", output)))
})

# ---------------------------------------------------------------------------
# .data validation
# ---------------------------------------------------------------------------

test_that("filter_tap rejects non-data.frame input", {
  trail <- audit_trail("bad_data")
  expect_error(
    filter_tap(list(a = 1), a > 1, .trail = trail),
    "data.frame"
  )
})

test_that("filter_out_tap rejects non-data.frame input", {
  trail <- audit_trail("bad_data2")
  expect_error(
    filter_out_tap(42, a > 1, .trail = trail),
    "data.frame"
  )
})

# ---------------------------------------------------------------------------
# Label validation
# ---------------------------------------------------------------------------

test_that("filter_tap rejects NA label", {
  trail <- audit_trail("na_label")
  expect_error(
    filter_tap(df, amount > 300, .trail = trail, .label = NA_character_),
    "single character string"
  )
})

test_that("filter_tap rejects multi-element label", {
  trail <- audit_trail("multi_label")
  expect_error(
    filter_tap(df, amount > 300, .trail = trail, .label = c("a", "b")),
    "single character string"
  )
})

test_that("filter_out_tap rejects NA label", {
  trail <- audit_trail("na_label2")
  expect_error(
    filter_out_tap(df, amount > 300, .trail = trail, .label = NA_character_),
    "single character string"
  )
})

# ---------------------------------------------------------------------------
# filter_out_tap with .warn_threshold
# ---------------------------------------------------------------------------

test_that("filter_out_tap warns when threshold exceeded", {
  trail <- audit_trail("fot_warn")
  expect_warning(
    suppressMessages(
      filter_out_tap(df, amount > 200, .trail = trail, .label = "w",
                      .warn_threshold = 0.1)
    ),
    "exceeds threshold"
  )
})

test_that("filter_out_tap does not warn when threshold not exceeded", {
  trail <- audit_trail("fot_nowarn")
  expect_no_warning(
    suppressMessages(
      filter_out_tap(df, amount > 900, .trail = trail, .label = "nw",
                      .warn_threshold = 0.95)
    )
  )
})

# ---------------------------------------------------------------------------
# filter_out_tap with .quiet
# ---------------------------------------------------------------------------

test_that("filter_out_tap .quiet suppresses diagnostic output", {
  trail <- audit_trail("fot_quiet")
  output <- capture.output(
    result <- filter_out_tap(df, amount > 300, .trail = trail, .label = "q",
                              .quiet = TRUE),
    type = "message"
  )
  expect_false(any(grepl("filter_out_tap:", output)))
})

# ---------------------------------------------------------------------------
# Zero conditions with trail
# ---------------------------------------------------------------------------

test_that("filter_tap with zero conditions and trail records no-op snapshot", {
  trail <- audit_trail("ft_zero")
  df |> audit_tap(trail, "raw")
  suppressMessages(
    result <- filter_tap(df, .trail = trail, .label = "noop")
  )
  expect_equal(result, df)
  expect_equal(length(trail$snapshots), 2L)
  diag <- trail$snapshots[[2]]$diagnostics
  expect_equal(diag$n_dropped, 0L)
  expect_equal(diag$pct_dropped, 0)
})

test_that("filter_out_tap with zero conditions and trail records no-op snapshot", {
  trail <- audit_trail("fot_zero")
  df |> audit_tap(trail, "raw")
  suppressMessages(
    result <- filter_out_tap(df, .trail = trail, .label = "noop")
  )
  expect_equal(result, df)
  expect_equal(length(trail$snapshots), 2L)
  diag <- trail$snapshots[[2]]$diagnostics
  expect_equal(diag$n_dropped, 0L)
})

# ---------------------------------------------------------------------------
# audit_report with mixed snapshot types
# ---------------------------------------------------------------------------

# ---------------------------------------------------------------------------
# .warn_threshold input validation in filter_tap / filter_out_tap (Fix 1)
# ---------------------------------------------------------------------------

test_that("filter_tap rejects NA_real_ .warn_threshold", {
  trail <- audit_trail("wt_na1")
  expect_error(
    filter_tap(df, amount > 300, .trail = trail, .warn_threshold = NA_real_),
    "warn_threshold"
  )
})

test_that("filter_tap rejects length-2 .warn_threshold", {
  trail <- audit_trail("wt_len")
  expect_error(
    filter_tap(df, amount > 300, .trail = trail, .warn_threshold = c(0.1, 0.2)),
    "warn_threshold"
  )
})

test_that("filter_tap rejects character .warn_threshold", {
  trail <- audit_trail("wt_char")
  expect_error(
    filter_tap(df, amount > 300, .trail = trail, .warn_threshold = "0.5"),
    "warn_threshold"
  )
})

test_that("filter_out_tap rejects NA_real_ .warn_threshold", {
  trail <- audit_trail("wt_na2")
  expect_error(
    filter_out_tap(df, amount > 300, .trail = trail, .warn_threshold = NA_real_),
    "warn_threshold"
  )
})

test_that("filter_tap rejects invalid .warn_threshold without trail too", {
  # NULL trail delegation path also validates
  expect_error(
    filter_tap(df, amount > 300, .warn_threshold = NA_real_),
    "warn_threshold"
  )
})

test_that("audit_report works with mixed snapshot types (tap + join + filter)", {
  customers <- data.frame(id = c(1L, 5L, 7L), name = c("A", "B", "C"))

  trail <- audit_trail("report_mixed")
  suppressMessages({
    df |>
      audit_tap(trail, "raw") |>
      left_join_tap(customers, by = "id", .trail = trail, .label = "joined") |>
      filter_tap(amount > 300, .trail = trail, .label = "big")
  })

  expect_equal(length(trail$snapshots), 3L)

  # audit_report should work without error
  output <- capture.output(audit_report(trail), type = "message")
  expect_true(any(grepl("Audit Report", output)))
  expect_true(any(grepl("left_join", output)))
  expect_true(any(grepl("filter", output)))
  expect_true(any(grepl("Detailed Diffs", output)))
})

# ---------------------------------------------------------------------------
# Snapshot controls
# ---------------------------------------------------------------------------

test_that("filter_tap passes snapshot controls through", {
  trail <- audit_trail("filter_controls")
  suppressMessages({
    df |>
      audit_tap(trail, "raw") |>
      filter_tap(amount > 300, .trail = trail, .label = "big",
                 .numeric_summary = FALSE, .cols_exclude = "flag")
  })
  snap <- trail$snapshots[[2]]
  expect_null(snap$numeric_summary)
  expect_false("flag" %in% snap$schema$column)
  # ncol is still full data column count
  expect_equal(snap$ncol, 3L)
})

test_that("filter taps sum input contributions at the selected positions", {
  # Identical input rows have different running totals. The filter and the
  # statistic must both see only the original columns.
  d <- data.frame(cost = c(5, 5, 5), .stat = c(0, 0, 0))
  for (tap in list(filter_tap, filter_out_tap)) {
    tr <- audit_trail()
    keep <- identical(tap, filter_tap)
    verb <- if (keep) dplyr::filter else dplyr::filter_out
    out <- tap(
      d, dplyr::if_any(dplyr::everything(), ~ .x == 2), .trail = tr,
      .stat = rowSums(dplyr::pick(dplyr::everything())), .quiet = TRUE
    )
    expect_identical(out, verb(d, FALSE))
    diag <- tr$snapshots[[1L]]$diagnostics
    expect_equal(diag$stat_total, 15)
    expect_equal(diag$stat_dropped, if (keep) 15 else 0)

    out <- tap(d, dplyr::row_number() == 2, .stat = cumsum(cost),
               .trail = tr, .quiet = TRUE)
    expect_identical(out, verb(d, dplyr::row_number() == 2))
    diag <- tr$snapshots[[2L]]$diagnostics
    expect_equal(diag$stat_total, 30)
    expect_equal(diag$stat_dropped, if (keep) 20 else 10)
  }
})

test_that("stats respect groups, temporary grouping, rowwise data and recycling", {
  d <- data.frame(g = c("b", "a", "b", "a"), cost = c(1, 10, 2, 20))
  tr <- audit_trail()
  condition <- local({
    threshold <- 2
    rlang::quo(.data$cost > .env$threshold)
  })
  stat <- local({
    multiplier <- 2
    rlang::quo(cumsum(.data$cost) * .env$multiplier)
  })
  grouped <- dplyr::group_by(d, g)
  out <- filter_tap(grouped, !!condition, .preserve = TRUE,
                    .stat = !!stat, .trail = tr, .quiet = TRUE)
  expect_identical(out, dplyr::filter(grouped, !!condition, .preserve = TRUE))
  expect_equal(tr$snapshots[[1L]]$diagnostics$stat_total, 88)
  expect_equal(tr$snapshots[[1L]]$diagnostics$stat_dropped, 8)

  out <- filter_out_tap(d, dplyr::lag(cost) > 0, .by = g, .stat = mean(cost),
                        .trail = tr, .quiet = TRUE)
  expect_identical(out, dplyr::filter_out(d, dplyr::lag(cost) > 0, .by = g))
  expect_equal(tr$snapshots[[2L]]$diagnostics$stat_total, 33)
  expect_equal(tr$snapshots[[2L]]$diagnostics$stat_dropped, 16.5)
  expect_equal(tr$snapshots[[2L]]$diagnostics$n_na_in_filter, 2L)

  rows <- dplyr::rowwise(d)
  out <- filter_out_tap(rows, cost > 2, .stat = dplyr::n(), .trail = tr, .quiet = TRUE)
  expect_identical(out, dplyr::filter_out(rows, cost > 2))
  expect_equal(tr$snapshots[[3L]]$diagnostics$stat_total, 4)
  expect_equal(tr$snapshots[[3L]]$diagnostics$stat_dropped, 2)
})

test_that("random predicates run before one statistic evaluation per group", {
  d <- data.frame(g = c("b", "a", "b", "a"), x = 1:4)
  by_calls <- stat_calls <- 0L
  groups <- function() {
    by_calls <<- by_calls + 1L
    "g"
  }
  random_stat <- function(x) {
    stat_calls <<- stat_calls + 1L
    x + stats::runif(1)
  }
  set.seed(988)
  expected <- dplyr::filter(d, stats::runif(dplyr::n()) > 0.5, .by = g)
  values <- dplyr::mutate(d, stat = x + stats::runif(1), .by = g)$stat
  next_draw <- stats::runif(1)

  set.seed(988)
  tr <- audit_trail()
  out <- filter_tap(d, stats::runif(dplyr::n()) > 0.5, .by = groups(),
                    .stat = random_stat(x), .trail = tr, .quiet = TRUE)
  expect_identical(stats::runif(1), next_draw)
  expect_identical(out, expected)
  expect_equal(by_calls, 1L)
  expect_equal(stat_calls, 2L)
  diag <- tr$snapshots[[1L]]$diagnostics
  expect_equal(diag$stat_total, sum(values))
  expect_equal(diag$stat_dropped, sum(values[!d$x %in% expected$x]))
})

test_that("tap stats preserve small amounts and large signed integer sums", {
  tr <- audit_trail()
  d <- data.frame(x = c(1e16, 1, NA_real_))
  out <- filter_tap(d, x > 1, .stat = x, .trail = tr, .quiet = TRUE)
  expect_equal(tr$snapshots[[1L]]$diagnostics$stat_dropped, 1)
  d$x <- c(-2000000000L, 2000000000L, 2000000000L)
  out <- filter_out_tap(d, x > 0, .stat = x, .trail = tr, .quiet = TRUE)
  expect_equal(tr$snapshots[[2L]]$diagnostics$stat_dropped, 4e9)

  out <- filter_tap(d[0, , drop = FALSE], TRUE, .stat = 1, .trail = tr, .quiet = TRUE)
  expect_equal(tr$snapshots[[3L]]$diagnostics$stat_total, 0)
  expect_equal(tr$snapshots[[3L]]$diagnostics$stat_dropped, 0)
  expect_error(filter_tap(d, TRUE, .stat = x > 0, .trail = tr), "numeric vector")
  expect_length(tr$snapshots, 3L)
})

test_that("nested mixed taps record diagnostics and warn before appending", {
  x <- data.frame(id = 1:4, g = c("b", "a", "b", "a"), amount = 1:4)
  y <- data.frame(id = 1:4, amount = 11:14)
  trail <- audit_trail()
  warnings <- character()
  seen <- integer()
  out <- withCallingHandlers(
    x |>
      audit_tap(trail, "raw") |>
      semi_join_tap(y, by = "id", .trail = trail, .stat = amount) |>
      filter_out_tap(
        amount > mean(amount), id > 0, .by = g, .stat = cumsum(amount),
        .trail = trail, .quiet = TRUE, .warn_threshold = 0.25
      ) |>
      filter_tap(id == 1, .trail = trail, .quiet = TRUE, .warn_threshold = 0),
    warning = function(w) {
      warnings <<- c(warnings, cli::ansi_strip(conditionMessage(w)))
      seen <<- c(seen, length(trail$snapshots))
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(out$id, 1L)
  expect_identical(warnings, c(
    "Removed 50.0% of rows exceeds threshold (25.0%).",
    "Dropped 50.0% of rows exceeds threshold (0.0%)."
  ))
  expect_identical(seen, 2:3)
  expect_identical(trail$labels, c("raw", "semi_join_2", "filter_out_3", "filter_4"))
  expect_identical(vapply(trail$snapshots, function(s) s$index, integer(1)), 1:4)
  expect_identical(trail$snapshots[[3L]]$diagnostics, list(
    filter_type = "drop", expr_label = "amount > mean(amount) & id > 0",
    n_dropped = 2L, n_total = 4L, pct_dropped = 50, stat_dropped = 10,
    stat_total = 13, stat_col = "cumsum(amount)", n_na_in_filter = 0L
  ))
})
