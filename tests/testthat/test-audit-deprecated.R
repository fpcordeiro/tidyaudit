# One warning per session covers the whole audit trail. setup.R has let it
# happen, so each test makes it due again and leaves it given.
make_due <- function() rlang::reset_warning_verbosity("tidyaudit_audit_trail")

# How often `code` says that the audit trail is deprecated.
heard <- function(code) {
  n <- 0L
  withCallingHandlers(code, deprecatedWarning = function(w) {
    n <<- n + 1L
    invokeRestart("muffleWarning")
  })
  n
}

orders <- data.frame(id = 1:4, amount = c(100, 200, 300, 400))
customers <- data.frame(id = c(2, 3, 5), name = c("A", "B", "C"))

test_that("each function of the audit trail warns and names audit_pipeline()", {
  trail <- audit_trail("orders")
  audit_tap(orders, trail, "raw")
  audit_tap(orders, trail, "again")
  file <- tempfile(fileext = ".rds")
  on.exit(unlink(file))

  calls <- alist(
    audit_trail = audit_trail(),
    audit_tap = audit_tap(orders, trail),
    left_join_tap = left_join_tap(orders, customers, by = "id"),
    right_join_tap = right_join_tap(orders, customers, by = "id"),
    inner_join_tap = inner_join_tap(orders, customers, by = "id", .trail = trail),
    full_join_tap = full_join_tap(orders, customers, by = "id", .trail = trail),
    anti_join_tap = anti_join_tap(orders, customers, by = "id"),
    semi_join_tap = semi_join_tap(orders, customers, by = "id"),
    filter_tap = filter_tap(orders, amount > 150),
    filter_out_tap = filter_out_tap(orders, amount > 150),
    tab_tap = tab_tap(customers, name, .trail = trail),
    audit_diff = audit_diff(trail, "raw", "again"),
    audit_report = capture.output(audit_report(trail), type = "message"),
    trail_to_list = trail_to_list(trail),
    trail_to_df = trail_to_df(trail),
    write_trail = write_trail(trail, file),
    read_trail = read_trail(file)
  )
  taps <- grep("_tap$", getNamespaceExports("tidyaudit"), value = TRUE)
  expect_setequal(taps, grep("_tap$", names(calls), value = TRUE))

  for (name in names(calls)) {
    make_due()
    expect_warning(eval(calls[[name]]), "`audit_pipeline()`", fixed = TRUE,
                   class = "deprecatedWarning", label = name)
  }
})

test_that("the warning comes once per session for all of them", {
  make_due()
  n <- heard({
    trail <- audit_trail("orders")
    orders |>
      audit_tap(trail, "raw") |>
      left_join_tap(customers, by = "id", .trail = trail) |>
      filter_tap(amount > 150, .trail = trail, .quiet = TRUE) |>
      tab_tap(name, .trail = trail)
    audit_diff(trail, 1, 2)
    trail_to_df(trail)
  })
  expect_identical(n, 1L)
  expect_length(trail$snapshots, 4L)
  expect_identical(heard(audit_trail()), 0L)
})

test_that("audit_export() warns for an audit trail, not for a pipeline audit", {
  skip_if_not_installed("jsonlite")
  html <- tempfile(fileext = ".html")
  on.exit(unlink(html))

  audit <- pl_run("large <- dplyr::filter(data.frame(x = 1:3), x > 1)")
  make_due()
  expect_identical(heard(audit_export(audit, html)), 0L)
  expect_error(audit_export(orders, html), "pipeline_audit")
  # It is still due here.
  expect_identical(heard(trail <- audit_trail("orders")), 1L)

  make_due()
  expect_identical(heard(audit_export(trail, html)), 1L)
})

test_that("the functions that stay do not warn", {
  make_due()
  on.exit(heard(audit_trail()))
  expect_identical(heard({
    filter_keep(orders, amount > 150, .quiet = TRUE)
    filter_drop(orders, amount > 150, .quiet = TRUE)
    validate_join(orders, customers, by = "id")
    tab(customers, name)
  }), 0L)
})
