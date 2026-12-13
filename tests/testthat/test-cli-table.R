# Ignore the console-width-dependent heading, but retain all table padding.
tab_messages <- function(x) {
  old <- options(cli.num_colors = 1L, cli.width = 100L, OutDec = ".")
  on.exit(options(old))
  lines <- capture.output(print(x), type = "message")
  lines[seq.int(grep("^[0-9]+ observations", lines), length(lines))]
}

table_rule <- function(widths, indent = 2L) {
  paste0(strrep(" ", indent), paste(strrep("\u2500", widths), collapse = "  "))
}

test_that("one-way totals and literal missing labels keep their display", {
  d <- data.frame(
    row = factor(c("x", "<NA>", NA, "x"), levels = c("x", "<NA>")),
    weight = c(0.25, 0.75, 0, 5)
  )
  rule <- table_rule(c(6, 4, 7, 6))
  expect_identical(tab_messages(tab(d, row, .wt = weight)), c(
    "4 observations (1 missing \u2014 included as category)", "",
    "  Value   Freq  Percent    Cum.",
    rule,
    "  x       5.25    87.5%   87.5%",
    "  <NA>    0.75    12.5%  100.0%",
    "  <NA>.1  0.00     0.0%  100.0%",
    rule,
    paste0("  Total      6   100.0%", strrep(" ", 8L)),
    "<NA>.1 marks missing values in the rows."
  ))
})

test_that("two-way tables align headers, cells and both margins", {
  d <- data.frame(row = c("x", NA, "y", "x"), group = c("a", "a", "b", NA))
  rule <- table_rule(c(5, 1, 1, 4, 5))
  expect_identical(tab_messages(tab(d, row, group)), c(
    "4 observations (2 missing \u2014 included) | Cell contents: count", "",
    "  row    a  b  <NA>  Total",
    rule,
    "  x      1  0     1      2",
    "  y      0  1     0      1",
    "  <NA>   1  0     0      1",
    rule,
    "  Total  2  1     1      4"
  ))
  wide <- data.frame(row = "a", group = "\u4e2d")
  expect_true("  a      1      1" %in% tab_messages(tab(wide, row, group)))
})

test_that("empty tabulations omit the table and total row", {
  d <- data.frame(row = character(), group = integer())
  for (x in list(tab(d, row), tab(d, row, group))) {
    lines <- tab_messages(x)
    expect_length(lines, 3L)
    expect_match(lines[1L], "^0 observations")
    expect_match(lines[3L], "No values to tabulate.", fixed = TRUE)
  }
})

test_that("console tables preserve missing values and annotations", {
  d <- data.frame(k = c("x", "<NA>", "t\tu", NA), z = NA_integer_,
                  n = c(NA, 100L, 0L, -2L))
  notes <- list(c("     first", "     second"), NULL, NULL, "     last")
  lines <- capture.output(
    .cli_table(d, right_align = c("z", "n"), indent = 4L,
               row_annotations = notes),
    type = "message"
  )
  rule <- table_rule(c(6, 4, 4), indent = 4L)
  expect_identical(lines, c(
    "    k          z     n", rule,
    "    x       <NA>  <NA>",
    "     first", "     second",
    '    "<NA>"  <NA>   100',
    '    "t\\tu"  <NA>     0',
    "    <NA>    <NA>    -2",
    "     last"
  ))

  empty <- capture.output(.cli_table(d[0, ]), type = "message")
  expect_identical(empty, c("  k  z  n", "  \u2500  \u2500  \u2500"))
})

test_that("the footer separator stays between rows and their own annotations", {
  d <- data.frame(k = c("a", "Total"), n = c(1L, 1L))
  notes <- list(c("    item", "    note"), "    sum")
  lines <- capture.output(
    .cli_table(d, right_align = "n", footer = TRUE, row_annotations = notes),
    type = "message"
  )
  rule <- table_rule(c(5, 1))
  expect_identical(lines, c(
    "  k      n", rule, "  a      1", "    item", "    note",
    rule, "  Total  1", "    sum"
  ))
})
