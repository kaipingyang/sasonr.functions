# Function-layer edge values moved from the core: CHAR, COMPRESS, FINDW, informats, date formats.

test_that("CHAR: a position past the end is a blank even when its whole part is not", {
  expect_identical(sas_fn_char("abc", c(2.9, 3.7, 0.5)), c("b", " ", " "))
})

test_that("COMPRESS with T trims the character list too", {
  expect_identical(sas_fn_compress("a b", " ", "t"), "a b")
  expect_identical(sas_fn_compress(c("a b", "c d"), " ", "t"), c("a b", "c d"))
})

test_that("FINDW with E counts the words from the start position", {
  expect_identical(sas_fn_findw("one two three two", "two", " ,", "e", 6), 2)
  expect_identical(sas_fn_findw("a,b two", "two", " ,", "e", -40), 1)
  expect_identical(sas_fn_findw("one two three two", "two", " ,", "e"), 2)
  expect_identical(
    sas_fn_findw("one two three two", "two", " ", "e", c(5, -10, -6, -7, 8)),
    c(1, 1, 0, 1, 2)
  )
  expect_identical(sas_fn_findw("one two three two", "three", " ", "e", -13), 1)
  expect_identical(sas_fn_findw("a b c b", "b", " ", "e", -5), 2)
  # T trims the delimiter list: no delimiters are left
  expect_identical(sas_fn_findw("a b", "b", " ", "it"), 0)
})

test_that("informats of the COMMA family, NLNUM and TRAILSGN", {
  inp <- function(x, f) sas_fn_input(x, f)
  expect_identical(inp("12-", "comma10."), 12)
  expect_identical(inp("12-", "comma10.2"), 0.12)
  expect_identical(inp("2020-02-29", "dollar10."), 20200229)
  expect_identical(inp("(1,234.5", "percent8."), -1234.5)
  expect_identical(inp("12-", "nlnum10."), -12)
  expect_identical(inp("$1,234", "nlnum10."), 1234)
  expect_identical(inp("(1,234.5)", "nlnum10."), -1234.5)
  expect_identical(suppressWarnings(inp("12%", "trailsgn8.")), NA_real_)
})

test_that("time informats: separators, signs and AM/PM", {
  inp <- function(x, f) suppressWarnings(sas_fn_input(x, f))
  expect_identical(inp(c("10:30", "1:5", "12:30PM", "23.59.59"), "e8601tm."), c(37800, NA, NA, NA))
  expect_identical(inp(c("-1:30", "12:30PM", "23.59.59"), "hhmmss8."), c(-5400, NA, NA))
  expect_identical(inp(c("1:02:03.", "23.59.59"), "time8."), c(NA, 86399))
  expect_identical(inp(c("12:30PM", "-1:30", "23.59.59"), "anydtdtm20."), c(45000, -5400, NA))
  expect_identical(inp(c("2020-02-29T10:20:30", "jan2020", "20Q3"), "anydttme20."), c(37230, 0, 0))
  expect_identical(inp("20Q3", "anydtdte20."), 22097)
  expect_identical(trimws(inp("  ab", "$quote9."), "right"), "  ab")
  expect_error(sas_fn_input("7FF0000000000000", "hex16."), class = "sasonr_unsupported")
})

test_that("date formats outside the range of dates and negative datetimes", {
  f <- function(x, fmt) sas_fmt_apply(x, sas_fmt(fmt))
  expect_identical(f(c(-138062, 6999999), "date9."), c("*********", "*********"))
  expect_identical(f(-138061, "date9."), "01JAN1582")
  expect_identical(f(-0.5, "datetime16."), "01JAN60:00:00:00")
  expect_error(f(3e6, "monyy7."), class = "sasonr_unsupported")
})

test_that("ANYDTTME and ANYDTDTM of numbers with commas and other date forms", {
  f <- function(s, fmt) suppressWarnings(sas_fn_input(s, fmt, qq = "??"))
  expect_identical(f(c("1,2,3", "3/15/2", "2020024", "12"), "anydttme20."), c(NA, 0, 0, NA))
  expect_identical(f(c("1,2,3", "2020024", "12"), "anydtdtm20."), c(NA, 1895443200, NA))
})
