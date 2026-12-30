# Function-layer tests.

fmt <- function(x, text) sas_fmt_apply(x, sas_fmt(text))

test_that("numeric formats follow the SAS width ladder", {
  expect_equal(fmt(3.14159, "8.2"), "    3.14")
  expect_equal(fmt(0.5, "3.2"), ".50")
  # too narrow: integer mantissa + exponent (PUT(123456789, 5.) is 123E6)
  expect_equal(fmt(123456, "4."), "12E4")
  expect_equal(fmt(2.675, "8.2"), "    2.68")
  expect_equal(fmt(-12, "z5."), "-0012")
  expect_equal(fmt(1234567, "comma10."), " 1,234,567")
  expect_equal(fmt(-1234.5, "dollar10.2"), "$-1,234.50")
  expect_equal(fmt(0.1234, "percent8.1"), "  12.3% ")
  expect_equal(fmt(-0.05, "percent8.1"), "(  5.0%)")
  expect_equal(fmt(-1234, "negparen8."), " (1,234)")
  expect_equal(fmt(123.456, "e12."), " 1.23456E+02")
  expect_equal(fmt(0.00001, "pvalue6.4"), "<.0001")
  expect_equal(fmt(NA_real_, "8.2"), "     .  ") # the missing value sits in the units column
})

test_that("date, time and datetime formats", {
  d <- sas_parse_dt_literal("15JAN2024", "date")
  expect_equal(fmt(d, "date9."), "15JAN2024")
  expect_equal(fmt(d, "date7."), "15JAN24")
  expect_equal(fmt(d, "yymmdd10."), "2024-01-15")
  expect_equal(fmt(d, "yymmddn8."), "20240115")
  expect_equal(fmt(d, "yymmdds10."), "2024/01/15")
  expect_equal(fmt(d, "mmddyy10."), "01/15/2024")
  expect_equal(fmt(d, "ddmmyy10."), "15/01/2024")
  expect_equal(fmt(d, "e8601da."), "2024-01-15")
  expect_equal(fmt(d, "monyy7."), "JAN2024")
  expect_equal(trimws(fmt(d, "worddate.")), "January 15, 2024")
  expect_equal(trimws(fmt(d, "weekdate.")), "Monday, January 15, 2024")
  dt <- d * 86400 + 37800
  expect_equal(fmt(dt, "datetime20."), "  15JAN2024:10:30:00")
  expect_equal(fmt(dt, "datetime."), "15JAN24:10:30:00")
  expect_equal(fmt(dt, "e8601dt."), "2024-01-15T10:30:00")
  expect_equal(fmt(37845.9, "time12.3"), "10:30:45.900")
  expect_equal(fmt(11700, "tod8."), "03:15:00")
  expect_equal(fmt(11700, "tod4."), "3:15")
  expect_equal(fmt(59400, "hour."), "17")
})

test_that("informats read SAS text", {
  rd <- function(s, text) sas_informat_read(s, sas_fmt(text))$v
  expect_equal(rd("15JAN2024", "date9."), 23390)
  expect_equal(rd("2024-01-15", "yymmdd10."), 23390)
  expect_equal(rd("01/15/2024", "mmddyy10."), 23390)
  expect_equal(rd("15JAN24", "date7."), 23390)
  expect_equal(rd("16JAN26", "date7."), 24122) # YEARCUTOFF window
  expect_equal(rd("2024-01-15T10:30:00", "e8601dt."), 23390 * 86400 + 37800)
  expect_equal(rd("1:30:00 PM", "time11."), 48600)
  expect_equal(rd("$1,234.50", "comma10."), 1234.5)
  expect_equal(rd("(12%)", "percent6."), -0.12)
  expect_equal(rd("12345", "8.2"), 123.45)
  expect_equal(rd("01/15/2024", "anydtdte."), 23390) # month first (DATESTYLE=MDY)
  expect_equal(rd("15JAN2024", "anydtdte."), 23390)
  expect_false(sas_informat_read("12 45", sas_fmt("8."))$ok)
})

test_that("Dw.p rounds to the decimals of the value's magnitude, right-aligned", {
  d <- function(v, w, p = NA_integer_) sasonr.functions:::fmt_d(v, w, p)
  expect_identical(d(0.52705, 8), "  0.5271")
  expect_identical(d(50, 8), " 50.0000")
  expect_identical(d(123.456, 8), "   123.5")
  expect_identical(d(31115.1348, 8), " 31115.1")
  expect_identical(d(123.456, 10), " 123.45600")
  expect_identical(d(1.23456789e3, 10), "      1235")
  expect_identical(d(-5.5, 8), " -5.5000")
  expect_identical(d(0, 8), "       0")
  expect_identical(d(3789990938, 8), "  3.79E9") # E form: BEST8.
  expect_identical(d(1.4791e-7, 10, 4L), " 1.4791E-7")
  expect_error(d(1.5, 8, 5L), class = "sasonr_unsupported") # p outside the table
  expect_error(d(99.99996, 8), class = "sasonr_unsupported") # rounds to the next magnitude
})

test_that("Dw.p over a column shares the fewest decimals of its values", {
  col <- function(v, w, p) trimws(sasonr.functions:::fmt_d_column(v, w, p))
  expect_identical(col(c(31115.1348, 501.375, NA), 8, 6L), c("31115.13", "501.38", "."))
  expect_identical(col(c(1.075, 0, NA), 8, 6L), c("1.075000", "0.000000", "."))
  expect_identical(col(c(0, 0), 8, 6L), c("0", "0"))
  expect_identical(
    col(c(0.000384595, 1.4791e-7, 0.000877), 10, 4L),
    c("0.0003846", "1.4791E-7", "0.0008770")
  )
})
