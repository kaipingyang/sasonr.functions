# Fixed expectations for the date functions that have fast paths. Clean,
# in-range values take the fast paths; boundary, missing and special missing
# values take the general fallback. The expected values are literals.

test_that("INTNX returns fixed values for clean dates", {
  start <- c(0, 3653, -3653, 23453, 100000)
  n <- c(0, 1, 1, -1, 1)
  expect_identical(
    sas_fn_intnx("month", start, n, "s"),
    c(0, 3684, -3622, 23424, 100031)
  )
  expect_identical(
    sas_fn_intnx("month", start, n, "e"),
    c(30, 3711, -3622, 23435, 100045)
  )
  expect_identical(
    sas_fn_intnx("year", start, n, "b"),
    c(0, 4018, -3652, 23011, 100077)
  )
  expect_identical(
    sas_fn_intnx("year", start, n, "e"),
    c(365, 4382, -3288, 23375, 100441)
  )
  expect_identical(
    sas_fn_intnx("day", start, n, "s"),
    c(0, 3654, -3652, 23452, 100001)
  )
})

test_that("INTNX handles boundary and missing dates", {
  start <- c(-138062, 745095, sas_na(".A"), NA_real_)
  expect_identical(
    suppressWarnings(suppressMessages(sas_fn_intnx("month", start, 1, "s"))),
    c(NA_real_, 745126, NA_real_, NA_real_)
  )
  expect_identical(
    suppressWarnings(suppressMessages(sas_fn_intnx("month", start, 1, "b"))),
    c(NA_real_, 745126, NA_real_, NA_real_)
  )
})

test_that("INTCK returns fixed values for clean dates", {
  from <- c(0, 3653, -138061, 23453, 745094)
  to <- c(31, 745094, 0, 23683, 745094)
  expect_identical(sas_fn_intck("month", from, to), c(1, 24359, 4536, 8, 0))
  expect_identical(sas_fn_intck("qtr", from, to), c(0, 8119, 1512, 3, 0))
  expect_identical(sas_fn_intck("year", from, to), c(0, 2029, 378, 0, 0))
  expect_identical(sas_fn_intck("day", from, to), c(31, 741441, 138061, 230, 0))
  # an explicit method takes the general code
  expect_identical(
    sas_fn_intck("month", from, to, "d"),
    c(1, 24359, 4536, 8, 0)
  )
})

test_that("INTCK handles boundary and missing dates", {
  from <- c(-138062, 745095, sas_na(".A"), NA_real_)
  expect_identical(
    suppressWarnings(suppressMessages(sas_fn_intck("month", from, 0, "d"))),
    c(NA_real_, -24480, NA_real_, NA_real_)
  )
})

test_that("MDY returns fixed values for clean dates", {
  expect_identical(
    sas_fn_mdy(
      c(1, 2, 2, 12, 1, 2, 7, 8),
      c(1, 29, 28, 31, 1, 29, 4, 14),
      c(1960, 2024, 1900, 2023, 1582, 2000, 2024, 3999)
    ),
    c(0, 23435, -21856, 23375, -138061, 14669, 23561, 744955)
  )
  expect_identical(sas_fn_mdy(1, 1, c(1960, 2000)), c(0, 14610))
})

test_that("MDY handles year-window, range, day and missing edges", {
  expect_identical(
    sas_fn_mdy(1, 1, c(0, 39, 40, 99)),
    c(14610, 28855, -7305, 14245)
  )
  expect_identical(
    suppressWarnings(suppressMessages(
      sas_fn_mdy(1, 1, c(1581, 4000, 20000, 20001))
    )),
    c(NA_real_, 745095, 6588971, NA_real_)
  )
  expect_identical(
    suppressWarnings(suppressMessages(
      sas_fn_mdy(c(2, 4, 2, 2), c(29, 31, 30, 29), c(2024, 2024, 2024, 1900))
    )),
    c(23435, NA_real_, NA_real_, NA_real_)
  )
  expect_identical(
    suppressWarnings(suppressMessages(
      sas_fn_mdy(2, 29, c(1900, 2000, 2024))
    )),
    c(NA_real_, 14669, 23435)
  )
  expect_identical(
    suppressWarnings(suppressMessages(
      sas_fn_mdy(c(2, 2, 2), c(29, 29, 29), c(sas_na(".A"), NA_real_, 2024))
    )),
    c(NA_real_, NA_real_, 23435)
  )
})

test_that("DATE7., DATE9., YYMMDD10. and MMDDYY10. write fixed values", {
  clean <- c(0, 3653, -138061, 23453, 745094)
  expect_identical(
    sas_fn_put(clean, sas_fmt("date9.")),
    c("01JAN1960", "01JAN1970", "01JAN1582", "18MAR2024", "31DEC3999")
  )
  expect_identical(
    sas_fn_put(clean, sas_fmt("date7.")),
    c("01JAN60", "01JAN70", "01JAN82", "18MAR24", "31DEC99")
  )
  expect_identical(
    sas_fn_put(clean, sas_fmt("yymmdd10.")),
    c("1960-01-01", "1970-01-01", "1582-01-01", "2024-03-18", "3999-12-31")
  )
  expect_identical(
    sas_fn_put(clean, sas_fmt("mmddyy10.")),
    c("01/01/1960", "01/01/1970", "01/01/1582", "03/18/2024", "12/31/3999")
  )

  edge <- c(-138062, 745095, NA_real_, sas_na(".A"))
  expect_identical(
    suppressWarnings(suppressMessages(
      sas_fn_put(edge, sas_fmt("date9."))
    )),
    c("*********", "01JAN4000", "        .", "        A")
  )
  expect_identical(
    suppressWarnings(suppressMessages(
      sas_fn_put(edge, sas_fmt("date7."))
    )),
    c("*******", "01JAN00", "      .", "      A")
  )
  expect_identical(
    suppressWarnings(suppressMessages(
      sas_fn_put(edge, sas_fmt("yymmdd10."))
    )),
    c("**********", "4000-01-01", "         .", "         A")
  )
  expect_identical(
    suppressWarnings(suppressMessages(
      sas_fn_put(edge, sas_fmt("mmddyy10."))
    )),
    c("**********", "01/01/4000", "         .", "         A")
  )
})

test_that("yymmdd-like informats read fixed values", {
  expect_identical(
    sas_fn_input(
      c("2024-03-15", "2000-02-29", "1900-02-28", "1582-01-01", "3999-12-31"),
      sas_fmt("yymmdd10.")
    ),
    c(23450, 14669, -21856, -138061, 745094)
  )
  expect_identical(
    sas_fn_input(
      c("03/15/2024", "02/29/2000", "02/28/1900", "01/01/1582", "12/31/3999"),
      sas_fmt("mmddyy10.")
    ),
    c(23450, 14669, -21856, -138061, 745094)
  )
  expect_identical(
    sas_fn_input(
      c("15/03/2024", "29/02/2000", "28/02/1900", "31/12/3999"),
      sas_fmt("ddmmyy10.")
    ),
    c(23450, 14669, -21856, 745094)
  )
  expect_identical(
    sas_fn_input(c("20240315", "20000229"), sas_fmt("yymmdd8.")),
    c(23450, 14669)
  )
})

test_that("the date reader handles general forms and non-ASCII text", {
  general <- c(
    "2024/03/15",
    "24-03-15",
    "2024-3-15",
    "2024-03-1 ",
    "2024-02-30",
    "2023-02-29",
    "2024\u00e903-15",
    NA_character_,
    "",
    "2024-03-15x",
    "15MAR2024"
  )
  expect_identical(
    suppressWarnings(suppressMessages(
      sasonr.functions:::read_date3_vec(general, "ymd")
    )),
    c(23450, 23450, 23450, NA, NA, NA, 23450, NA, NA, NA, NA)
  )
  expect_identical(
    sasonr.functions:::read_date3_vec(
      c("03/15/2024", "02/29/2000", "02/28/1900"),
      "mdy"
    ),
    c(23450, 14669, -21856)
  )
  expect_identical(
    sasonr.functions:::read_date3_vec(
      c("15/03/2024", "29/02/2000", "28/02/1900"),
      "dmy"
    ),
    c(23450, 14669, -21856)
  )
})
