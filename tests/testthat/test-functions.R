# Function-layer tests.

test_that("YEAR, MONTH, DAY, QTR, WEEKDAY: 1582, 1960, year 4000 (no 29 February), 19950, missing values", {
  y <- c(1582, 1582, 1959, 1960, 3999, 4000, 19950, 20000)
  m <- c(10, 10, 12, 1, 12, 2, 6, 12)
  dd <- c(14, 15, 31, 1, 31, 28, 30, 31)
  d <- lenient(sas_fn_mdy(m, dd, y))
  expect_identical(lenient(sas_fn_year(d)), y)
  expect_identical(lenient(sas_fn_month(d)), m)
  expect_identical(lenient(sas_fn_day(d)), dd)
  expect_identical(lenient(sas_fn_qtr(d)), c(4, 4, 4, 1, 4, 1, 2, 4))
  expect_identical(lenient(sas_fn_weekday(c(0, -1, -0.5, 6, 0.9))), c(6, 5, 5, 5, 6))
  feb28 <- lenient(sas_fn_mdy(2, 28, 4000))
  expect_identical(lenient(sas_fn_mdy(3, 1, 4000)) - feb28, 1)
  expect_identical(lenient(c(sas_fn_month(feb28 + 1), sas_fn_day(feb28 + 1))), c(3, 1))
  miss <- c(NA, sas_na(".A"), sas_na("._"))
  for (f in list(sas_fn_year, sas_fn_month, sas_fn_day, sas_fn_qtr, sas_fn_weekday)) {
    expect_identical(lenient(f(miss)), rep(NA_real_, 3))
  }
})


test_that("ROUND: fuzz and large magnitudes", {
  expect_equal(sas_fn_round(c(0.285, 8.675, 1.005), 0.01), c(0.29, 8.68, 1.01))
  expect_identical(sas_fn_round(1e300, 1e-300), 1e300)
})

test_that("$QUOTE. of a value wider than the width", {
  expect_equal(
    sas_fmt_apply(
      strrep("x", 10),
      list(name = "quote", w = 6L, d = NA_integer_, char = TRUE)
    ),
    "\"xxxx\""
  )
})
