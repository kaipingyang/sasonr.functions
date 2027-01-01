test_that("SAS functions ignore missing values", {
  expect_equal(sas_fn_sum(NA_real_, 1), 1)
  expect_true(is.na(sas_fn_sum(NA_real_, NA_real_)))
  expect_equal(sas_fn_min(NA_real_, 3), 3)
  expect_equal(sas_fn_mod(-7, 3), -1)
  expect_equal(sas_fn_round(2.675, 0.01), 2.68)
  expect_equal(sas_fn_round(-2.5), -3)
  expect_equal(sas_fn_cats(" a ", 1, "b "), "a1b")
})

test_that("MOD of one pair of integers takes the scalar path", {
  local_mocked_bindings(
    stats_fma = function(...) stop("vector path"),
    .package = "sasonr.functions"
  )
  expect_identical(sas_fn_mod(10, 3), 1)
  expect_identical(sas_fn_mod(-10, 3), -1)
  expect_identical(sas_fn_mod(10, -3), 1)
  expect_identical(sas_fn_mod(-10, -3), -1)
  expect_identical(sas_fn_mod(-1, 3), -1)
  expect_identical(sas_fn_mod(0, 5), 0)
  # a zero remainder of a positive dividend is +0
  expect_identical(1 / sas_fn_mod(10, -1), Inf)
  # and of a negative one -0
  expect_identical(1 / sas_fn_mod(-9, 3), -Inf)
  expect_identical(1 / sas_fn_mod(-1, 1), -Inf)
  # other arguments take the vector path
  expect_error(sas_fn_mod(5.5, 2), "vector path")
})

test_that("MOD of other arguments gives the same values", {
  expect_identical(sas_fn_mod(5.5, 2), 1.5)
  expect_identical(sas_fn_mod(c(10, -10, 10), c(3, 3, -3)), c(1, -1, 1))
})

test_that("LAG queues only advance when executed", {
  st <- new.env()
  expect_true(is.na(sas_rt_lag(st, "k", 1)))
  expect_equal(sas_rt_lag(st, "k", 3), 1)
  expect_equal(sas_fn_lag(c(1, 2, 3)), c(NA, 1, 2))
})

test_that("BESTw. chooses E notation", {
  expect_equal(
    trimws(sas_fmt_apply(c(1e-7, 12345678901234.5, 1 / 3 * 1e-8, 0.000123, 1 / 3), 12)),
    c("1E-7", "1.2345679E13", "3.3333333E-9", "0.000123", "0.3333333333")
  )
})

test_that("sas_fn_substr<- replaces vector elements and pads or cuts the value", {
  x <- c("abcdef", "abcdef", "abcdef", "abc")
  expect_identical(
    `sas_fn_substr<-`(x, c(2, 5, 8, 1), c(2, 2, 1, 2), value = c("XY", "WXYZ", "Z", "Q")),
    c("aXYdef", "abcdWX", "abcdef", "Q c")
  )
  expect_identical(`sas_fn_substr<-`("abcdef", 5, value = "WXYZ"), "abcdWX")
  # a missing length replaces to the end
  expect_identical(
    `sas_fn_substr<-`("abcdef", 2, NA_real_, value = "XY"),
    "aXY   "
  )
})
