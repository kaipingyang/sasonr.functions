test_that("has_subnormal() finds a subnormal number among zeros and missing values", {
  tiny <- 2.2250738585072014e-308 / 4
  expect_false(has_subnormal(c(1, 0, NA, -3)))
  expect_false(has_subnormal(c(NA_real_, NA_real_)))
  expect_false(has_subnormal(c(0, 0, -0)))
  expect_true(has_subnormal(c(0, NA, 5, -tiny)))
  expect_true(has_subnormal(c(tiny, 2)))
  # base min() without collapse: all-missing vectors stay quiet, infinities
  # and the smallest normal number are not subnormal
  expect_no_warning(expect_false(has_subnormal(c(NA_real_, NaN, NA_real_))))
  expect_false(has_subnormal(c(Inf, -Inf, NaN)))
  expect_false(has_subnormal(c(2.2250738585072014e-308, -2.2250738585072014e-308)))
  expect_true(has_subnormal(c(NaN, Inf, 5e-324, NA)))
})

test_that("a truth value skips the subnormal scan only for 0/1 operators", {
  tiny <- 2.2250738585072014e-308 / 4
  x <- c(1, tiny)
  # a raw value still fails loud, also inside AND / OR / NOT
  expect_error(sas_true(x), class = "sasonr_unsupported")
  expect_error(sas_and(x, 1), class = "sasonr_unsupported")
  expect_error(sas_or(c(0, 0), x), class = "sasonr_unsupported")
  expect_error(sas_not(x), class = "sasonr_unsupported")
  # the comparison checks its operands: a number below the smallest normal
  # number compares as 0 with any other number, two of them fail loud
  expect_identical(sas_true(sas_gt(x, 0)), c(TRUE, FALSE))
  expect_error(sas_gt(x, tiny), class = "sasonr_unsupported")
  y <- c(1, NA, 3)
  expect_identical(sas_true(sas_gt(y, 2)), c(FALSE, FALSE, TRUE))
  expect_identical(sas_and(sas_gt(y, 0), sas_lt(y, 3)), c(1, 0, 0))
  expect_identical(sas_true(sas_fn_missing(y)), c(FALSE, TRUE, FALSE))
})
