# Function-layer tests.

test_that("ORDINAL orders missing values first, row by row", {
  a <- c(3, sas_na(".A"), 2, -0)
  b <- c(sas_na("._"), 1, NA, 0)
  d <- c(1, NA, 2, 5)
  r <- sas_fn_ordinal(c(1, 2, 3, 2), a, b, d)
  expect_identical(sas_miss_code(r[1]), 0L)
  expect_identical(sas_miss_code(r[2]), 2L)
  expect_identical(r[3], 2)
  # -0 and 0 are equal: the first in argument order
  expect_identical(1 / r[4], 1 / 0)
  expect_identical(sas_fn_ordinal(1, 5), 5)
})
