# Function-layer tests.

test_that("special missing values and negative zero are distinct values", {
  x <- c(NA, sas_na(".A"), sas_na("._"), -0, 0, NA, sas_na(".A"))
  expect_identical(value_group_id(x), c(1L, 2L, 3L, 4L, 5L, 1L, 2L))
  expect_identical(value_group_id(c("a", "a ", "a", NA, NA)), c(1L, 2L, 1L, 3L, 3L))
})
