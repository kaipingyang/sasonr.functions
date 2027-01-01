test_that("sas_fn_lag(.when =) lags over the rows where the call runs", {
  expect_identical(
    sas_fn_lag(c(1, 2, 3, 4, 5), 1L, .when = c(TRUE, FALSE, TRUE, FALSE, TRUE))[c(1, 3, 5)],
    c(NA, 1, 3)
  )
  expect_identical(sas_fn_dif(c(1, 2, 4), 1L, .when = c(TRUE, TRUE, TRUE)), c(NA, 1, 2))
  expect_identical(sas_fn_lag(5, 1L, .when = c(TRUE, TRUE)), c(NA, 5))
  expect_identical(sas_fn_lag(c("a", "b"), 1L, 2L, .when = c(FALSE, TRUE)), c("a", "  "))
  expect_identical(sas_fn_dif(c(1, 4, 9), .when = c(TRUE, FALSE, TRUE)), c(NA, 4, 8))
})

test_that("sas_retain() carries the last assignment forward", {
  x <- c(3, -1, 5, -2)
  expect_identical(sas_retain(x, .when = x > 0), c(3, 3, 5, 5))
  expect_identical(sas_retain(x, .when = x > 4), c(NA, NA, 5, 5))
  expect_identical(
    sas_retain(list(1, 2), .when = list(c(TRUE, FALSE, TRUE), c(FALSE, FALSE, TRUE))),
    c(1, 1, 2)
  )
  expect_identical(sas_retain("b", .when = c(FALSE, TRUE), .init = "a"), c("a", "b"))
  expect_error(sas_retain(list(1, 2), .when = list(TRUE)), class = "sasonr_error")
})
