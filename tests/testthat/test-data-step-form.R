test_that("sas_cumsum() is the running total of a sum statement", {
  expect_identical(sas_cumsum(c(1, NA, 2)), c(1, 1, 3))
  expect_identical(sas_cumsum(c(1, 2), init = 10), c(11, 13))
  expect_identical(sas_cumsum(sas_na(".A")), 0)
  expect_identical(sas_cumsum(numeric()), numeric())
  expect_error(sas_cumsum("a"), class = "sasonr_error")
  expect_identical(sas_cumsum(c(NA, 2, NA), init = NA), c(NA, 2, 2))
  # the sum statement per BY group: total + x inside mutate(.by =)
  d <- data.frame(g = c("a", "a", "b"), x = c(1, NA, 5))
  expect_identical(dplyr::mutate(d, t = sas_cumsum(x), .by = g)$t, c(1, 1, 5))
})

test_that("sas_cumsum() resets BY runs and applies the execution mask", {
  # the first row is always a run start
  expect_identical(sas_cumsum(1:3, init = 10, .by = c(FALSE, FALSE, FALSE)), c(11, 13, 16))
  # every run start resets to init
  expect_identical(sas_cumsum(1:3, init = 10, .by = c(TRUE, FALSE, TRUE)), c(11, 13, 13))
  # numeric 0/1 flags are accepted
  expect_identical(sas_cumsum(1:3, .by = c(0, 1, 0)), c(1, 2, 5))
  expect_error(sas_cumsum(1:3, .by = c(TRUE, FALSE)), class = "sasonr_error")
  expect_error(sas_cumsum(1:3, .by = c(TRUE, NA, FALSE)), class = "sasonr_error")
  expect_error(sas_cumsum(1:3, .by = c(0, 2, 0)), class = "sasonr_error")
  # .when runs the sum statement only on the TRUE rows
  expect_identical(sas_cumsum(1:3, .when = c(TRUE, FALSE, TRUE)), c(1, 1, 4))
  expect_identical(sas_cumsum(1:3, init = 10, .when = c(TRUE, FALSE, TRUE)), c(11, 11, 14))
  expect_identical(sas_cumsum(1:3, .when = c(TRUE, NA, TRUE)), c(1, 1, 4))
  expect_identical(sas_cumsum(1:3, .when = TRUE), c(1, 3, 6))
  # a run start resets even on a row where .when is FALSE
  expect_identical(
    sas_cumsum(1:3, .by = c(FALSE, TRUE, FALSE), .when = c(FALSE, FALSE, TRUE)),
    c(0, 0, 3)
  )
  # RETAIN total .; total = sum(total, x);
  expect_identical(
    sas_cumsum(c(NA, NA, 2, NA, NA, 3, NA, NA, NA), init = NA),
    c(NA, NA, 2, 2, 2, 5, 5, 5, 5)
  )
  expect_error(
    sas_cumsum(c(1e308, 1e308), .at = c(7L, 3L)),
    "SAS line 7",
    class = "sasonr_unsupported"
  )
})

test_that("the sum statement adds in row order in double precision", {
  expect_identical(sas_rt_cumsum(c(1e16, 1, -1e16), 0, 3), c(1e16, 1e16, 0))
  tenth <- sas_rt_cumsum(rep(0.1, 10), 0, 10)
  expect_identical(tenth[10], Reduce(`+`, rep(0.1, 10)))
  expect_false(tenth[10] == 1)
  # a missing total stays missing until the first value (SUM(., .) is .)
  expect_identical(sas_rt_cumsum(c(NA, 2, NA), NA_real_, 3), c(NA, 2, 2))
  expect_error(sas_rt_cumsum(c(1e308, 1e308), 0, 2), class = "sasonr_unsupported")
  expect_error(sas_fn_sum(1e308, 1e308), class = "sasonr_unsupported")
})
