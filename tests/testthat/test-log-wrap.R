test_that("log_wrap wraps at explicit line size with indent", {
  lines <- log_wrap("alpha beta gamma delta", indent = 4L, ls = 12L)
  expect_identical(lines, c("alpha beta", "    gamma", "    delta"))
  expect_identical(log_wrap("short one", indent = 2L, ls = 80L), "short one")
})
