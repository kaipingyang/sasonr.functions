test_that("the right operand of AND / OR runs only on the rows the left one does not decide", {
  seen <- NULL
  b <- function(i) {
    seen <<- i
    c(1, 0)
  }
  expect_identical(sas_and(c(0, 1, NA, 1), b), c(0, 1, 0, 0))
  expect_identical(seen, c(2L, 4L))
  expect_identical(sas_or(c(1, 0, 1, NA), b), c(1, 1, 1, 0))
  expect_identical(seen, c(2L, 4L))
  # a decided scalar left operand: the right one is not evaluated
  seen <- NULL
  expect_identical(sas_and(0, b), 0)
  expect_identical(sas_or(5, b), 1)
  expect_null(seen)
  # the values of LAG calls are passed in for every row
  expect_identical(
    sas_and(c(1, 0, 1), function(i, p) p[[1]][i], list(c(0, 7, 3))),
    c(0, 0, 1)
  )
})

test_that("sas_and / sas_or masked form agrees with the plain form on the domain", {
  vals <- c(0, 1, NA, 2, -1, 1e-300, -1e-300)
  for (op in c("and", "or")) {
    for (a in vals) {
      for (b in vals) {
        plain <- if (op == "and") sas_and(a, b) else sas_or(a, b)
        masked <- if (op == "and") {
          sas_and(a, function(i) b)
        } else {
          sas_or(a, function(i) b)
        }
        expect_identical(masked, plain, info = paste(op, a, b))
      }
    }
  }
})
