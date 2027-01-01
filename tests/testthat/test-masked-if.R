test_that("sas_if_else() evaluates each branch on its own rows only", {
  seen <- new.env()
  f <- function(tag, x, val) {
    seen[[tag]] <- x
    rep(val, length(x))
  }
  c2 <- function(x) {
    seen$c2 <- x
    x == 4L
  }
  df <- tibble::tibble(
    id = 1:5,
    c1 = c(TRUE, FALSE, FALSE, FALSE, TRUE),
    g = c(TRUE, TRUE, FALSE, TRUE, TRUE)
  )
  out <- dplyr::mutate(
    df,
    y = sas_if_else(
      !g ~ NA_real_,
      c1 ~ f("v1", id, 1),
      c2(id) ~ f("v2", id, 2),
      .else = f("d", id, 3)
    )
  )$y
  expect_identical(out, c(1, 3, NA, 2, 1))
  expect_identical(seen$v1, c(1L, 5L))
  expect_identical(seen$c2, c(2L, 4L))
  expect_identical(seen$v2, 4L)
  expect_identical(seen$d, 2L)
  # SAS truth of the conditions: missing and 0 are false
  x <- c(2, NA, 0, -1)
  expect_identical(sas_if_else(x ~ "t", .else = "f"), c("t", "f", "f", "t"))
  # no row takes a value: it is not evaluated; `.else = v` keeps the variable
  expect_identical(
    dplyr::mutate(
      tibble::tibble(v = c("a", "b")),
      v = sas_if_else(FALSE ~ stop("not called"), .else = v)
    )$v,
    c("a", "b")
  )
  # without .else the rows no branch takes are an error
  expect_identical(sas_if_else(c(TRUE, FALSE) ~ 1, .else = NA), c(1, NA))
  expect_error(sas_if_else(c(TRUE, FALSE) ~ 1), class = "sasonr_error")
  expect_identical(sas_if_else(c(TRUE, TRUE) ~ 1), c(1, 1))
  # zero rows: the type of the values
  expect_identical(
    dplyr::mutate(
      tibble::tibble(x = numeric()),
      y = sas_if_else(sas_gt(x, 1) ~ "a", .else = "b")
    )$y,
    character()
  )
  # nested calls subset the rows of the outer branch
  d2 <- tibble::tibble(x = c(1, 5, 9))
  expect_identical(
    dplyr::mutate(
      d2,
      y = sas_if_else(
        sas_gt(x, 2) ~ sas_if_else(sas_gt(x, 6) ~ x * 10, .else = x),
        .else = 0
      )
    )$y,
    c(0, 5, 90)
  )
  # a value of the wrong length or a one-sided formula fails
  expect_error(sas_if_else(c(TRUE, TRUE) ~ c(1, 2, 3)), class = "sasonr_error")
  expect_error(sas_if_else(~1), class = "sasonr_error")
})
