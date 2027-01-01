test_that("sas_if_else() keeps a variable only through .else; without it unmatched rows fail", {
  df <- tibble::tibble(x = c(4, 0, NA, 9), y = c(1, 2, 3, 4))
  out <- dplyr::mutate(df, y = sas_if_else(sas_gt(x, 5) ~ 50, sas_gt(x, 1) ~ 10, .else = y))
  expect_identical(out$y, c(10, 2, 3, 50))
  d2 <- tibble::tibble(c = c("a", "b"), x = c(1, 0))
  expect_identical(dplyr::mutate(d2, c = sas_if_else(x ~ "z", .else = c))$c, c("z", "b"))
  g <- dplyr::group_by(tibble::tibble(k = c(1, 1, 2), y = c(1, 2, 3)), k)
  expect_identical(
    dplyr::mutate(g, y = sas_if_else(sas_gt(y, 1) ~ 0, .else = y))$y,
    c(1, 0, 0)
  )
  # no guessing of the variable: rows no branch takes need .else
  expect_error(dplyr::mutate(df, y = sas_if_else(sas_gt(x, 5) ~ 1)), class = "sasonr_error")
  expect_error(sas_if_else(c(TRUE, FALSE) ~ 1), class = "sasonr_error")
  # every row taken: no .else needed
  expect_identical(sas_if_else(c(TRUE, TRUE) ~ 1), c(1, 1))
})

test_that("conditions take SAS truth: missing values of every kind and 0 are false", {
  x <- c(sas_na(".A"), sas_na("._"), NA, 0, -2, 1e-300)
  expect_identical(sas_if_else(x ~ "t", .else = "f"), c("f", "f", "f", "f", "t", "t"))
  expect_identical(sas_select(x ~ "t", .otherwise = "f"), c("f", "f", "f", "f", "t", "t"))
  expect_identical(sas_if_else(c(NA, TRUE) ~ 1, .else = 2), c(2, 1))
})

test_that("sas_select() compares WHEN values with SAS rules", {
  c1 <- c("a", "bb", NA, "ccc", "dddd", "bb  ")
  # padding with blanks; NA is the blank value
  expect_identical(
    sas_select(.x = c1, "a" ~ "A", c("bb   ", "ccc") ~ "BC", " " ~ "BLANK", .otherwise = "OTHER"),
    c("A", "BC", "BLANK", "BC", "OTHER", "BC")
  )
  x <- c(1, 2, NA, sas_na(".A"), 3)
  # a missing value equals only the same kind of missing value
  expect_identical(
    sas_select(
      .x = x,
      c(1, 2) ~ "ONE2",
      NA_real_ ~ "MISS",
      sas_na(".A") ~ "MISSA",
      .otherwise = "OTHER"
    ),
    c("ONE2", "ONE2", "MISS", "MISSA", "OTHER")
  )
  # WHEN values per row (list()), each evaluated on the rows not yet matched
  seen <- new.env()
  f <- function(v) {
    seen$n <- length(v)
    v
  }
  y <- c(1, 5, 2, 9, 3)
  expect_identical(
    sas_select(.x = x, list(y, f(y + 1)) ~ "Y", .otherwise = "N"),
    c("Y", "N", "N", "N", "Y")
  )
  expect_identical(seen$n, 3L)
  # the SELECT expression is evaluated once
  k <- 0
  sel <- function() {
    k <<- k + 1
    c(1, 2)
  }
  expect_identical(sas_select(.x = sel(), 1 ~ "a", 2 ~ "b"), c("a", "b"))
  expect_identical(k, 1)
})

test_that("sas_select() without .otherwise and no match fails as SAS's SELECT error", {
  df <- tibble::tibble(x = c(1, 3, 2))
  err <- tryCatch(
    dplyr::mutate(df, y = sas_select(.x = x, 1 ~ 10, 2 ~ 20)),
    error = function(e) e
  )
  expect_true(rlang::cnd_inherits(err, "sasonr_select_unmatched"))
  expect_match(
    conditionMessage(err$parent),
    "Unsatisfied WHEN clause and no OTHERWISE clause",
    fixed = TRUE
  )
  expect_error(sas_select(c(1, 0) ~ 1), class = "sasonr_select_unmatched")
  # a value form needs a named .x: a bare first argument is not a branch
  expect_error(sas_select(c(1, 2), 1 ~ "a"), class = "sasonr_error")
  # every row matched: no error
  expect_identical(sas_select(.x = c(1, 2), 1 ~ "a", 2 ~ "b"), c("a", "b"))
})

test_that("nested calls run on the rows of the outer branch", {
  df <- tibble::tibble(x = c(1, 5, 9), y = c(0, 0, 0))
  out <- dplyr::mutate(
    df,
    y = sas_if_else(sas_gt(x, 2) ~ sas_if_else(sas_gt(x, 6) ~ x * 10, .else = y), .else = y)
  )
  # each call keeps the variable through .else
  expect_identical(out$y, c(0, 0, 90))
  out <- dplyr::mutate(
    df,
    s = sas_if_else(
      sas_gt(x, 2) ~ sas_select(.x = x, 5 ~ "five", .otherwise = "big"),
      .else = "small"
    )
  )
  expect_identical(out$s, c("small", "five", "big"))
  # every row in the outer branch: the inner call still sees the variable
  out <- dplyr::mutate(df, y = sas_if_else(TRUE ~ sas_if_else(sas_gt(x, 6) ~ 1, .else = y)))
  expect_identical(out$y, c(0, 0, 1))
})

test_that("data frame branches assign several variables", {
  df <- tibble::tibble(x = c(4, 0, NA, 9), a = c(-1, -2, -3, -4))
  out <- dplyr::mutate(
    df,
    sas_if_else(
      sas_gt(x, 5) ~ tibble::tibble(a = x, b = a * 2),
      sas_gt(x, 1) ~ tibble::tibble(b = a),
      .else = tibble::tibble(a = 0, b = 1)
    )
  )
  # a later column reads the earlier one; a variable a branch does not
  # assign keeps its value
  expect_identical(out$a, c(-1, 0, 0, 9))
  expect_identical(out$b, c(-1, 1, 1, 18))
  # .else keeps the variables by name; a new variable is missing on the rows
  # of a branch that does not assign it
  out <- dplyr::mutate(
    df,
    sas_if_else(sas_gt(x, 5) ~ tibble::tibble(a = 1, b = 2), .else = tibble::tibble(a = a))
  )
  expect_identical(out$a, c(-1, -2, -3, 1))
  expect_identical(out$b, c(NA, NA, NA, 2))
  # each branch only on its rows
  seen <- new.env()
  f <- function(v) {
    seen$n <- length(v)
    v
  }
  dplyr::mutate(
    df,
    sas_if_else(sas_gt(x, 5) ~ tibble::tibble(a = f(x)), .else = tibble::tibble(a = a))
  )
  expect_identical(seen$n, 1L)
  # nested
  out <- dplyr::mutate(
    df,
    sas_if_else(
      sas_gt(x, 1) ~ sas_if_else(
        sas_gt(x, 5) ~ tibble::tibble(a = 100),
        .else = tibble::tibble(a = a)
      ),
      .else = tibble::tibble(a = a)
    )
  )
  expect_identical(out$a, c(-1, -2, -3, 100))
  # no row of the inner branch: nothing is assigned
  out <- dplyr::mutate(
    df,
    sas_if_else(
      sas_gt(x, 1) ~ sas_if_else(
        sas_gt(x, 50) ~ tibble::tibble(a = 100),
        .else = tibble::tibble(a = a)
      ),
      .else = tibble::tibble(a = a)
    )
  )
  expect_identical(out, df)
  # SELECT with data frame branches
  out <- dplyr::mutate(
    df,
    sas_select(.x = x, 4 ~ tibble::tibble(a = 40), .otherwise = tibble::tibble(a = 1))
  )
  expect_identical(out$a, c(40, 1, 1, 1))
  # types that do not combine, mixed kinds of branches, no .else
  expect_error(
    dplyr::mutate(
      df,
      sas_if_else(sas_gt(x, 5) ~ tibble::tibble(a = 1), .else = tibble::tibble(a = "z"))
    ),
    class = "sasonr_error"
  )
  expect_error(
    dplyr::mutate(df, sas_if_else(sas_gt(x, 5) ~ tibble::tibble(a = 1), .else = 2)),
    class = "sasonr_error"
  )
  expect_error(
    dplyr::mutate(df, a = sas_if_else(sas_gt(x, 5) ~ tibble::tibble(a = 1))),
    class = "sasonr_error"
  )
})
