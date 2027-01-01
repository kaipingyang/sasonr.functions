test_that("sas_call_sortn() sorts each row in the numeric SAS order", {
  out <- sas_call_sortn(a = c(3, NA, 1), b = c(1, 2, NA), c = c(2, 1, 1))
  expect_identical(names(out), c("a", "b", "c"))
  # missing values sort first
  expect_identical(out$a, c(1, NA, NA))
  expect_identical(out$b, c(2, 1, 1))
  expect_identical(out$c, c(3, 2, 1))
  # special missing, one row across five columns: ._ < . < .A < .Z < numbers
  s <- sas_call_sortn(
    a = 1,
    b = sas_na(".A"),
    c = sas_na("._"),
    d = NA_real_,
    e = sas_na(".Z")
  )
  expect_identical(s$a, sas_na("._"))
  expect_identical(s$b, NA_real_)
  expect_identical(s$c, sas_na(".A"))
  expect_identical(s$d, sas_na(".Z"))
  expect_identical(s$e, 1)
  # unnamed arguments: ..1, ..2
  out2 <- sas_call_sortn(c(2, 1), c(1, 2))
  expect_identical(names(out2), c("..1", "..2"))
  expect_identical(out2$..1, c(1, 1))
})

test_that("sas_call_sortn() keeps +0, -0 and Inf in numeric order", {
  w <- sas_call_sortn(a = c(Inf, 0, -Inf), b = c(1, -0, 0))
  expect_identical(w$a, c(1, 0, -Inf))
  expect_identical(w$b, c(Inf, -0, 0))
})

test_that("sas_call_sortc() sorts each row in the character order", {
  out <- sas_call_sortc(a = c("b", "  x"), b = c("a", "x"), c = c("C", "y"))
  # byte order: "C" < "a" < "b"; "  x" < "x" (leading blanks count)
  expect_identical(out$a, c("C", "  x"))
  expect_identical(out$b, c("a", "x"))
  expect_identical(out$c, c("b", "y"))
  # trailing blanks are ignored; the empty string is the smallest
  out2 <- sas_call_sortc(a = c("b ", "", "a"), b = c("b", "a", ""))
  expect_identical(out2$a, c("b ", "", ""))
  expect_identical(out2$b, c("b", "a", "a"))
})

test_that("sas_call_sortc() fails loud on wide characters", {
  expect_error(sas_call_sortc(a = "\u00e9", b = "a"), class = "sasonr_unsupported")
})

test_that("sas_call_missing() sets columns to missing", {
  out <- sas_call_missing(a = c(1, 2), b = c("x", "y"))
  expect_identical(names(out), c("a", "b"))
  expect_identical(out$a, c(NA_real_, NA_real_))
  expect_identical(out$b, c("", ""))
})

test_that("sas_call_sortn()/sortc()/missing() handle empty and large inputs", {
  z <- sas_call_sortn(a = numeric(), b = numeric())
  expect_identical(nrow(z), 0L)
  expect_identical(names(z), c("a", "b"))
  zc <- sas_call_sortc(a = character(), b = character())
  expect_identical(nrow(zc), 0L)
  zm <- sas_call_missing(a = numeric(), b = character())
  expect_identical(nrow(zm), 0L)
  skip_if_not_perf()
  n <- 1e5
  out <- sas_call_sortn(a = as.numeric(seq_len(n)), b = as.numeric(rev(seq_len(n))))
  expect_identical(nrow(out), n)
  ch <- sas_call_sortc(a = rep(letters, length.out = n), b = rev(rep(letters, length.out = n)))
  expect_identical(nrow(ch), n)
})

test_that("sas_call_sortn() works in dplyr::mutate()", {
  df <- tibble::tibble(a = c(3, 1), b = c(1, 2))
  out <- dplyr::mutate(df, sas_call_sortn(a = a, b = b))
  expect_identical(names(out), c("a", "b"))
  expect_identical(out$a, c(1, 1))
  expect_identical(out$b, c(3, 2))
})

test_that(".rows restricts the sort and MISSING to the masked rows", {
  df <- tibble::tibble(a = c(3, 9), b = c(1, 8), g = c(TRUE, FALSE))
  out <- dplyr::mutate(df, sas_call_sortn(a = a, b = b, .rows = g))
  expect_identical(out$a, c(1, 9))
  expect_identical(out$b, c(3, 8))
  out2 <- dplyr::mutate(df, sas_call_missing(a = a, b = b, .rows = g))
  expect_identical(out2$a, c(NA_real_, 9))
  expect_identical(out2$b, c(NA_real_, 8))
})

test_that(".rows: wide characters outside the mask do not fail loud; a bad mask is an error", {
  out <- sas_call_sortc(
    a = c("\u00e9", "b"),
    b = c("x", "a"),
    .rows = c(FALSE, TRUE)
  )
  expect_identical(out$a, c("\u00e9", "a"))
  expect_identical(out$b, c("x", "b"))
  expect_error(
    sas_call_sortn(a = c(1, 2), b = c(2, 1), .rows = c(TRUE)),
    class = "sasonr_error"
  )
  expect_error(
    sas_call_missing(a = c(1, 2), .rows = c(1, 0)),
    class = "sasonr_error"
  )
})
