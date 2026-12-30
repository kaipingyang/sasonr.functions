# Function-layer tests.

test_that("INDEXC, PRXMATCH and PRXCHANGE take their arguments row by row", {
  expect_identical(
    sas_fn_indexc(c("abcdef", "abc", "abc", "ABC"), c("fd", "x", "x", "b"), c("", "yz", "c", "")),
    c(4, 0, 3, 0)
  )
  expect_identical(
    sas_fn_prxmatch(c("/b+/", "/z/", "/B/i", "/^a/"), c("abbc", "abc", "abc", " abc")),
    c(2, 0, 2, 0)
  )
  expect_identical(
    sas_fn_prxchange(
      c("s/a/X/", "s/a/X/", "s/(\\w+) (\\w+)/$2 $1/", "s/x/y/i"),
      c(-1, 1, -1, -1),
      c("banana", "banana", "hello world", "XxX")
    ),
    c("bXnXnX", "bXnana", "world hello", "yyy")
  )
})

test_that("INPUTN and PUTN take a format per row", {
  # 'abc' is invalid data for 8.: a missing value and the NOTE
  expect_warning(
    v <- sas_fn_inputn(
      c("123", "1,234", "2024-03-15", "15MAR2024", "abc"),
      c("8.", "comma8.", "yymmdd10.", "date9.", "8.")
    ),
    "Mathematical operations could not be performed",
    class = "sasonr_data_error"
  )
  expect_identical(v, c(123, 1234, 23450, 23450, NA))
  expect_identical(
    trimws(sas_fn_putn(
      c(3.14159, 1234567, -1, 0.5, 23450),
      c("8.2", "comma10.", "z5.", "percent8.", "date9.")
    )),
    c("3.14", "1,234,567", "-0001", "50%", "15MAR2024")
  )
})

test_that("PUTN and INPUTN take a width and decimals per row", {
  x <- c(3.14159, 3.14159, 3.14159, -2.5, 0.125, 21000)
  fmt <- c("8.3", "8.3", "8.3", "8.2", "8.4", "date9.")
  w <- c(6, 8, 5, 4, 7, 7)
  d <- c(2, 3, 1, 1, 3, 0)
  expect_identical(
    trimws(sas_fn_putn(x, fmt, w, d)),
    c("3.14", "3.142", "3.1", "-2.5", "0.125", "30JUN17")
  )
  expect_identical(
    trimws(sas_fn_putn(x, fmt, w)),
    c("3.142", "3.142", "3.142", "-2.5", "0.1250", "30JUN17")
  )
  src <- c("12345", "12.5", "7.25", "123", "98765", "01JAN60")
  infmt <- c("8.", "8.", "8.", "8.2", "4.", "date9.")
  expect_identical(sas_fn_inputn(src, infmt, w, d), c(123.45, 12.5, 7.25, 12.3, 98.765, 0))
  expect_identical(sas_fn_inputn(src, infmt, w), c(12345, 12.5, 7.25, 1.23, 98765, 0))
})

test_that("a call that fails in several rows reports the first of them", {
  # rows 1 and 5 share a pattern (row 5 fails), row 3 fails first
  expect_error(
    sas_fn_prxchange(
      c("s/a/X/", "s/b/Y/", "/a/", "s/b/Y/", "s/a/X/"),
      1,
      c("ab", "ab", "ab", "ab", NA)
    ),
    "needs a substitution"
  )
})
