# Function-layer tests.

test_that("invalid numeric data without a source place renders a blank place", {
  rec <- sasonr.functions:::fn_message_record
  body <- sasonr.functions:::fn_message_body
  expect_identical(
    body(rec("data.invalid_numeric", NULL, list(name = "x", value = "abc"))),
    "Invalid numeric data, x='abc'."
  )
  expect_identical(
    body(rec("data.invalid_numeric_value", NULL, list(value = "abc"))),
    "Invalid numeric data, 'abc'."
  )
  expect_identical(
    body(rec("data.invalid_numeric", c(2L, 3L), list(name = "x", value = "abc"))),
    "Invalid numeric data, x='abc' , at line 2 column 3."
  )
  expect_identical(
    body(rec("data.invalid_numeric_value", c(2L, 3L), list(value = "abc"))),
    "Invalid numeric data, 'abc' , at line 2 column 3."
  )
})
