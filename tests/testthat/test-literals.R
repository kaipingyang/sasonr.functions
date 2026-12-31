test_that("numeric literals get their SAS checks", {
  expect_identical(sas_num_literal("1.5"), 1.5)
  expect_identical(sas_num_literal("-0"), 0)
  e <- tryCatch(sas_num_literal("1e400", 3L), error = identity)
  expect_s3_class(e, "sasonr_syntax_error")
  expect_identical(conditionMessage(e), "Syntax error: Invalid number 1e400 (SAS line 3)")
  e <- tryCatch(sas_num_literal("1e-320", 4L), error = identity)
  expect_s3_class(e, "sasonr_syntax_error")
  expect_identical(conditionMessage(e), "Syntax error: Invalid number 1e-320 (SAS line 4)")
})

test_that("hexadecimal literals decode bytes and keep their checks", {
  expect_identical(hex_to_str("4142"), "AB")
  expect_identical(hex_to_str("41 42"), "AB")
  e <- tryCatch(hex_to_str("414", 2L), error = identity)
  expect_s3_class(e, "sasonr_syntax_error")
  expect_identical(
    conditionMessage(e),
    "Syntax error: Invalid hexadecimal constant string '414'x. (SAS line 2)"
  )
  e <- tryCatch(hex_to_str("4100", 2L), error = identity)
  expect_s3_class(e, "sasonr_unsupported")
  expect_identical(
    conditionMessage(e),
    "Unsupported: a hexadecimal constant with the byte 00 (SAS line 2)"
  )
})
