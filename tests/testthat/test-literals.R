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

test_that("constant_operand builds the parser nodes", {
  expect_identical(
    constant_operand(list(kind = "num", text = "1.5", line = 1L, col = 2L)),
    list(node = "num", value = 1.5, text = "1.5", kind = "num", line = 1L, col = 2L)
  )
  expect_identical(
    constant_operand(list(kind = "str", text = "x", line = 1L, col = 2L)),
    list(node = "str", value = "x", line = 1L, col = 2L)
  )
  expect_identical(
    constant_operand(list(kind = "missing", text = ".A", line = 1L, col = 2L)),
    list(node = "missing", code = ".A", line = 1L, col = 2L)
  )
  expect_identical(
    constant_operand(list(kind = "hexstr", text = "41", line = 1L, col = 2L)),
    list(node = "str", value = "A", line = 1L)
  )
  expect_identical(
    constant_operand(list(kind = "date", text = "01JAN1960", line = 1L, col = 2L)),
    list(node = "num", value = 0, text = "01JAN1960", kind = "date", line = 1L, col = 2L)
  )
  e <- tryCatch(
    constant_operand(list(kind = "date", text = "bad", line = 1L, col = 2L)),
    error = identity
  )
  expect_match(conditionMessage(e), "invalid date constant 'bad'")
})
