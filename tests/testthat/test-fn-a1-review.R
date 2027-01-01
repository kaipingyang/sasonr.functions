test_that("fn_result_type rejects missing first argument type for arg lengths", {
  expect_error(fn_result_type("upcase", list()), class = "sasonr_syntax_error")
  expect_error(fn_result_type("upcase", list(NULL)), class = "sasonr_syntax_error")
  expect_error(fn_result_type("upcase", list("not a list")), class = "sasonr_syntax_error")
  expect_identical(
    fn_result_type("upcase", list(list(type = "char", len = 5L))),
    list(type = "char", len = 5L)
  )
  expect_identical(fn_result_type("abs", list()), list(type = "num", len = 8L))
})

test_that("chr_buf_kind and check_format_width are available in the function layer", {
  expect_identical(chr_buf_kind(list(node = "call", name = "cats", args = list()), "put"), "max")
  expect_identical(chr_buf_kind(list(node = "str", value = "ab"), "put"), "plain")
  expect_silent(check_format_width(fmt_spec("", 8L, 2L, FALSE), 1L))
  # explicit stack handles arbitrarily deep concatenation chains without R recursion
  deep <- list(node = "str", value = "x")
  for (i in seq_len(5000L)) {
    deep <- list(node = "binary", op = "||", lhs = deep, rhs = list(node = "str", value = "y"))
  }
  expect_identical(chr_buf_kind(deep, "put"), "plain")
  with_call <- list(node = "call", name = "trim", args = list(deep))
  expect_identical(chr_buf_kind(with_call, "put"), "plain")
})

test_that("fn_exist_work_members is shared by sas_fn_exist and returns membership", {
  cb <- fn_exist_work_members(NULL)
  expect_error(cb("WORK.X", NULL), class = "sasonr_unsupported")
  expect_true(is.function(fn_sashelp_has))
})

test_that("fmt_check checks format name, width and registry", {
  expect_silent(fmt_check(NULL))
  expect_silent(fmt_check(fmt_spec("", 8L, 2L, FALSE), 1L))
  expect_error(
    fmt_check(
      list(name = "nosuchfmt", w = 8L, d = NA_integer_, char = FALSE, text = "nosuchfmt8."),
      2L
    ),
    class = "sasonr_unsupported"
  )
  expect_error(fmt_check(fmt_spec("", 0L, NA_integer_, FALSE), 3L), class = "sasonr_syntax_error")
})
