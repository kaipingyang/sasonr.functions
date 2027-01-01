test_that("fn_result_type returns registry types and argument lengths", {
  expect_identical(
    fn_result_type("upcase", list(list(type = "char", len = 4L))),
    list(type = "char", len = 4L)
  )
  expect_identical(
    fn_result_type("substrn", list(list(type = "num", len = 8L))),
    list(type = "char", len = 8L)
  )
  expect_identical(
    fn_result_type("substrn", list(list(type = "char", len = 7L))),
    list(type = "char", len = 7L)
  )
  expect_identical(
    fn_result_type("abs", list(list(type = "num", len = 8L))),
    list(type = "num", len = 8L)
  )
  expect_identical(
    fn_result_type("not_a_registered_function", list()),
    list(type = "num", len = 8L)
  )
})
