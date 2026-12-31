test_that("sas_fn_symget reads the macro values the caller supplies", {
  expect_identical(sas_fn_symget("n", c(n = "10")), "10")
  expect_identical(sas_fn_symget("N", list(n = "10")), "10")
  expect_identical(sas_fn_symget(c("a", "b"), c(a = "1", b = "2")), c("1", "2"))
  expect_identical(sas_fn_symget("n ", c(n = "10")), "10")
  env <- new.env(parent = emptyenv())
  env$n <- "ten"
  expect_identical(sas_fn_symget("N", env), "ten")
  expect_identical(suppressWarnings(sas_fn_symget(" n ", c(n = "10"))), "")
})

test_that("sas_fn_exist asks the supplied membership source", {
  members <- c("WORK.A", "SASHELP.X")
  expect_identical(sas_fn_exist("a", members = members), 1)
  expect_identical(sas_fn_exist("work.a", members = members), 1)
  expect_identical(sas_fn_exist("b", members = members), 0)
  expect_identical(sas_fn_exist("sashelp.x", members = members), 1)
  expect_identical(
    sas_fn_exist(c("a", "b"), type = c("DATA", "DATA"), members = members),
    c(1, 0)
  )
  expect_identical(
    sas_fn_exist(c("work.a", "work.b"), members = function(name, type) name == "WORK.A"),
    c(1, 0)
  )
  expect_identical(sas_fn_exist("a", "ANY", members = members), 0)
  expect_error(sas_fn_exist("a", "VIEW", members = members), class = "sasonr_unsupported")
})
