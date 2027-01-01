test_that("descriptor_value and descriptor_lookup read properties by name", {
  m <- new_descriptor(
    names = c("x", "s"),
    disp = c("X", "S"),
    types = c("num", "char"),
    lengths = c(8L, 4L),
    formats = list(NULL, "$4"),
    informats = list(NULL, NULL),
    labels = list("Lab", NULL)
  )
  expect_identical(descriptor_value(m, "lengths", "s"), 4L)
  expect_identical(descriptor_value(m, "labels", "x"), "Lab")
  expect_identical(descriptor_value(m, "labels", "s", "dflt"), "dflt")
  expect_identical(descriptor_value(m, "labels", "missing_var", 99L), 99L)
  expect_identical(
    descriptor_lookup(m, "names", c("s", "missing", "x")),
    list("s", NULL, "x")
  )
})

test_that("ds_in_plan applies keep, drop and rename on variables", {
  opts <- list(
    keep = list(
      list(kind = "name", name = "a", text = "a"),
      list(kind = "name", name = "b", text = "b")
    ),
    rename = c(b = "c")
  )
  p <- ds_in_plan(c("a", "b", "d"), opts, "t", line = 3L, sql = TRUE)
  expect_identical(p$vars, c("a", "b"))
  expect_identical(p$names, c("a", "c"))
  expect_error(
    ds_in_plan(
      c("a"),
      list(drop = list(list(kind = "name", name = "z", text = "z"))),
      "t",
      line = 2L,
      sql = TRUE
    ),
    class = "sasonr_syntax_error"
  )
  expect_identical(expand_numbered_range("x1", "x3", 1L), c("x1", "x2", "x3"))
})
