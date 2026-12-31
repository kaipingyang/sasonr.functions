# Data set descriptors -----------------------------------------------------

test_that("sas_descriptor validates its variables", {
  ok <- sas_descriptor(
    names = c("a", "b"),
    disp = c("A", "b"),
    types = c("num", "char"),
    lengths = c(8L, 3L),
    formats = list(NULL, NULL),
    informats = list(NULL, NULL),
    labels = list("x", NULL),
    sortedby = NULL
  )
  expect_true(descriptor_known(ok))
  bad <- function(...) {
    args <- S7::props(ok)
    new <- list(...)
    args[names(new)] <- new
    rlang::exec(sas_descriptor, !!!args)
  }
  expect_error(bad(lengths = c(2L, 3L)), "3 to 8")
  expect_error(bad(lengths = c(8L, 0L)), "1 to 32767")
  expect_error(bad(types = c("num", "date")), "num")
  expect_error(bad(names = c("a", "a")), "unique")
  expect_error(bad(labels = list("x")), "one entry per variable")
  expect_false(descriptor_known("not a descriptor"))
})

test_that("descriptor_meta() and descriptor_from_meta() keep the metadata", {
  m <- list(
    vars = c("g", "x"),
    type = list(g = "char", x = "num"),
    len = list(g = 4L, x = 8L),
    formats = list(x = list(name = "f", w = 5L, d = 1L)),
    informats = list(g = list(name = "i", w = 4L)),
    labels = list(g = "Group"),
    disp = list(g = "G", x = "x")
  )
  expect_identical(descriptor_meta(descriptor_from_meta(m)), m)
})

test_that("descriptor_assert() checks a data set against its descriptor", {
  planned <- sas_descriptor(
    names = "a",
    disp = "A",
    types = "num",
    lengths = 8L,
    formats = list(NULL),
    informats = list(NULL),
    labels = list(NULL),
    sortedby = NULL
  )
  m <- list(
    vars = "a",
    type = list(a = "num"),
    len = list(a = 8L),
    formats = list(),
    informats = list(),
    labels = list(),
    disp = list(a = "A")
  )
  expect_true(descriptor_assert(planned, data.frame(a = 1), m, "a"))
  expect_error(
    descriptor_assert(planned, data.frame(a = "x"), m, "a"),
    class = "sasonr_layout_mismatch"
  )
})

test_that("descriptor_default() counts bytes and descriptor_from_df() sets lengths", {
  expect_identical(descriptor_default("abc"), 3L)
  expect_identical(descriptor_default(c("été", "ab")), 5L)
  expect_identical(descriptor_default(c(NA_character_, NA_character_)), 1L)
  expect_identical(descriptor_default(character()), 1L)
  expect_identical(descriptor_default(c("", "")), 1L)
  expect_identical(descriptor_default(c(NA, "abcd")), 4L)
  expect_identical(descriptor_default(c(1.5, NA)), 8L)
  expect_identical(descriptor_default(1L), 8L)

  df <- data.frame(a = c("x", "éé", NA), b = c(1, 2, 3), c = NA_character_)
  m <- descriptor_from_df(df)
  expect_identical(m$vars, c("a", "b", "c"))
  expect_identical(m$type, list(a = "char", b = "num", c = "char"))
  expect_identical(m$len$a, 4L)
  expect_identical(m$len$b, 8L)
  expect_identical(m$len$c, 1L)
  expect_identical(m$formats, list())
  expect_identical(m$disp, list(a = "a", b = "b", c = "c"))
})
