# Data set descriptors -----------------------------------------------------

test_that("sas_descriptor validates its variables", {
  ok <- new_descriptor(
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
    rlang::exec(new_descriptor, !!!args)
  }
  expect_error(bad(lengths = c(2L, 3L)), "3 to 8")
  expect_error(bad(lengths = c(8L, 0L)), "1 to 32767")
  expect_error(bad(types = c("num", "date")), "num")
  expect_error(bad(names = c("a", "a")), "unique")
  expect_error(bad(labels = list("x")), "one entry per variable")
  expect_error(bad(memlabel = c("x", "y")), "memlabel")
  expect_error(bad(sort_known = NA), "sort_known")
  expect_error(bad(sort_known = FALSE, sortedby = list(vars = "a")), "sortedby")
  expect_error(bad(sortedby = NULL, sort_validated = TRUE), "sort_validated")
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

  m$memlabel <- "Data label"
  m$typemem <- "DATA"
  m$sortedby <- list(
    vars = c("g", "x"),
    descending = c(FALSE, TRUE),
    nodupkey = FALSE,
    noduprec = FALSE
  )
  m$sort_trust <- TRUE
  expect_identical(descriptor_meta(descriptor_from_meta(m)), m)

  m$sortedby_unknown <- TRUE
  m$sortedby <- NULL
  m$sort_trust <- NULL
  expect_identical(descriptor_meta(descriptor_from_meta(m)), m)
})

test_that("descriptor_assert() checks a data set against its descriptor", {
  planned <- new_descriptor(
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

test_that("sas_descriptor(data) reads haven_meta and label attributes", {
  df <- data.frame(A = c("x", "éé"), B = c(1, 2), C = c("a", "b"))
  attr(df$A, "label") <- "Group"
  attr(df$A, "haven_meta") <- sas_var_meta(format = "$CHAR8.", width = 12L)
  attr(df$B, "label") <- "Value"
  attr(df$B, "haven_meta") <- haven::meta_var_sas(format = "date9.", width = 4L)
  attr(df$A, "format.sas") <- "$999."
  attr(df$B, "sasonr.length") <- 8L
  d <- sas_descriptor(df)
  expect_true(descriptor_known(d))
  expect_identical(d@names, c("a", "b", "c"))
  expect_identical(d@disp, c("A", "B", "C"))
  expect_identical(d@lengths, c(12L, 4L, 1L))
  expect_identical(d@labels, list("Group", "Value", NULL))
  expect_identical(d@formats[[1]]$text, "$char8.")
  expect_identical(d@formats[[2]]$text, "date9.")
  expect_null(d@formats[[3]])
  expect_null(d@sortedby)
  attr(df, "label") <- "Data label"
  attr(df, "haven_meta") <- sas_df_meta(
    typemem = "TYPE",
    sortedby = list(
      vars = "b",
      descending = FALSE,
      nodupkey = FALSE,
      noduprec = FALSE
    ),
    sort_validated = FALSE
  )
  attr(df, "sasonr.typemem") <- "IGNORED"
  d <- sas_descriptor(df)
  expect_identical(d@memlabel, "Data label")
  expect_identical(d@typemem, "TYPE")
  expect_true(d@sort_known)
  expect_false(d@sort_validated)
  expect_identical(d@sortedby$vars, "b")
  attr(df, "haven_meta") <- sas_df_meta(sort_known = FALSE)
  d <- sas_descriptor(df)
  expect_false(d@sort_known)
  expect_false(d@sort_validated)
  expect_null(d@sortedby)
  expect_error(sas_descriptor("a"), "data frame")
})
