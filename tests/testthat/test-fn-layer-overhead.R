# Function-layer tests.

test_that("the domain of the case functions marks only values outside ASCII", {
  x <- c("abc", "", NA, "\u00e9", "A\u00df", " ", "x\u4e2d")
  wide <- c(FALSE, FALSE, FALSE, TRUE, TRUE, FALSE, TRUE)
  expect_identical(chr_wide(x), wide)
  expect_identical(chr_wide(character()), logical())
  d <- case_dom(list(x))
  expect_length(d, length(x))
  expect_true(all(d[!wide] == "ok"))
  expect_identical(case_dom(list(c("a", NA))), c("ok", "ok"))
})

test_that("the SAS arguments of a policy call are taken by position", {
  ns <- asNamespace("sasonr")
  set.seed(7)
  for (name in names(fn_policy)) {
    info <- fn_layer_info[[name]]
    if (is.null(info)) {
      next
    }
    for (r in 1:6) {
      given <- sample(c(TRUE, FALSE), length(info$fml), replace = TRUE)
      given[info$dots] <- r %% 2 == 0
      vals <- lapply(seq_along(info$fml), function(i) {
        if (info$dots[i]) {
          if (given[i]) list(1, "a") else list()
        } else if (given[i]) {
          i
        } else {
          NULL
        }
      })
      expect_identical(
        fn_layer_args(info, vals, given),
        fn_layer_positional(info$fml, vals, given),
        info = name
      )
    }
  }
})

test_that("direct calls keep their data errors apart", {
  w <- character(4L)
  nw <- 0L
  withCallingHandlers(
    {
      v1 <- sas_fn_mod(10, 0)
      v2 <- sas_fn_mod(10, 3)
      v3 <- sas_fn_sqrt(-1)
    },
    sasonr_data_error = function(e) {
      nw <<- nw + 1L
      w[[nw]] <<- conditionMessage(e)
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(c(v1, v2, v3), c(NA_real_, 1, NA_real_))
  expect_identical(nw, 2L)
  expect_match(w[1], "Mathematical operations could not be performed")
  expect_match(w[2], "SQRT")
  expect_silent(sas_fn_sum(1, NA, 3))
  expect_silent(sas_fn_upcase("abc"))
})

test_that("a format given as text is parsed once and gives the same result", {
  fn_layer_reset()
  expect_identical(fn_layer_ok$fmt_text[["8.2"]], NULL)
  v1 <- sas_fn_put(3.14159, "8.2")
  expect_identical(fn_layer_ok$fmt_text[["8.2"]], sas_fmt("8.2"))
  v2 <- sas_fn_put(3.14159, "8.2")
  expect_identical(v1, v2)
  expect_identical(v1, sas_fn_put(3.14159, sas_fmt("8.2")))
  expect_identical(sas_fn_input("12.5", "8."), 12.5)
  expect_error(sas_fn_put(1, "nosuch8."), class = "sasonr_unsupported")
  expect_error(sas_fn_put(1, "nosuch8."), class = "sasonr_unsupported")
  fn_layer_reset()
  expect_identical(fn_layer_ok$fmt_text[["8.2"]], NULL)
})

test_that("values outside ASCII still pass the byte checks", {
  skip_if_not(isTRUE(l10n_info()[["UTF-8"]]))
  expect_identical(sas_fn_upcase("\u00e9t\u00e9 \u00df"), "\u00c9T\u00c9 \u00df")
  expect_error(sas_fn_reverse("\u00e9"), class = "sasonr_unsupported")
  withr::local_options(sasonr.strict = FALSE)
  expect_identical(sas_fn_upcase("abc"), "ABC")
})

test_that("a one-value argument below the smallest normal number still fails loud", {
  expect_error(sas_fn_mod(1e-310, 3), class = "sasonr_unsupported")
  expect_error(sas_fn_sqrt(1e-310), class = "sasonr_unsupported")
})

test_that("policy functions called directly keep omitted arguments", {
  expect_identical(sas_fn_substrn("abcdef", 2), "bcdef")
  expect_identical(sas_fn_substrn("abcdef", 2, 3), "bcd")
  expect_identical(sas_fn_find("abcb", "b", 3), 4)
  expect_identical(sas_fn_upcase(sas_fn_substrn("abc", 1, 2)), "AB")
})
