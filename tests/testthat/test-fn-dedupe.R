# Function-layer tests.

test_that("only pure functions of long calls with few distinct rows are evaluated so", {
  n <- 4096L
  seen <- integer(n)
  seen_n <- 0L
  old <- fn_layer_impl$upcase
  on.exit(assign("upcase", old, envir = fn_layer_impl))
  assign(
    "upcase",
    function(...) {
      seen_n <<- seen_n + 1L
      seen[[seen_n]] <<- length(..1)
      old(...)
    },
    envir = fn_layer_impl
  )
  x <- rep(c("a", "b", "c", "d"), length.out = n)
  expect_identical(sas_fn_upcase(x), toupper(x))
  expect_identical(seen[seq_len(seen_n)], 4L)
  seen_n <- 0L
  sas_fn_upcase(x[1:100])
  expect_identical(seen[seq_len(seen_n)], 100L)
  # too many distinct rows
  seen_n <- 0L
  sas_fn_upcase(as.character(seq_len(n)))
  expect_identical(seen[seq_len(seen_n)], n)
  # options(sasonr.strict = FALSE): as it is
  seen_n <- 0L
  withr::with_options(list(sasonr.strict = FALSE), sas_fn_upcase(x))
  expect_identical(seen[seq_len(seen_n)], n)
  expect_false("lag" %in% fn_dd_pure)
  expect_false("today" %in% fn_dd_pure)
  expect_true(all(fn_dd_pure %in% names(fn_layer_info)))
})

test_that("the distinct rows are found in linear time", {
  skip_if_not_perf()
  key_time <- function(n) {
    x <- rep(c(21900, 22000, 22100), length.out = n)
    system.time(
      for (i in 1:5) {
        sas_fn_year(x)
      }
    )[["elapsed"]]
  }
  key_time(1e4)
  # the faster of two runs (noise of a shared machine)
  t1 <- min(key_time(5e4), key_time(5e4))
  t2 <- min(key_time(4e5), key_time(4e5))
  # 8 times the rows: far below 64 times the time
  expect_lt(t2, max(t1, 0.02) * 40)
})
