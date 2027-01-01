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

# `f()` with the distinct-row evaluation on and off: value or error and the
# warnings.
dd_both <- function(f) {
  one <- function(min_n) {
    old <- fn_dd_cfg$min_n
    fn_dd_cfg$min_n <- min_n
    on.exit(fn_dd_cfg$min_n <- old, add = TRUE)
    warns <- character()
    v <- withCallingHandlers(
      tryCatch(f(), error = function(e) list(error = conditionMessage(e))),
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    list(value = v, warnings = warns)
  }
  list(on = one(2048L), off = one(Inf))
}

expect_dd_same <- function(f) {
  r <- dd_both(f)
  expect_identical(r$on, r$off)
  invisible(r$on)
}

test_that("long calls with few distinct rows give the result of the call on all rows", {
  set.seed(11)
  n <- 3000
  num <- sample(
    c(21900, 22000.5, NA, sas_na(".A"), sas_na("._"), -0, 0, 1e15, -3.25),
    n,
    TRUE
  )
  chr <- sample(c("abc", " x ", NA, "", "Visit 1", "it's"), n, TRUE)
  enc <- c("caf\u00e9", iconv("caf\u00e9", "UTF-8", "latin1"))
  k <- sample(-2:2, n, TRUE)
  fmts <- sample(c("date9.", "8.2"), n, TRUE)
  dtxt <- sample(c("01JAN2020", "15MAR2021"), n, TRUE)
  encs <- sample(enc, n, TRUE)
  {
    expect_dd_same(function() sas_fn_put(num, "date9."))
    expect_dd_same(function() sas_fn_put(num, "best12."))
    expect_dd_same(function() sas_fn_putn(num, fmts))
    expect_dd_same(function() sas_fn_year(num))
    expect_dd_same(function() sas_fn_intnx("month", num, k, "e"))
    expect_dd_same(function() sas_fn_intck("week", num, num + 9))
    expect_dd_same(function() sas_fn_sum(num, 1, k))
    expect_dd_same(function() sas_fn_round(num, 0.1))
    expect_dd_same(function() sas_fn_upcase(chr))
    expect_dd_same(function() sas_fn_substr(chr, 2, 2))
    expect_dd_same(function() sas_fn_catx("-", chr, k))
    expect_dd_same(function() sas_fn_scan(chr, 1))
    expect_dd_same(function() sas_fn_input(dtxt, "date9."))
    expect_dd_same(function() sas_fn_ordinal(2, num, k, 1))
    expect_dd_same(function() sas_fn_length(encs))
  }
  # the bits of a number decide: -0 and 0, special missing values stay apart
  x <- rep(c(-0, 0, sas_na(".A"), sas_na(".B"), NA), length.out = n)
  expect_dd_same(function() sas_fn_coalesce(x, x))
  # encodings of the same text stay apart
  y <- rep(enc, length.out = n)
  r <- expect_dd_same(function() sas_fn_left(y))
  expect_identical(r$value, sas_fn_left(y[1:2])[rep_len(1:2, n)])
})

test_that("text marked bytes leaves the call as it is", {
  b <- rep(c("abc", "d\xc3\xa9"), 2000)
  Encoding(b) <- "bytes"
  x <- c(b, rep("xé", 4000))
  r <- expect_dd_same(function() sas_fn_length(x))
  expect_length(r$value, 8000L)
  # the NOTE texts of many rows (note_invalid_rows()) too
  wrap <- function(v) paste0("<", v, ">")
  expect_identical(fn_dd_map(x, wrap), wrap(x))
})
