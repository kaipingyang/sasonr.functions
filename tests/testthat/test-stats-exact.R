hex <- function(x) paste(rev(as.character(writeBin(x, raw()))), collapse = "")

hexd <- function(h) {
  readBin(
    as.raw(strtoi(substring(h, seq(1, 15, 2), seq(2, 16, 2)), 16L)),
    "double",
    n = 1L,
    endian = "big"
  )
}

hexds <- function(...) vapply(c(...), hexd, 0, USE.NAMES = FALSE)

test_that("the emulated fused multiply-add is exactly rounded", {
  expect_identical(stats_fma(0.1, 10, -1), 5.551115123125783e-17)
  expect_identical(stats_fma(3, 1 / 3, -1), -2^-54) # 3 * (1/3 rounded) - 1, exactly
  set.seed(1)
  a <- runif(200, -1e3, 1e3)
  b <- runif(200, -1e3, 1e3)
  p <- a * b
  # a * b - round(a * b) is the exact rounding error of the product
  e <- stats_fma(a, b, -p)
  expect_true(all(abs(e) <= abs(p) * 2^-53))
})

test_that("sequential sums are plain double additions", {
  x <- c(1e16, 1, 1, -1e16)
  expect_identical(stats_seq_sum(x), Reduce(`+`, x))
  expect_identical(stats_seq_sum(numeric()), 0)
})

test_that("the emulated fma fails loud outside its exact range, missing stays missing", {
  # no fallback to a * b + c (Inf, or 1 for an underflowed product)
  expect_error(stats_fma(1e200, 1e200, 0), class = "sasonr_unsupported")
  expect_error(stats_fma(1e-200, 1e-200, 1), class = "sasonr_unsupported")
  expect_error(stats_fma(Inf, 1, 1), class = "sasonr_unsupported")
  expect_identical(stats_fma(c(NA, 2), 3, 1), c(NA, 7))
  expect_error(stats_fma_accumulate(c(1, 1e200), c(1, 1e200)), class = "sasonr_unsupported")
})

test_that("stats_fma_accumulate() is stats_fma() step by step", {
  set.seed(3)
  for (k in 1:20) {
    a <- runif(50, -1e3, 1e3) * 10^sample(-5:5, 50, TRUE)
    b <- runif(50, -1e3, 1e3) * 10^sample(-5:5, 50, TRUE)
    expect_identical(
      stats_fma_accumulate(a, b),
      Reduce(function(acc, i) stats_fma(a[i], b[i], acc), seq_along(a), 0)
    )
  }
})

test_that("DATA step moment functions: exact up to 9 values, guards fail loud", {
  # skewness(1, 2, 3, 10) = 1.76363261480388 (hex 3FFC37D6D52BDDDD)
  expect_identical(sas_fn_skewness(1, 2, 3, 10), hexd("3FFC37D6D52BDDDD"))
  # skewness(2, 4, 4, 4, 5, 5, 7, 9) = 0.81848755335679 (hex 3FEA310CCF3B3760)
  expect_identical(sas_fn_skewness(2, 4, 4, 4, 5, 5, 7, 9), hexd("3FEA310CCF3B3760"))
  # a symmetric list: the result is 0, the kernel leaves a residue below
  # 1E-12: the guard fails loud
  expect_error(
    sas_fn_skewness(
      hexd("C062E33333333333"),
      hexd("C06AF66666666666"),
      hexd("C060F66666666666"),
      hexd("C069099999999999")
    ),
    class = "sasonr_unsupported"
  )
  expect_error(sas_fn_skewness(2, 0, 4, 4, 5, 5, 7, 9), class = "sasonr_unsupported")
  # 10 values: the CSS is 40BA860E1130538C, the kernel's one bit off:
  # 10 values fail loud
  x <- hexds(
    "C072B2923A29C77A",
    "C06EC3C1BDA5119E",
    "C07242923A29C77A",
    "C0716343958105E9",
    "C06C252474538EF4",
    "C06D452474538EF4",
    "C07222923A29C77A",
    "C06F9EBE0DED288E",
    "C06D052474538EF4",
    "C070F5C56D5CFAAD"
  )
  expect_error(do.call(sas_fn_css, as.list(x)), class = "sasonr_unsupported")
  expect_identical(do.call(sas_fn_uss, as.list(x)), Reduce(`+`, x * x))
  # magnitudes beyond the supported domain
  expect_error(sas_fn_std(1e150, 1), class = "sasonr_unsupported")
})

test_that("MOD and MODZ: exact remainders inside the supported domain, fail loud outside", {
  expect_identical(sas_fn_mod(10, 3), 1)
  expect_identical(sas_fn_mod(5.5, 2), 1.5)
  expect_identical(sas_fn_mod(0.3, 0.1), 0)
  expect_error(sas_fn_mod(10, 0.3), class = "sasonr_unsupported")
  # MODZ(0.3, 0.1) is 3FB9999999999998
  expect_identical(hex(sas_fn_modz(0.3, 0.1)), "3fb9999999999998")
  expect_error(sas_fn_modz(1.2, -0.006), class = "sasonr_unsupported")
})

test_that("HARMEAN sums the reciprocals in argument order", {
  expect_identical(sas_fn_harmean(0.1, 0.2, 0.3), 3 / Reduce(`+`, 1 / c(0.1, 0.2, 0.3)))
})

test_that("rounding to odd steps across the low words 0x7FFFFFFF and 0x80000000", {
  # 1 + 2^-21: low word 0x80000000 (read as NA_integer_)
  x <- 1 + 2^-21
  expect_identical(dbl_step(x, TRUE), x + 2^-52)
  expect_identical(dbl_step(x, FALSE), x - 2^-52)
  expect_identical(dbl_step(x - 2^-52, TRUE), x)
  expect_identical(dbl_step(-x, TRUE), -x - 2^-52)
  expect_identical(dbl_step(1, FALSE), 1 - 2^-53)
  expect_identical(dbl_step(1 - 2^-53, TRUE), 1)
  expect_identical(ro_sum(x, 2^-60), x + 2^-52)
  expect_identical(ro_sum(x, -2^-60), x - 2^-52)
})
