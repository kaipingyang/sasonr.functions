hexd <- function(h) {
  readBin(
    as.raw(strtoi(substring(h, seq(1, 15, 2), seq(2, 16, 2)), 16L)),
    "double",
    size = 8L,
    endian = "big"
  )
}

test_that("PERCENT: rounding down just below a half point fails loud", {
  f <- function(x, fmt) sas_fn_putn(x, fmt)
  expect_equal(trimws(f(1.0049999999999997, "PERCENT8.")), "101%")
  # PERCENT is the w.d rule on fl(100 |x|)
  expect_equal(trimws(f(-0.0049999999999999975, "PERCENT12.0")), "(        1%)")
  fns <- list(fixed_body, fit_number, sci_dec_text, display_round_text)
  expect_false(any(vapply(fns, function(f) "down_at" %in% names(formals(f)), NA)))
})

test_that("exact integer digits where supported (up to 2^53 with 3 decimals)", {
  drt <- display_round_text
  expect_identical(drt(939586291501115008, 0L), "939586291501115008") # 32.
  expect_error(drt(1e18, 0L), class = "sasonr_unsupported") # 1E18-1E21: the known point only
  expect_identical(drt(26745296926266265600, 0L), "26745296926266265600") # 32. of 2.6745296926266266E19
  expect_identical(drt(2^70, 0L), NA_character_)
  expect_identical(drt(1234567890123456, 2L), "1234567890123456.00") # integers below 2^53, d <= 3
  expect_error(drt(1234567890123456, 4L), class = "sasonr_unsupported")
  expect_identical(drt(123456789012345, 2L), "123456789012345.00")
  expect_identical(trimws(sas_fn_putn(26745296926266265600, "32.")), "26745296926266265600")
})

test_that("BESTw. narrow E form and HOURw.d go through the display engine", {
  # BEST8. of a value just below the half point of its 3-digit mantissa:
  # 14 significant digits, then half up
  expect_identical(trimws(sas_fn_putn(1.2599999999999998e-6, "BEST10.")), "1.26E-6")
  expect_identical(trimws(sas_fn_putn(-1.0240438392976625e-12, "BEST8.")), "-102E-14")
  expect_identical(
    trimws(sas_fn_putn(1.25e-6, "BEST8.")),
    trimws(sci_dec_text(1.25e-6, 2L)$text)
  )
  # HOUR4.1 of 900 seconds (0.25 hours, an exact half) rounds as 4.1 does
  expect_identical(trimws(sas_fn_putn(900, "HOUR4.1")), trimws(sas_fn_putn(0.25, "4.1")))
})

test_that("w.d writes subnormal values as an unsigned zero", {
  f <- function(x, fmt) trimws(sas_fn_putn(x, fmt))
  x <- unname(vapply(c("8000000000000001", "0000000000000001", "800FFFFFFFFFFFFF"), hexd, 0))
  expect_identical(f(x, "32."), rep("0", 3L))
  expect_identical(f(x, "32.2"), rep("0.00", 3L))
  expect_identical(f(x, "32.15"), rep("0.000000000000000", 3L))
  expect_identical(f(x, "1."), rep("0", 3L))
  expect_identical(f(x, "5.3"), rep("0.000", 3L))
  # the smallest negative normal keeps its sign
  x <- hexd("8010000000000000")
  expect_identical(f(x, "32."), "-0")
  expect_identical(f(x, "8.2"), "-0.00")
  expect_identical(f(x, "5.3"), "-.000")
  expect_identical(f(x, "1."), "0")
  # the other formats of the w.d ladder: not supported for a negative subnormal
  expect_error(sas_fn_putn(-5e-324, "COMMA8.2"), class = "sasonr_unsupported")
})

test_that("w.d of integers from 1E20 to 1E23: exact digits, decimals cut to fit, else E form", {
  f <- function(x, fmt) trimws(sas_fn_putn(x, fmt))
  expect_identical(f(1e22, "32."), "10000000000000000000000")
  expect_identical(f(1e22, "32.5"), "10000000000000000000000.00000")
  expect_identical(f(1e22, "32.15"), "10000000000000000000000.00000000")
  expect_identical(f(-1e22, "32.9"), "-10000000000000000000000.0000000")
  expect_identical(f(-1e22, "26.2"), "-10000000000000000000000.0")
  expect_identical(f(1e22, "22."), "1E22")
  expect_identical(f(1e22, "23."), "10000000000000000000000")
  expect_identical(f(-1e22, "23."), "-1E22")
  expect_identical(f(1e21, "21."), "1E21")
  expect_identical(f(1e21, "22."), "1000000000000000000000")
  expect_identical(f(-1e21, "22."), "-1E21")
  expect_identical(f(1e21, "32.15"), "1000000000000000000000.000000000")
  expect_identical(f(1e20, "21."), "100000000000000000000")
  expect_identical(f(1e20, "32.10"), "100000000000000000000.0000000000")
  expect_identical(f(1e23, "32."), "99999999999999991611392")
  expect_identical(f(1e23, "32.2"), "99999999999999991611392.00")
  expect_identical(f(1e23, "22."), "1E23")
  # more than 23 digits that would fit: not supported
  expect_error(sas_fn_putn(1e24, "32."), class = "sasonr_unsupported")
})
