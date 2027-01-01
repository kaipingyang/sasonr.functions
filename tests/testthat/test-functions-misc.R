# Function-layer tests.

test_that("JULDATE uses the YEARCUTOFF window for yyddd", {
  expect_equal(sas_fn_juldate(c(23450, 0, -21915)), c(24075, 60001, 1899365))
})

test_that("LOGSDF/SDF/LOGCDF use the tails directly", {
  expect_equal(lenient(sas_fn_logsdf("NORMAL", 10)), -53.23128515051247, tolerance = 1e-14)
  expect_equal(lenient(sas_fn_sdf("NORMAL", 1.96)), 0.024997895148220439, tolerance = 1e-12)
})

test_that("noncentral F: accurate distribution function and quantile", {
  expect_equal(lenient(sas_fn_probf(1, 2, 10, 1)), 0.4502696915707326, tolerance = 1e-14)
  expect_equal(lenient(sas_fn_finv(0.95, 2, 10, 1)), 5.9925880338395423, tolerance = 1e-12)
})

test_that("PROBT: noncentral t beyond the range of R's pnt (1e-13)", {
  # probt(2,10,1) = 0.80761156253037503
  expect_equal(lenient(sas_fn_probt(2, 10, 1)), 0.80761156253037503, tolerance = 1e-12)
  # R's pt() returns 2.3e-13 here; the true value is 7.5e-88, so compare the ratio.
  expect_equal(lenient(sas_fn_probt(-40, 100, 5)) / 7.5280904809890335e-88, 1, tolerance = 1e-11)
  expect_equal(lenient(sas_fn_probt(-5, 100, 1)) / 7.5915155338165518e-09, 1, tolerance = 1e-12)
  expect_equal(lenient(sas_fn_probt(2, 10)), 0.96330598261462985, tolerance = 1e-15)
  expect_true(is.na(lenient(sas_fn_probt(2, 10, NA_real_)))) # missing nc gives missing
  expect_warning(v <- lenient(sas_fn_probt(2, 0)), class = "sasonr_data_error") # df must be positive
  expect_true(is.na(v))
})

test_that("blank literals: QUOTE and TRANWRD", {
  expect_equal(sas_fn_quote(" "), "\" \"")
  expect_equal(sas_fn_tranwrd("abc", "b", " "), "a c")
})

test_that("STRIP and TRIM: blanks only, all-blank values, missing values, other characters kept", {
  x <- c("  ab  ", "", "   ", strrep(" ", 5000), NA, "\tx\t", "ab \n")
  # a character NA is the blank value
  expect_identical(sas_fn_strip(x), c("ab", "", "", "", "", "\tx\t", "ab \n"))
  # bytes outside ASCII (UTF-8 session): blanks are removed by bytes
  if (isTRUE(l10n_info()[["UTF-8"]])) {
    expect_identical(sas_fn_strip("stra\u00dfe  "), "stra\u00dfe")
    expect_identical(sas_fn_trim("\u00e9t\u00e9 "), "\u00e9t\u00e9")
  }
  expect_identical(
    sas_fn_trim(c("ab  ", "", "   ", strrep(" ", 5000), NA, " a\t ")),
    c("ab", " ", " ", " ", " ", " a\t")
  )
  expect_identical(sas_fn_strip(c(a = " x ")), c(a = "x"))
})

test_that("COUNT: non-overlapping matches, empty and missing substrings, T and I modifiers", {
  expect_identical(sas_fn_count(c("aaa", "abab", NA, "", "AbA "), "a"), c(3, 2, 0, 0, 0))
  expect_identical(sas_fn_count("aaaa", "aa"), 2)
  expect_identical(sas_fn_count(c(NA, "x", "   "), ""), c(0, 0, 0)) # empty substring before missing x
  expect_identical(sas_fn_count("AbA ", "a ", "it"), 2)
  expect_identical(sas_fn_count(c("a a ", "a a "), "a ", c("", "t")), c(2, 2))
  # the I modifier folds ASCII letters only
  if (isTRUE(l10n_info()[["UTF-8"]])) {
    expect_identical(sas_fn_count("stra\u00dfe", "SS", "i"), 0)
  }
  expect_identical(sas_fn_count(strrep(" ", 3000), "  "), 1500)
  # a character NA substring is the blank substring
  expect_identical(sas_fn_count("abc", NA_character_), sas_fn_count("abc", " "))
})

test_that("COMPRESS with a character list and modifiers; LENGTHC counts bytes", {
  expect_identical(sas_fn_compress(c("a b\tc", "", "   ")), c("ab\tc", "", ""))
  expect_identical(sas_fn_compress(c("A1b2", "x"), "", "kd"), c("12", ""))
  if (isTRUE(l10n_info()[["UTF-8"]])) {
    expect_identical(sas_fn_compress(c("Stra\u00dfe 1", "a"), "a"), c("Str\u00dfe 1", ""))
    expect_identical(sas_fn_compress("ab", "\u00df"), "ab")
  }
  expect_identical(sas_fn_compress(c("aAbB", "AA"), "a", "i"), c("bB", ""))
  expect_identical(sas_fn_compress(c("a]b^c-d\\e", "x"), "]^-\\"), c("abcde", "x"))
  expect_identical(sas_fn_compress(c("a\tb c", " "), "", "s"), c("abc", ""))
  expect_identical(sas_fn_lengthc(c("", "  ", "stra\u00dfe", "e\u0301", NA)), c(0, 2, 7, 3, 1))
})

test_that("TRANWRD with one target: blanks, empty and missing values", {
  expect_identical(
    sas_fn_tranwrd(c("a b a", "", NA, "aa  "), "a", "xy"),
    c("xy b xy", "", " ", "xyxy  ")
  )
  if (isTRUE(l10n_info()[["UTF-8"]])) {
    expect_identical(sas_fn_tranwrd(c(n = "stra\u00dfe"), "\u00df", "ss"), "strasse")
  }
  # a replacement of zero length is one blank
  expect_identical(sas_fn_tranwrd(c("ab", "b"), "b", ""), c("a ", " "))
})


test_that("CAT/CATT write numbers without leading blanks; COUNTC V; INDEXC excerpts", {
  expect_equal(
    c(sas_fn_cat("x", 1), sas_fn_cat("a", NA_real_, "b"), sas_fn_catt("x", 3)),
    c("x1", "a.b", "x3")
  )
  expect_equal(sas_fn_countc("abc", "ab", "v"), 1)
  expect_equal(c(sas_fn_indexc("abc", "x", "yz"), sas_fn_indexc("abc", "x", "c")), c(0, 3))
})

test_that("FINV: missing from p = 0.999999 on, fail loud where the result is not known", {
  expect_equal(lenient(sas_fn_finv(0.9999989999999, 2, 10)), 74.244658039, tolerance = 1e-10)
  expect_warning(v <- lenient(sas_fn_finv(0.999999, 2, 10)), class = "sasonr_data_error")
  expect_true(is.na(v))
  expect_error(lenient(sas_fn_finv(1e-300, 2, 10, 1)), class = "sasonr_unsupported")
  expect_error(lenient(sas_fn_finv(0.5, 0.1, 10)), class = "sasonr_unsupported")
})

test_that("zero-length results of STRIP and TRIMN have LENGTHC 0", {
  expect_equal(c(sas_fn_lengthc(sas_fn_strip("   ")), sas_fn_lengthc(sas_fn_trimn("   "))), c(0, 0))
})
