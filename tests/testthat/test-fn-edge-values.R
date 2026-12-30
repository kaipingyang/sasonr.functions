# Edge values of the vectorised functions: special missing values in every
# position, -0, the largest and smallest numbers, arguments of 2^31 and more,
# and different arguments in each row (fixed expectations).

# the bits of a double
fe_bits <- function(x) {
  toupper(paste(rev(as.character(writeBin(x, raw(), endian = "little"))), collapse = ""))
}

test_that("sas_na() takes a SAS missing-value literal with a leading dot", {
  expect_identical(sas_na(), NA_real_)
  expect_identical(sas_na("."), NA_real_)
  expect_identical(sas_na(".a"), sas_na(".A"))
  expect_identical(sas_na(".Z"), sas_missing_vec(".Z"))
  expect_identical(sas_na("._"), sas_missing_vec("._"))
  expect_error(sas_na("A"), class = "sasonr_error")
  expect_error(sas_na("Z"))
  expect_error(sas_na("_"))
  expect_error(sas_na(".0"))
  expect_error(sas_na(c(".A", ".B")))
  expect_error(sas_na(NA_character_))
})

test_that("MIN, MAX, LARGEST and COALESCE keep the sign of a zero", {
  expect_identical(fe_bits(sas_fn_min(-0, 0)), "8000000000000000")
  expect_identical(fe_bits(sas_fn_max(-0, 0)), "8000000000000000")
  expect_identical(fe_bits(sas_fn_coalesce(-0, 1)), "8000000000000000")
  expect_identical(fe_bits(sas_fn_sum(-0, -0)), "8000000000000000")
  expect_identical(fe_bits(sas_fn_sum(-0, 0)), "0000000000000000")
  expect_identical(fe_bits(sas_fn_median(-0, 0)), "0000000000000000")
  expect_identical(fe_bits(sas_fn_pctl(50, -0, 0)), "0000000000000000")
})

test_that("statistics of special missing values give a missing value", {
  m <- c(NA, sas_na(".A"), sas_na("._"))
  expect_identical(sas_fn_min(sas_na(".A"), sas_na(".B")), NA_real_)
  expect_identical(sas_fn_max(sas_na("._"), sas_na(".Z")), NA_real_)
  expect_identical(sas_fn_coalesce(m[1], m[2], m[3]), NA_real_)
  expect_identical(sas_fn_coalesce(sas_na(".A"), NA, 3), 3)
  expect_identical(sas_fn_median(NA, sas_na(".A")), NA_real_)
  expect_identical(sas_fn_median(1, 2, 3, sas_na(".A")), 2)
  expect_identical(sas_fn_pctl(50, sas_na(".A"), 1, 2), 1.5)
  # the special missing value of one argument
  expect_identical(sas_fn_sum(sas_na(".A")), sas_na(".A"))
})

test_that("the largest numbers: overflow is an invalid argument, the sum of opposites is 0", {
  big <- 1e308
  expect_identical(sas_fn_median(big, -big), 0)
  expect_identical(sas_fn_sum(big, -big), 0)
  expect_identical(sas_fn_largest(2, big, -big), -big)
  expect_identical(sas_fn_coalesce(NA, big), big)
  expect_identical(sas_fn_median(2^53, 2^53 + 2), 2^53)
  expect_identical(sas_fn_sum(2^53, 1), 2^53)
})

test_that("ROUND near a tie by one unit in the last place", {
  expect_identical(fe_bits(sas_fn_round(2.675 + 2^-51, 0.01)), "400570A3D70A3D71")
  expect_identical(fe_bits(sas_fn_round(2.675 - 2^-51, 0.01)), "400570A3D70A3D71")
  expect_identical(fe_bits(sas_fn_round(1.005 + 2^-52, 0.01)), "3FF028F5C28F5C29")
  expect_identical(fe_bits(sas_fn_round(1e308, 1)), "7FE1CCF385EBC8A0")
  expect_identical(fe_bits(sas_fn_round(-1e308, 0.1)), "FFE1CCF385EBC8A0")
  expect_identical(fe_bits(sas_fn_round(-0.4)), "8000000000000000")
})

test_that("YEAR, MONTH and DAY at the ends of the date range", {
  d <- c(-0, -0.5, -138061, 2936549, 2936550)
  expect_identical(sas_fn_year(d), c(1960, 1959, 1582, 10000, 10000))
  expect_identical(sas_fn_month(d), c(1, 12, 1, 1, 1))
  expect_identical(sas_fn_day(d), c(1, 31, 1, 2, 3))
  expect_identical(sas_fn_year(sas_na("._")), NA_real_)
  expect_identical(sas_fn_week(c(-0, 2936549)), c(0, 0))
})

test_that("FIND, FINDC and SCAN with start positions of 2^31 and more", {
  expect_identical(sas_fn_find("abc", "c", c(2^31, -2^31, 1e300, -0)), c(0, 3, 0, 0))
  expect_identical(sas_fn_findc("abc", "b", c(2^31, -2^31, 1e300)), c(0, 2, 0))
  expect_identical(sas_fn_findc("a]b", "^-\\]"), 2)
  expect_identical(sas_fn_find("abc", "c", sas_na("._")), NA_real_)
  expect_identical(sas_fn_scan(strrep("w ", 259), 201), "w")
})

test_that("SCAN returns one blank when a valid word number has no word", {
  expect_identical(sas_fn_scan(c("a b c", "a b c", "", "   "), c(4, -4, 1, 1)), rep(" ", 4))
  expect_identical(nchar(sas_fn_scan(c("a b c", "a b c", "", "   "), c(4, -4, 1, 1))), rep(1L, 4))
  expect_identical(sas_fn_scan("a b c", 4), " ")
  expect_identical(sas_fn_scan("a b c", -4), " ")
  expect_identical(sas_fn_scan("", 1), " ")
  expect_identical(sas_fn_scan("a,b,,c", 3, ",", "m"), "")
})

test_that("the macro context returns empty text when there is no word", {
  st <- get(".fn_state", asNamespace("sasonr.functions"))
  old <- st$scan_macro
  on.exit(st$scan_macro <- old)
  st$scan_macro <- TRUE
  expect_identical(sas_fn_scan("a b c", 4), "")
  expect_identical(sas_fn_scan("a b c", -4), "")
  expect_identical(sas_fn_scan("a, ,b", 2, ",", "m"), " ")
  st$scan_macro <- old
  expect_identical(sas_fn_scan("a b c", 4), " ")
})

test_that("CATX writes special missing values and the largest numbers", {
  expect_identical(sas_fn_catx("-", sas_na(".Z"), sas_na("._"), 1), "Z-_-1")
  expect_identical(sas_fn_catx("-", 1e308, -1e308), "1E308--1E308")
})

test_that("SUBSTRN and SUBSTR with positions out of range", {
  expect_identical(sas_fn_substrn("abc", c(2^31, 1e308)), c("", ""))
  expect_identical(sas_fn_substrn("abc", -2^31, 2^31), "")
  expect_identical(sas_fn_substrn("abc", 2, -0), "")
})

test_that("SUBSTR in a WHERE expression returns missing for an invalid position", {
  expect_warning(out <- sas_fn_substr("abcdef", 7, .where = TRUE), "Invalid second argument")
  expect_true(is.na(out))
  expect_identical(sas_fn_substr("abcdef", 2, .where = TRUE), "bcdef")
  expect_warning(out2 <- sas_fn_substr("abcdef", 2, 0, .where = TRUE), "Invalid third argument")
  expect_identical(out2, "bcdef")
})

test_that("INPUTC keeps the informat width", {
  expect_identical(sas_fn_inputc("abc", "$5."), "abc  ")
  expect_identical(sas_fn_inputc("abc", "$upcase."), "ABC     ")
  expect_identical(sas_fn_inputc(" ", "$char.", 2), "  ")
})

test_that("CAT and CATX overflow in a WHERE expression returns missing", {
  ns <- asNamespace("sasonr.functions")
  st <- get(".fn_state", ns)
  old <- st$where
  on.exit(st$where <- old)
  st$where <- TRUE
  expect_warning(
    out <- sas_fn_cat(strrep("x", 32766), " b ", "c ", .len = 32767L, .at = c(1L, 1L)),
    "buffer"
  )
  expect_true(is.na(out))
  expect_silent(
    out2 <- sas_fn_catx("-", strrep("ab", 99), strrep("ab", 99), .len = 200L, .at = c(1L, 1L))
  )
  expect_true(is.na(out2))
})

test_that("COMPARE: a backslash is one character, trailing blanks are ignored", {
  expect_identical(sas_fn_compare("a\\b", c("a\\b  ", "a\\c")), c(0, -3))
})
