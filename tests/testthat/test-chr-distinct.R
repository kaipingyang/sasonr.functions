# Fixed expectations for the character helpers with a distinct-value fast
# branch. Large repeated ASCII vectors take the branch; short, wide and
# attribute-bearing vectors take the per-value fallback. The expected values
# are literals.

test_that("chr_rtrim returns fixed values", {
  expect_identical(
    sasonr.functions:::chr_rtrim(c(
      "ABC  ",
      "ABC",
      "",
      " ",
      "  a b  ",
      "a\001",
      "a\001 ",
      NA_character_
    )),
    c("ABC", "ABC", "", "", "  a b", "a\001", "a\001", NA_character_)
  )
  expect_identical(
    sasonr.functions:::chr_rtrim(c(a = "a  ", b = "b  ")),
    c(a = "a", b = "b")
  )
  expect_identical(
    sasonr.functions:::chr_rtrim(c("\u00e9t\u00e9  ", "a  ", "  z")),
    c("\u00e9t\u00e9", "a", "  z")
  )
  latin <- iconv("caf\u00e9  ", "UTF-8", "latin1")
  expect_identical(sasonr.functions:::chr_rtrim(latin), "caf\u00e9")
  expect_identical(Encoding(sasonr.functions:::chr_rtrim(latin)), "UTF-8")

  big <- rep(c("ab  ", "c   ", "    ", "", NA_character_, " d "), 10)
  expect_identical(
    sasonr.functions:::chr_rtrim(big),
    rep(c("ab", "c", "", "", NA_character_, " d"), 10)
  )
})

test_that("chr_rtrim keeps blanks before a final line feed", {
  lf <- paste0("k", 1:40, "  \n")
  expect_identical(sasonr.functions:::chr_rtrim(lf), lf)
  expect_identical(
    sasonr.functions:::chr_rtrim(c(lf, "a  ")),
    c(lf, "a")
  )
  expect_identical(
    sasonr.functions:::chr_cmp(lf[[1L]], paste0("k1", "\n")),
    1L
  )
})

test_that("chr_wide and chr_bytes handle encodings and missing values", {
  x <- c("abc", "\u00e9", "\u00e9t\u00e9", "", NA_character_)
  expect_identical(
    sasonr.functions:::chr_wide(x),
    c(FALSE, TRUE, TRUE, FALSE, FALSE)
  )
  expect_identical(
    sasonr.functions:::chr_bytes(x),
    c(3L, 2L, 5L, 0L, NA_integer_)
  )

  latin <- c(iconv("caf\u00e9", "UTF-8", "latin1"), "abc", NA_character_)
  expect_identical(
    sasonr.functions:::chr_wide(latin),
    c(TRUE, FALSE, FALSE)
  )
  expect_identical(
    sasonr.functions:::chr_bytes(latin),
    c(5L, 3L, NA_integer_)
  )
})

test_that("sas_as_char pads and cuts with fixed values", {
  expect_identical(
    sas_as_char(c("ab", "abcd", "", NA_character_), 4),
    c("ab  ", "abcd", "    ", "    ")
  )
  expect_identical(
    sas_as_char(c("\u00e9t\u00e9", "a"), 5),
    c("\u00e9t\u00e9", "a    ")
  )
  x <- rep(c("ab", "c", "", NA_character_), 15)
  expect_identical(
    sas_as_char(x, 4),
    rep(c("ab  ", "c   ", "    ", "    "), 15)
  )
  y <- structure(c("ab  ", "c   "), label = "L", class = "foo")
  expect_identical(sas_as_char(y, 4), c("ab  ", "c   "))
})

test_that("chr_cmp compares with fixed blank-padded values", {
  x <- c("", " ", "a", "a ", "a\001", "a\001 ", "ab", "b", "A", "\u00e9")
  expect_identical(
    sasonr.functions:::chr_cmp(x, "a"),
    c(-1L, -1L, 0L, 0L, -1L, -1L, 1L, 1L, -1L, 1L)
  )
  expect_identical(
    sasonr.functions:::chr_cmp(
      c("a", "a ", "a\001", "ab", ""),
      c("a ", "a", "a", "a", " ")
    ),
    c(0L, 0L, -1L, 1L, 0L)
  )
})

test_that("chr_bytes_set returns fixed byte counts", {
  expect_identical(
    sasonr.functions:::chr_bytes_set(c("a", "bb", "ccc", "", NA_character_)),
    c(1L, 2L, 3L, 0L, NA_integer_)
  )
  x <- rep(c("a", "bb", "ccc", "\u00e9", NA_character_), 10)
  expect_identical(
    sasonr.functions:::chr_bytes_set(x),
    rep(c(1L, 2L, 3L, 2L, NA_integer_), 10)
  )
})
