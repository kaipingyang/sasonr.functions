skip_utf8 <- function() skip_if_not(isTRUE(l10n_info()[["UTF-8"]]))

hex <- function(x) paste(toupper(as.character(charToRaw(x))), collapse = "")
e1 <- "\u00e9" # one character, two bytes
hotel <- "\u00e9t\u00e9 \u00e0 l''h\u00f4tel" # SAS literal text (doubled quote)
s17 <- "été à l'hôtel"
s20 <- paste0(s17, "   ")
uni <- "Ünïcödé" # 11 bytes
euro <- "€" # 3 bytes
clef <- "\U0001d11e" # 4 bytes
a_ <- "à"
o_ <- "ô"
ae <- "ä"
E1 <- "É"

test_that("a colon comparison truncates to the shorter value in bytes", {
  skip_utf8()
  expect_equal(sas_eq("\u00e9t\u00e9", "\u00e9", colon = TRUE), 1)
  expect_equal(sas_eq("\u00e9a", "\u00e0", colon = TRUE), 0)
  # the prefix may end inside a character: 'a' C3 against 'ab'
  expect_equal(sas_gt("a\u00e9", "ab", colon = TRUE), 1)
  expect_equal(sas_eq("abc", "ab", colon = TRUE), 1)
})

test_that("INDEX, INDEXW, FIND and FINDW return byte positions", {
  skip_utf8()
  expect_identical(sas_fn_index(s17, a_), 7)
  expect_identical(sas_fn_index(s17, paste0("h", o_, "tel")), 12)
  expect_identical(sas_fn_index(uni, "ö"), 7)
  expect_identical(sas_fn_index(paste0("a", euro, "b"), "b"), 5)
  expect_identical(sas_fn_index(paste0("a", clef, "b"), "b"), 6)
  expect_identical(sas_fn_indexw(s17, a_), 7)
  expect_identical(sas_fn_indexw(s17, paste0("l'h", o_, "tel")), 10)
  expect_identical(sas_fn_find(s17, paste0("h", o_, "tel")), 12)
  # the I modifier folds ASCII letters only; the start counts bytes
  expect_identical(sas_fn_find(s17, "HÔTEL", "i"), 0)
  expect_identical(sas_fn_find(s17, e1, 2), 4)
  expect_identical(sas_fn_findw(s17, paste0("h", o_, "tel"), " '"), 12)
  expect_identical(sas_fn_findw(s17, a_), 7)
  expect_identical(sas_fn_findw(s17, a_, " ", "e"), 2)
})

test_that("INDEXC, FINDC and VERIFY take the character list as a set of bytes", {
  skip_utf8()
  expect_identical(sas_fn_indexc(s17, o_), 1)
  expect_identical(sas_fn_indexc(paste0("ab", ae), e1), 3)
  expect_identical(sas_fn_findc(s17, o_), 1)
  expect_identical(sas_fn_findc(s17, o_, "k"), 2)
  expect_identical(sas_fn_findc(paste0("ab", ae), e1), 3)
  expect_identical(sas_fn_findc(s17, e1, 2), 2)
  expect_identical(sas_fn_verify(s17, paste0(e1, "t", e1)), 6)
  expect_identical(sas_fn_verify(paste0(e1, "a"), e1), 3)
  expect_identical(sas_fn_verify(ae, e1), 2)
  expect_identical(sas_fn_verify(paste0(euro, "x"), euro), 4)
})

test_that("class modifiers recognise ASCII characters only", {
  skip_utf8()
  expect_identical(sas_fn_findc(paste0("1", e1), "", "a"), 0)
  expect_identical(sas_fn_findc(paste0("1", e1, "a"), "", "a"), 4)
  expect_identical(sas_fn_findc(paste0("1", E1), "x", "u"), 0)
  expect_identical(sas_fn_findc(paste0(e1, "1"), "x", "d"), 3)
})

test_that("ANY* and NOT* classify characters and return byte positions", {
  skip_utf8()
  expect_identical(sas_fn_anyalpha(paste0("1", e1)), 2)
  expect_identical(sas_fn_notalpha(paste0(e1, "a")), 0)
  expect_identical(sas_fn_notalpha(paste0("a", e1, "1")), 4)
  expect_identical(sas_fn_anyupper(paste0("a", E1)), 2)
  expect_identical(sas_fn_anylower(paste0("1", e1)), 2)
  expect_identical(sas_fn_notupper(paste0(E1, "Ü", "a")), 5)
  expect_identical(sas_fn_anydigit(paste0(e1, "1")), 3)
  expect_identical(sas_fn_anyalnum(paste0("-", e1)), 2)
  expect_identical(sas_fn_notalnum(paste0(e1, "-")), 3)
  expect_identical(sas_fn_anypunct(paste0("a", euro)), 0)
  expect_identical(sas_fn_anyspace(paste0(e1, " ", e1)), 3)
  expect_identical(sas_fn_anypunct(paste0("a", clef)), 0)
  expect_identical(sas_fn_notalpha(paste0("a", clef)), 2)
})

test_that("the start of ANY* and NOT* counts bytes", {
  skip_utf8()
  expect_identical(sas_fn_anyalpha(paste0(e1, e1, "1a"), 3), 3)
  # a start on a later byte of a character starts at the next character
  expect_identical(sas_fn_anyalpha(paste0(e1, "1"), 2), 0)
  expect_identical(sas_fn_anyalpha(paste0("1", e1, "2", e1), 3), 5)
  expect_identical(sas_fn_notalpha(paste0(e1, e1, e1, "1"), 2), 7)
  expect_identical(sas_fn_notalpha(paste0(e1, e1, "1a"), 3), 5)
  expect_identical(sas_fn_anyupper(paste0(E1, E1, "aA"), 3), 3)
  # backward: the character that holds the start byte
  expect_identical(sas_fn_anyalpha(paste0("a1", e1, e1), -4), 3)
  expect_identical(sas_fn_anyalpha(paste0("12345", e1), -6), 6)
  # characters whose class is not known fail loud
  expect_error(sas_fn_anyalpha(intToUtf8(0x101)), class = "sasonr_unsupported")
  expect_error(sas_fn_anyspace(paste0("a", intToUtf8(0x1D11E))), class = "sasonr_unsupported")
})

test_that("ANY* and NOT* follow the class of every tabulated character", {
  skip_utf8()
  tab <- utils::read.csv(test_path("fixtures", "any_classes.csv"))
  fns <- c(
    alpha = "alpha",
    upper = "upper",
    lower = "lower",
    punct = "punct",
    space = "space",
    alnum = "alnum",
    digit = "digit",
    print = "print"
  )
  # one call per character (the one-value path), one expectation per class
  chs <- intToUtf8(tab$cp, multiple = TRUE)
  cps <- sprintf("U+%04X", tab$cp)
  for (col in names(fns)) {
    any_f <- getExportedValue("sasonr.functions", paste0("sas_fn_any", fns[[col]]))
    not_f <- getExportedValue("sasonr.functions", paste0("sas_fn_not", fns[[col]]))
    got_any <- vapply(chs, function(ch) lenient(any_f(ch)), 0, USE.NAMES = FALSE)
    got_not <- vapply(chs, function(ch) lenient(not_f(ch)), 0, USE.NAMES = FALSE)
    expect_identical(
      stats::setNames(got_any, cps),
      stats::setNames(as.numeric(tab[[col]]), cps),
      info = col
    )
    expect_identical(
      stats::setNames(got_not, cps),
      stats::setNames(as.numeric(1 - tab[[col]]), cps),
      info = col
    )
  }
  expect_identical(nrow(tab), 101L)
  # the multiplication sign is neither a letter nor punctuation; the micro sign is a lower case letter
  expect_identical(sas_fn_anyalpha(paste0("1", intToUtf8(0xD7))), 0)
  expect_identical(sas_fn_anypunct(paste0("1", intToUtf8(0xD7))), 0)
  expect_identical(sas_fn_anylower(paste0("1", intToUtf8(0xB5))), 2)
  # positions count bytes: the no-break space is a space and starts at byte 4
  expect_identical(sas_fn_anyspace(paste0("a", e1, intToUtf8(0xA0))), 4)
  expect_identical(lenient(sas_fn_notprint(paste0("ab", intToUtf8(0xAD)))), 3)
  expect_identical(sas_fn_anyalpha(paste0("12", intToUtf8(0x4E2D))), 3)
})

test_that("COUNT, COUNTC and COUNTW count bytes", {
  skip_utf8()
  expect_identical(sas_fn_count(s17, e1), 2)
  expect_identical(sas_fn_count(strrep(e1, 3), paste0(e1, e1)), 1)
  expect_identical(sas_fn_count(s17, E1, "i"), 0)
  expect_identical(sas_fn_countc(s17, e1), 6)
  expect_identical(sas_fn_countc(paste0("a", ae), e1), 1)
  expect_identical(sas_fn_countc(s17, "", "a"), 6)
  expect_identical(sas_fn_countc(s17, NULL, "a"), 6)
  expect_identical(sas_fn_countc("ab1", NULL, "a"), 2)
  expect_identical(sas_fn_countc(paste0("a", euro, "b"), euro), 3)
  expect_identical(sas_fn_countc(s20, e1, "v"), 14)
  expect_identical(sas_fn_countw(s17), 3)
  expect_identical(sas_fn_countw(paste0("a", euro, "b", euro, "c"), euro), 3)
  expect_identical(sas_fn_countw(s17, e1), 4)
})

test_that("SCAN takes the delimiters as a set of bytes", {
  skip_utf8()
  expect_identical(sas_fn_scan(s17, 2, "'"), paste0("h", o_, "tel"))
  expect_identical(sas_fn_scan(s17, 2), a_)
  expect_identical(sas_fn_scan(s17, -1), paste0("l'h", o_, "tel"))
  expect_identical(sas_fn_scan(s17, 1, e1), "t")
  expect_identical(sas_fn_scan(paste0("a", euro, "b", euro, "c"), 2, euro), "b")
  # a word that starts with a later byte of a character (AF 63)
  expect_error(sas_fn_scan(uni, 2, "ö"), class = "sasonr_unsupported")
})

test_that("SUBSTRN counts bytes; a cut inside a character fails loud", {
  skip_utf8()
  expect_identical(hex(sas_fn_substrn(s17, 4, 3)), "C3A920")
  expect_identical(sas_fn_substrn(s17, 0, 3), e1)
  expect_identical(sas_fn_substrn(s17, 15, 10), "tel")
  expect_error(sas_fn_substrn(s17, 2, 1), class = "sasonr_unsupported")
  expect_error(sas_fn_substrn(paste0("a", euro, "b"), 2, 2), class = "sasonr_unsupported")
})

test_that("LEFT, RIGHT, TRIM, STRIP and COMPBL pad and trim by bytes", {
  skip_utf8()
  x <- paste0("  ", e1, e1, "  ")
  expect_identical(hex(sas_fn_left(x)), "C3A9C3A920202020")
  expect_identical(hex(sas_fn_right(x)), "20202020C3A9C3A9")
  expect_identical(hex(sas_fn_trim(x)), "2020C3A9C3A9")
  expect_identical(sas_fn_strip(x), paste0(e1, e1))
  expect_identical(sas_fn_compbl(paste0(e1, "  ", a_, "   l")), paste0(e1, " ", a_, " l"))
})

test_that("COMPRESS and TRANSLATE work on bytes; a broken character fails loud", {
  skip_utf8()
  expect_identical(sas_fn_compress(s17), paste0(e1, "t", e1, a_, "l'h", o_, "tel"))
  expect_identical(hex(sas_fn_compress(s17, NULL, "a")), "C3A9C3A920C3A02027C3B4")
  expect_identical(sas_fn_compress(s17, NULL, "ka"), "tlhtel")
  expect_identical(sas_fn_compress(paste0("a", euro, "b"), euro), "ab")
  expect_identical(sas_fn_compress(s17, NULL, "p"), paste0(e1, "t", e1, " ", a_, " lh", o_, "tel"))
  expect_error(sas_fn_compress(s17, e1), class = "sasonr_unsupported")
  expect_error(sas_fn_compress(paste0("a", ae), e1), class = "sasonr_unsupported")
  expect_error(sas_fn_translate(s17, "x", e1), class = "sasonr_unsupported")
  expect_error(sas_fn_translate(paste0("a", ae), "b", e1), class = "sasonr_unsupported")
})

test_that("TRANWRD and TRANSTRN replace byte strings", {
  skip_utf8()
  expect_identical(sas_fn_tranwrd(s17, e1, "e"), paste0("ete ", a_, " l'h", o_, "tel"))
  expect_identical(
    sas_fn_tranwrd(s17, paste0("h", o_, "tel"), "inn"),
    paste0(e1, "t", e1, " ", a_, " l'inn")
  )
  expect_identical(
    sas_fn_transtrn(s17, a_, euro),
    paste0(e1, "t", e1, " ", euro, " l'h", o_, "tel")
  )
})

test_that("REVERSE fails loud and REPEAT repeats bytes", {
  skip_utf8()
  expect_error(sas_fn_reverse(paste0("a", e1)), class = "sasonr_unsupported")
  expect_identical(sas_fn_repeat(e1, 2), strrep(e1, 3))
  expect_identical(sas_fn_repeat(euro, 1), strrep(euro, 2))
})
