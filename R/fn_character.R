# Character functions -------------------------------------------------------

#' SAS `SUBSTRN(string, position <, length>)`
#'
#' Extracts a substring (zero-length results allowed). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format.
#' @param pos Starting position; may be 0, negative or beyond the end, in which case only the part of the requested range inside the string is returned (no note).
#' @param len Optional number of characters; when omitted the rest of the string is returned. Lengths running past the end are cut without a note.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_substrn.R
#' @family character functions
#' @name sas_fn_substrn
NULL

#' @export
sas_fn_substrn <- function(x, pos, len = NULL, .at = NULL) {
  if (chr_any_wide(x)) {
    return(chr_bytes_call("substrn", sys.function(), list(x, pos, len), chr = TRUE))
  }
  x <- if (is.numeric(x)) strip_both(fmt_best(x, 12L)) else x
  has_len <- !is.null(len)
  a <- recycle_n(x, pos, if (has_len) len else NA_real_)
  s <- a[[1]]
  p <- a[[2]]
  l <- a[[3]]
  out <- character(length(s))
  # a missing position or length gives an empty result, as does a length of 0
  # or less; the result is the part of positions p .. p + l - 1 inside the value
  ok <- !is.na(p)
  if (has_len) {
    ok <- ok & !is.na(l)
  }
  i <- which(ok)
  p <- trunc(p[i])
  n <- nchar(s[i])
  e <- if (has_len) p + trunc(l[i]) - 1 else n
  keep <- if (has_len) l[i] > 0 else rep(TRUE, length(i))
  b <- pmax(1, p)
  e <- pmin(e, n)
  keep <- keep & e >= b
  # a missing value has no length: R's error, as in the row-wise code
  if (anyNA(keep)) {
    stop("missing value where TRUE/FALSE needed", call. = FALSE)
  }
  i <- i[keep]
  out[i] <- substr(s[i], b[keep], e[keep])
  out
}

#' SAS `CHAR(string, position)`
#'
#' Single character at a position. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format.
#' @param pos Numeric position of the character to return. A position below 1, beyond the end of the string, or missing gives a blank result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_char.R
#' @family character functions
#' @name sas_fn_char
NULL

#' @export
sas_fn_char <- function(x, pos, .at = NULL) {
  a <- recycle_n(auto_num_to_chr(x), pos)
  s <- a[[1]]
  # the character at the whole part of the position, a blank when the
  # position itself is outside the value (CHAR('abc', 3.7) is a blank)
  p <- trunc(a[[2]])
  out <- rep(" ", length(s))
  inside <- !is.na(p) & p >= 1 & a[[2]] <= nchar(s)
  # a missing value has no length: R's error, as in the row-wise code
  if (anyNA(inside)) {
    stop("missing value where TRUE/FALSE needed", call. = FALSE)
  }
  i <- which(inside)
  out[i] <- substr(s[i], p[i], p[i])
  out
}
#' SAS `FIRST(string)`
#'
#' First character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Its first character is returned, even if it is a blank.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_first.R
#' @family character functions
#' @name sas_fn_first
NULL

#' @export
sas_fn_first <- function(x, .at = NULL) {
  x <- auto_num_to_chr(x)
  out <- substr(x, 1L, 1L)
  out[!nzchar(out)] <- " "
  out
}

#' SAS `COMPBL(source)`
#'
#' Compresses runs of blanks to one blank. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Each run of two or more blanks is replaced by one blank.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_compbl.R
#' @family character functions
#' @name sas_fn_compbl
NULL

#' @export
sas_fn_compbl <- function(x, .at = NULL) {
  if (chr_any_wide(x)) {
    return(chr_bytes_call("compbl", sys.function(), list(x), chr = TRUE))
  }
  gsub(" {2,}", " ", auto_num_to_chr(x))
}

#' SAS `COMPRESS(source <, characters> <, modifiers>)`
#'
#' Removes characters from a string. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format.
#' @param chars Optional character list; each character is removed (or kept with modifier k). When both `chars` and `mods` are omitted, blanks are removed.
#' @param mods Optional modifier string. k keeps the listed characters instead of removing them; i ignores case; t trims trailing blanks first; a adds letters, d digits, l lowercase letters, u uppercase letters, s whitespace, p punctuation, n letters, digits and underscore, f letters and underscore, x hexadecimal digits, c control characters, h horizontal tab to the list.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_compress.R
#' @family character functions
#' @name sas_fn_compress
NULL

#' @export
sas_fn_compress <- function(x, chars = NULL, mods = NULL, .at = NULL) {
  if (chr_any_wide(x, chars, mods)) {
    return(chr_bytes_call("compress", sys.function(), list(x, chars, mods), chr = TRUE))
  }
  x <- auto_num_to_chr(x)
  if (is.null(chars) && is.null(mods)) {
    return(gsub(" ", "", x, fixed = TRUE))
  }
  one <- function(a) is.null(a) || (is.character(a) && length(a) == 1L && !is.na(a))
  if (
    length(x) > 1L &&
      is.character(x) &&
      one(chars) &&
      one(mods) &&
      all(validUTF8(c(x, chars, mods)))
  ) {
    return(compress_vec(x, chars %||% "", mods %||% ""))
  }
  compress_chars(x, chars, mods)
}

# COMPRESS with one character list and one modifier string for all values: the
# set is built once (as in compress_chars()) and removed, or kept (K), with
# one stringr call.  Missing values go through compress_chars().
compress_vec <- function(x, cs, md) {
  md <- ascii_lower(md)
  # T trims the trailing blanks of the character list too
  if (grepl("t", md, fixed = TRUE)) {
    cs <- chr_rtrim(cs)
  }
  set <- c(chars_of(cs), class_chars(md))
  if (grepl("i", md, fixed = TRUE)) {
    set <- unique(c(set, ascii_upper(set), ascii_lower(set)))
  }
  set <- unique(set)
  keep <- grepl("k", md, fixed = TRUE)
  s <- x
  na <- is.na(s)
  if (grepl("t", md, fixed = TRUE)) {
    s[!na] <- chr_rtrim(s[!na])
  }
  out <- s
  if (length(set) > 0L) {
    cp <- utf8ToInt(paste(set, collapse = ""))
    esc <- ifelse(cp <= 0xFFFFL, sprintf("\\u%04X", cp), sprintf("\\U%08X", cp))
    cls <- paste0("[", if (keep) "^", paste0(esc, collapse = ""), "]")
    out[!na] <- stringi::stri_replace_all_charclass(s[!na], cls, "")
  } else if (keep) {
    out[!na] <- ""
  }
  if (any(na)) {
    out[na] <- compress_chars(x[na], cs, md)
  }
  attributes(out) <- NULL
  out
}

# COMPRESS with a character list and modifiers per row: every value is split
# into its characters (chr_chars()); a character is removed when it is in the
# set of its row (chr_in_set(): the list and the classes of the modifiers, I:
# either case), or kept when K; T removes trailing blanks first.  A missing
# value is one character, written "NA", that is in the set only of a missing
# list.
compress_chars <- function(x, chars, mods) {
  a <- recycle_n(x, chars %||% "", mods %||% "")
  n <- length(a[[1]])
  if (n == 0L) {
    return(character())
  }
  s <- a[[1]]
  cs <- a[[2]]
  if (!is.character(cs)) {
    stop("non-character argument", call. = FALSE)
  }
  md <- ascii_lower(a[[3]])
  md[is.na(md)] <- ""
  tm <- grepl("t", md, fixed = TRUE)
  # the value is split into characters: text only, unless T trims (and so
  # converts) it first
  if (!is.character(s)) {
    if (!all(tm)) {
      stop("non-character argument", call. = FALSE)
    }
    s <- as.character(s)
  }
  s[tm] <- chr_rtrim(s[tm])
  # T trims the trailing blanks of the character list too
  cs[tm & !is.na(cs)] <- chr_rtrim(cs[tm & !is.na(cs)])
  ch <- chr_chars(s)
  hit <- chr_in_set(ch, chr_chars(cs), md, grepl("i", md, fixed = TRUE))
  keep <- xor(!hit, grepl("k", md, fixed = TRUE)[ch$row])
  chr_join(chr_text(ch$cp[keep]), ch$row[keep], n)
}

# The text of code points (chr_chars()): one character each, "NA" for the
# character of a missing value (as paste() writes it).
chr_text <- function(cp) {
  out <- rep("NA", length(cp))
  ok <- which(cp >= 0L)
  out[ok] <- intToUtf8(cp[ok], multiple = TRUE)
  out
}

# Join the characters `chars` of rows `row` (non-decreasing) into one value
# per row; rows without characters are empty.
chr_join <- function(chars, row, n) {
  out <- character(n)
  if (length(chars)) {
    out[unique(row)] <- stringi::stri_join_list(split(chars, row), sep = "")
  }
  out
}
#' SAS `FIND(string, substring <, modifiers> <, start>)`
#'
#' Position of a substring. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the string searched.
#' @param sub Character substring to find. A zero-length substring gives 0.
#' @param a3 Either the modifiers (if character) or the start position (if numeric); the two may be given in either order. Modifiers: i ignores case; t removes trailing blanks from both `string` and `substring`. Start: a positive value searches rightwards from that position, a negative value searches leftwards from position |start|, 0 gives 0; default 1.
#' @param a4 Either the modifiers (if character) or the start position (if numeric); the two may be given in either order. Modifiers: i ignores case; t removes trailing blanks from both `string` and `substring`. Start: a positive value searches rightwards from that position, a negative value searches leftwards from position |start|, 0 gives 0; default 1.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_find.R
#' @family character functions
#' @name sas_fn_find
NULL

#' @export
sas_fn_find <- function(x, sub, a3 = NULL, a4 = NULL, .at = NULL) {
  if (chr_any_wide(x, sub, a3, a4)) {
    return(chr_bytes_call("find", sys.function(), list(x, sub, a3, a4)))
  }
  mods <- if (is.character(a3)) {
    a3
  } else if (is.character(a4)) {
    a4
  } else {
    ""
  }
  start <- if (is.numeric(a3)) {
    a3
  } else if (is.numeric(a4)) {
    a4
  } else {
    1
  }
  find_vec(auto_num_to_chr(x), auto_num_to_chr(sub), mods, start)
}

# FIND, all rows at once: the T and I modifiers per row, then one fixed search
# from the start position (stringi), or for a negative start the last of the
# non-overlapping matches that starts at or before position -start.  A missing
# value (only from R code) behaves as in the row-wise code: a missing result
# for a backward search, an error for a forward search; a missing substring
# is an invalid pattern.
find_vec <- function(s, sub, mods, start) {
  a <- recycle_n(s, sub, mods, start)
  s <- a[[1]]
  sub <- a[[2]]
  md <- ascii_lower(a[[3]])
  st <- as.double(a[[4]])
  out <- numeric(length(s))
  if (length(s) == 0L) {
    return(out)
  }
  tm <- grepl("t", md, fixed = TRUE)
  if (any(tm)) {
    s[tm] <- chr_rtrim(s[tm])
    sub[tm] <- chr_rtrim(sub[tm])
  }
  im <- grepl("i", md, fixed = TRUE)
  if (any(im)) {
    s[im] <- ascii_lower(s[im])
    sub[im] <- ascii_lower(sub[im])
  }
  st[is.na(st)] <- 1
  st <- trunc(st)
  n <- nchar(s)
  live <- nzchar(sub) & st != 0
  na <- is.na(s) | is.na(sub)
  # (a missing value has no length: every forward search reaches it)
  reach <- live & ((st > 0 & (is.na(n) | st <= n)) | st < 0)
  ev <- which(reach & (is.na(sub) | (is.na(s) & st > 0)))
  if (length(ev)) {
    if (is.na(sub[ev[1]])) {
      stop("invalid 'pattern' argument", call. = FALSE)
    }
    stop("missing value where TRUE/FALSE needed", call. = FALSE)
  }
  out[live & na & st < 0] <- NA_real_
  live <- live & !na
  fw <- which(live & st > 0 & st <= n)
  if (length(fw)) {
    k <- stringi::stri_locate_first_fixed(substring(s[fw], st[fw]), sub[fw])[, 1L]
    out[fw] <- ifelse(is.na(k), 0, k + st[fw] - 1)
  }
  bw <- which(live & st < 0)
  if (length(bw)) {
    lim <- pmin(-st[bw], n[bw])
    m <- stringi::stri_locate_all_fixed(s[bw], sub[bw])
    hits <- chr_match_starts(m)
    keep <- !is.na(hits$start) & hits$start <= lim[hits$row]
    h <- hits$start[keep]
    r <- hits$row[keep]
    last <- !duplicated(r, fromLast = TRUE)
    out[bw[r[last]]] <- h[last]
  }
  out
}

# The start positions of a list of match matrices (stringi's stri_locate_all_*):
# list(row, start), in order; a value without a match gives one missing start.
chr_match_starts <- function(m) {
  len <- lengths(m) %/% 2L
  v <- unlist(m, use.names = FALSE)
  id <- rep.int(seq_along(m), 2L * len)
  k <- sequence(2L * len)
  first <- k <= len[id]
  list(row = id[first], start = as.numeric(v[first]))
}

#' SAS `FINDC(string <, characters> <, modifiers> <, start>)`
#'
#' Position of a character from a list. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the string searched.
#' @param chars Character string; each character is a separate item of the list (order does not matter). Default blank (no characters, so only modifier classes are used).
#' @param a3 Either the modifiers (if character) or the start position (if numeric); the two may be given in either order. Modifiers: i ignores case; k (or v) searches for characters NOT in the list; b searches from right to left; t trims trailing blanks; o processes modifiers and characters only once; a, d, l, u, s, p, n, f, x, c, h add letters, digits, lowercase, uppercase, whitespace, punctuation, name characters, name-start characters, hexadecimal digits, control characters or tabs to the list. Start: a positive value searches rightwards from that position, a negative value searches leftwards from position |start|.
#' @param a4 Either the modifiers (if character) or the start position (if numeric); the two may be given in either order. Modifiers: i ignores case; k (or v) searches for characters NOT in the list; b searches from right to left; t trims trailing blanks; o processes modifiers and characters only once; a, d, l, u, s, p, n, f, x, c, h add letters, digits, lowercase, uppercase, whitespace, punctuation, name characters, name-start characters, hexadecimal digits, control characters or tabs to the list. Start: a positive value searches rightwards from that position, a negative value searches leftwards from position |start|.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_findc.R
#' @family character functions
#' @name sas_fn_findc
NULL

#' @export
sas_fn_findc <- function(x, chars = "", a3 = NULL, a4 = NULL, .at = NULL) {
  if (chr_any_wide(x, chars, a3, a4)) {
    return(chr_bytes_call("findc", sys.function(), list(x, chars, a3, a4)))
  }
  mods <- if (is.character(a3)) {
    a3
  } else if (is.character(a4)) {
    a4
  } else {
    ""
  }
  start <- if (is.numeric(a3)) {
    a3
  } else if (is.numeric(a4)) {
    a4
  } else {
    NA_real_
  }
  findc_vec(auto_num_to_chr(x), chars, mods, start)
}

# FINDC, all rows at once.  Every value and character list is split into its
# characters (chr_chars()); a character is in the set of its row when it is
# one of the characters of the list or of a class named by the modifiers (I:
# either case).  K or V searches for the characters not in the set; B (with
# no start) searches backward from the end.  A missing value is one character
# that matches only a missing character list, as in the row-wise code.
findc_vec <- function(s, cs, mods, start) {
  a <- recycle_n(s, cs, mods, start)
  n <- length(a[[1]])
  out <- numeric(n)
  if (n == 0L) {
    return(out)
  }
  s <- a[[1]]
  cs <- a[[2]]
  md <- ascii_lower(a[[3]])
  md[is.na(md)] <- ""
  st <- as.double(a[[4]])
  tm <- grepl("t", md, fixed = TRUE)
  if (!is.character(cs)) {
    # the row-wise code splits the list into characters: an error unless T
    # (which trims it as text) comes first
    if (!all(tm)) {
      stop("non-character argument", call. = FALSE)
    }
    cs <- as.character(cs)
  }
  if (any(tm)) {
    s[tm] <- chr_rtrim(s[tm])
    cs[tm] <- chr_rtrim(cs[tm])
  }
  fold <- grepl("i", md, fixed = TRUE)
  neg <- grepl("[kv]", md)
  if (chr_one_set_ok(s, cs, md)) {
    len <- nchar(s, "bytes")
    miss <- is.na(st)
    st[miss] <- if (grepl("b", md[1L], fixed = TRUE)) -len[miss] else 1
    cls <- ascii_set_class(cs[1L], md[1L], neg[1L])
    if (is.null(cls)) {
      return(out)
    }
    return(class_pos_ascii(s, NULL, FALSE, trunc(st), cls = cls))
  }
  ch <- chr_chars(s)
  set <- chr_chars(cs)
  row <- ch$row
  hit <- chr_in_set(ch, set, md, fold)
  hit <- xor(hit, neg[row])
  len <- tabulate(row, n)
  miss <- is.na(st)
  st[miss] <- ifelse(grepl("b", md[miss], fixed = TRUE), -len[miss], 1)
  # the whole part of the start position (FINDC('abc', 'b', 2.5) is 2)
  st <- trunc(st)
  pos <- sequence(len)
  srow <- st[row]
  ok <- hit & ((srow > 0 & pos >= srow) | (srow <= 0 & pos <= -srow))
  q <- which(ok)
  fw <- q[srow[q] > 0]
  fw <- fw[!duplicated(row[fw])]
  bw <- q[srow[q] <= 0]
  bw <- bw[!duplicated(row[bw], fromLast = TRUE)]
  out[row[fw]] <- pos[fw]
  out[row[bw]] <- pos[bw]
  out
}

# Is each character (`ch`, chr_chars() of the values) in the set of its row:
# one of the characters of the row's list (`set`, chr_chars() of the lists)
# or of a class named by its modifiers `md` (lower case, no missing values);
# `fold`: per row, case-insensitive (I).  Classes as class_chars().
chr_in_set <- function(ch, set, md, fold) {
  n <- length(md)
  cp <- ch$cp
  row <- ch$row
  fold_cp <- function(v) ifelse(v >= 65L & v <= 90L, v + 32L, v)
  key <- function(r, v) r * 2^22 + v + 1
  set_cp <- ifelse(fold[set$row], fold_cp(set$cp), set$cp)
  in_list <- !is.na(match(key(row, ifelse(fold[row], fold_cp(cp), cp)), key(set$row, set_cp)))
  # the classes named by each distinct modifier string
  um <- unique(md)
  fl <- vapply(chr_class_names, function(l) grepl(l, um, fixed = TRUE), logical(length(um)))
  fl <- matrix(fl, nrow = length(um))
  if (!any(fl)) {
    return(in_list)
  }
  tab <- chr_class_tab()
  mrow <- match(md, um)[row]
  in_class <- function(v) {
    ok <- which(v >= 0L & v < 128L)
    out <- logical(length(v))
    if (length(ok)) {
      out[ok] <- rowSums(tab[v[ok] + 1L, , drop = FALSE] & fl[mrow[ok], , drop = FALSE]) > 0
    }
    out
  }
  swap <- ifelse(cp >= 65L & cp <= 90L, cp + 32L, ifelse(cp >= 97L & cp <= 122L, cp - 32L, cp))
  in_list | in_class(cp) | (fold[row] & in_class(swap))
}

# The class letters of the modifiers and, built once, the table of the ASCII
# characters in each class (128 x 11, as class_chars()).
chr_class_names <- c("a", "u", "l", "d", "s", "h", "p", "n", "f", "x", "c")
chr_class_tab <- local({
  tab <- NULL
  function() {
    if (is.null(tab)) {
      tab <<- vapply(
        chr_class_names,
        function(l) {
          v <- logical(128L)
          v[utf8ToInt(paste(class_chars(l), collapse = "")) + 1L] <- TRUE
          v
        },
        logical(128L)
      )
    }
    tab
  }
})

# INDEXW and FINDW, all rows at once.  The occurrences of the word in each
# value (overlapping, stringi) are the candidates; one is a word when the
# characters before and after it are delimiters (chr_in_set() of the row's
# delimiter list `dlm` and class modifiers `cls`) or the ends of the value.
# `st` (per row) restricts the candidates as FINDW's start position does (a
# negative start searches backward); `ecount`: the result is the number of
# the word (E) instead of its position.  A missing value or word is compared
# as the row-wise code did: where it is compared with a character, the
# comparison is missing and the call stops with R's error.
word_find <- function(s, w, dlm, cls, st, ecount, err) {
  n <- length(s)
  out <- numeric(n)
  if (any(err)) {
    stop("missing value where TRUE/FALSE needed", call. = FALSE)
  }
  k <- nchar(w)
  # Fast path when E (word-count output) is not used and delimiter/class are
  # uniform ASCII across rows: locate candidate word occurrences first and
  # check only the single byte immediately before and after each candidate
  # against a 128-entry ASCII lookup table (avoiding chr_chars() on all rows).
  if (
    !any(ecount) &&
      !anyNA(s) &&
      !anyNA(w) &&
      !anyNA(dlm) &&
      length(kit::funique(dlm)) == 1L &&
      length(kit::funique(cls)) == 1L &&
      all(stringi::stri_enc_isascii(s)) &&
      all(stringi::stri_enc_isascii(w)) &&
      stringi::stri_enc_isascii(dlm[1L])
  ) {
    len <- nchar(s, type = "bytes")
    ok <- which(k > 0L & k <= len)
    if (!length(ok)) {
      return(out)
    }
    dset <- unique(c(chars_of(dlm[1L]), class_chars(cls[1L])))
    dtab <- logical(128L)
    if (length(dset)) {
      cp <- utf8ToInt(paste(dset, collapse = ""))
      cp <- cp[cp >= 0L & cp < 128L]
      dtab[cp + 1L] <- TRUE
    }
    loc <- stringi::stri_locate_all_fixed(s[ok], w[ok], overlap = TRUE)
    cnt <- lengths(loc) %/% 2L
    flat <- unlist(loc, use.names = FALSE)
    start <- flat[rep.int(cumsum(2L * cnt) - 2L * cnt, cnt) + sequence(cnt)]
    crow <- rep.int(ok, cnt)
    keep <- !is.na(start)
    if (!any(keep)) {
      return(out)
    }
    start <- start[keep]
    crow <- crow[keep]
    end <- start + k[crow] - 1L
    stc <- st[crow]
    inrange <- ifelse(stc < 0, end <= -stc, start >= pmax(1, stc))
    if (!any(inrange)) {
      return(out)
    }
    start <- start[inrange]
    end <- end[inrange]
    crow <- crow[inrange]
    stc <- stc[inrange]
    sc <- s[crow]
    before <- start == 1L
    need_b <- which(!before)
    if (length(need_b)) {
      bb <- as.integer(charToRaw(paste0(
        substr(sc[need_b], start[need_b] - 1L, start[need_b] - 1L),
        collapse = ""
      )))
      before[need_b] <- dtab[bb + 1L]
    }
    after <- end == len[crow]
    need_a <- which(before & !after)
    if (length(need_a)) {
      ba <- as.integer(charToRaw(paste0(
        substr(sc[need_a], end[need_a] + 1L, end[need_a] + 1L),
        collapse = ""
      )))
      after[need_a] <- dtab[ba + 1L]
    }
    v <- which(before & after)
    if (!length(v)) {
      return(out)
    }
    back <- stc[v] < 0
    fw <- v[!back][!duplicated(crow[v[!back]])]
    bw <- v[back][!duplicated(crow[v[back]], fromLast = TRUE)]
    hit <- c(fw, bw)
    out[crow[hit]] <- start[hit]
    return(out)
  }
  ch <- chr_chars(s)
  len <- tabulate(ch$row, n)
  base <- cumsum(len) - len
  isd <- chr_in_set(ch, chr_chars(dlm), cls, logical(n))
  ok <- which(!is.na(s) & !is.na(w) & k > 0L & k <= len)
  if (!length(ok)) {
    return(out)
  }
  loc <- stringi::stri_locate_all_fixed(s[ok], w[ok], overlap = TRUE)
  cnt <- lengths(loc) %/% 2L
  # each matrix is stored by column: its starts, then its ends
  flat <- unlist(loc, use.names = FALSE)
  start <- flat[rep.int(cumsum(2L * cnt) - 2L * cnt, cnt) + sequence(cnt)]
  crow <- rep.int(ok, cnt)
  keep <- !is.na(start)
  start <- start[keep]
  crow <- crow[keep]
  end <- start + k[crow] - 1L
  stc <- st[crow]
  inrange <- ifelse(stc < 0, end <= -stc, start >= pmax(1, stc))
  nb <- length(isd)
  before <- start == 1L | isd[pmax(base[crow] + start - 1L, 1L)]
  after <- end == len[crow] | isd[pmin(base[crow] + end + 1L, nb)]
  v <- which(inrange & before & after)
  back <- stc[v] < 0
  fw <- v[!back][!duplicated(crow[v[!back]])]
  bw <- v[back][!duplicated(crow[v[back]], fromLast = TRUE)]
  hit <- c(fw, bw)
  out[crow[hit]] <- start[hit]
  e <- hit[ecount[crow[hit]]]
  if (length(e)) {
    # E: the number of the word counted from the start position in the
    # direction of the search.  Forward: the words that start between the
    # start position and the match (not a word cut by the start position),
    # plus one.  Backward: the words that start between the match and the
    # start position (or the end of the value), not a word cut by it.
    pos <- sequence(len)
    ws <- !isd & (pos == 1L | c(TRUE, isd[-nb]))
    cw <- c(0, cumsum(ws))
    g <- base[crow[e]]
    se <- st[crow[e]]
    m <- start[e]
    a <- pmax(se, 1)
    fwd <- ifelse(
      a >= m,
      1,
      cw[pmin(g + m, nb + 1L)] - cw[pmin(g + a, nb + 1L)] + 1
    )
    lim <- pmin(-se, len[crow[e]])
    # (a word cut by the start position does not count)
    li <- pmax(lim, 1)
    cutw <- lim >= 1 & lim < len[crow[e]] & !isd[pmax(g + li, 1L)] & !isd[pmin(g + li + 1L, nb)]
    bwd <- cw[pmax(pmin(g + lim + 1L, nb + 1L), 1L)] - cw[g + m] - cutw
    out[crow[e]] <- ifelse(se < 0, bwd, fwd)
  }
  out
}

#' SAS `INDEXW(source, excerpt <, delimiters>)`
#'
#' Position of a word. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the source searched.
#' @param word Character word to find; leading and trailing blanks are ignored. It must be delimited on both sides by delimiters or the string ends.
#' @param dlm Optional delimiter characters, default blank.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_indexw.R
#' @family character functions
#' @name sas_fn_indexw
NULL

#' @export
sas_fn_indexw <- function(x, word, dlm = " ", .at = NULL) {
  # delimiters with bytes outside ASCII: not supported
  if (chr_any_wide(dlm)) {
    chr_wide_gate("indexw")
  }
  if (chr_any_wide(x, word)) {
    return(chr_bytes_call("indexw", sys.function(), list(x, word, dlm)))
  }
  a <- recycle_n(auto_num_to_chr(x), word, dlm)
  s <- a[[1]]
  n <- length(s)
  if (n == 0L) {
    return(numeric())
  }
  if (!is.character(s)) {
    stop("non-character argument", call. = FALSE)
  }
  w <- strip_both(a[[2]])
  kw <- nchar(w)
  # a missing value against a one-character word, or a missing word against
  # any character
  err <- (is.na(s) & !is.na(w) & kw == 1L) | (is.na(w) & (is.na(s) | nchar(s) >= 1L))
  d <- a[[3]]
  if (!is.character(d)) {
    # the delimiter list is split into characters only when a match needs
    # it: the first match of a row that is not the whole value
    ok <- which(!is.na(s) & !is.na(w) & kw > 0L)
    first <- stringi::stri_locate_first_fixed(s[ok], w[ok])
    need <- !is.na(first[, 1L]) & !(first[, 1L] == 1L & first[, 2L] == nchar(s[ok]))
    if (any(need) && min(ok[need]) < min(which(err), n + 1L)) {
      stop("non-character argument", call. = FALSE)
    }
    d <- as.character(d)
  }
  word_find(s, w, d, rep("", n), rep(1, n), logical(n), err)
}

#' SAS `FINDW(string, word <, delimiters> <, modifiers> <, start>)`
#'
#' Position (or number) of a word. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the string searched.
#' @param word Character word to find; leading and trailing blanks are ignored. It must be delimited on both sides by delimiters or the string ends.
#' @param dlm Optional delimiter characters. Default: blank ! $ percent-sign & ( ) * + , - . / ; < ^ |.
#' @param a4 Either the modifiers (if character) or the start position (if numeric). Modifiers: i ignores case; e returns the word number instead of the character position; t trims trailing blanks; a, d, l, u, s, p, n, f, x, c, h add the matching character classes to the delimiters; k makes the delimiters the characters NOT listed. Default blank (no modifiers). If numeric, it is the start position (see `a5`).
#' @param a5 Start position (numeric), used when `a4` holds modifiers. A positive value searches rightwards from that position; a negative value searches leftwards from position |start|. Default 1.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_findw.R
#' @family character functions
#' @name sas_fn_findw
NULL

#' @export
sas_fn_findw <- function(x, word, dlm = " !$%&()*+,-./;<^|", a4 = "", a5 = 1, .at = NULL) {
  # delimiters with bytes outside ASCII: not supported
  if (chr_any_wide(dlm)) {
    chr_wide_gate("findw")
  }
  # modifiers other than E with values outside ASCII: not supported
  if (chr_any_wide(x, word) && is.character(a4) && any(grepl("[^eE ]", a4))) {
    chr_wide_gate("findw")
  }
  if (chr_any_wide(x, word)) {
    return(chr_bytes_call("findw", sys.function(), list(x, word, dlm, a4, a5)))
  }
  mods <- if (is.character(a4)) a4 else ""
  start <- if (is.numeric(a4)) a4 else a5
  a <- recycle_n(auto_num_to_chr(x), word, dlm, mods, start)
  s <- a[[1]]
  n <- length(s)
  if (n == 0L) {
    return(numeric())
  }
  md <- ascii_lower(a[[4]])
  md[is.na(md)] <- ""
  fold <- grepl("i", md, fixed = TRUE)
  w <- a[[2]]
  if (!is.character(s)) {
    # I folds (and so converts) the value; otherwise it is split as it is
    if (!all(fold)) {
      stop("non-character argument", call. = FALSE)
    }
    s <- as.character(s)
  }
  s[fold] <- ascii_lower(s[fold])
  w <- ifelse(fold, ascii_lower(w), w)
  w <- strip_both(w)
  # T trims the trailing blanks of the value and of the delimiter list
  tm <- grepl("t", md, fixed = TRUE)
  if (any(tm)) {
    s[tm & !is.na(s)] <- chr_rtrim(s[tm & !is.na(s)])
  }
  st <- as.double(a[[5]])
  st[is.na(st)] <- 1
  st <- trunc(st)
  cls <- gsub("[eiktrb]", "", md)
  k <- nchar(w)
  # the delimiter list is split into characters: text only
  dlm <- a[[3]]
  if (!is.character(dlm)) {
    stop("non-character argument", call. = FALSE)
  }
  if (any(tm)) {
    dlm[tm & !is.na(dlm)] <- chr_rtrim(dlm[tm & !is.na(dlm)])
  }
  # a missing value against a one-character word in the searched range, and
  # a missing word (it has no length) stop the call with R's error
  err <- (is.na(s) & !is.na(w) & k == 1L & ifelse(st < 0, -st >= 1, st <= 1)) | is.na(w)
  word_find(s, w, dlm, cls, st, grepl("e", md, fixed = TRUE), err)
}

#' SAS `VERIFY(source, excerpt-1 <, ..., excerpt-n>)`
#'
#' Position of the first character not in the excerpts. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the source.
#' @param ... One or more character excerpts; the result is the position of the first character of `x` that is in none of them, or 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_verify.R
#' @family character functions
#' @name sas_fn_verify
NULL

#' @export
sas_fn_verify <- function(x, ..., .at = NULL) {
  if (chr_any_wide(x, ...)) {
    return(chr_bytes_call("verify", sys.function(), list(x, ...)))
  }
  dots <- list(...)
  s <- auto_num_to_chr(x)
  # an argument of the set with different values in different rows: the set
  # of each row is made of that row's values
  by_row <- any(vapply(dots, function(a) length(a) > 1L && length(unique(a)) > 1L, TRUE))
  if (by_row) {
    n <- if (length(s)) max(length(s), lengths(dots)) else 0L
    s <- rep_len(s, n)
  } else {
    set <- unique(unlist(lapply(dots, function(a) chars_of(paste(a, collapse = "")))))
  }
  out <- numeric(length(s))
  if (!length(s)) {
    return(out)
  }
  if (!is.character(s)) {
    stop("non-character argument", call. = FALSE)
  }
  # Fast C++ stringi charclass scan for a constant character set on non-NA text
  if (!by_row && !anyNA(s) && all(validUTF8(s))) {
    if (!length(set)) {
      return(as.numeric(nzchar(s)))
    }
    cp <- utf8ToInt(paste(set, collapse = ""))
    esc <- ifelse(cp <= 0xFFFFL, sprintf("\\u%04X", cp), sprintf("\\U%08X", cp))
    neg_cls <- paste0("[^", paste0(esc, collapse = ""), "]")
    pos <- stringi::stri_locate_first_charclass(s, neg_cls)[, 1L]
    pos[is.na(pos)] <- 0L
    return(as.numeric(pos))
  }
  # the position of the first character that is not in the set (a missing
  # value is one character of no set)
  ch <- chr_chars(s)
  q <- if (by_row) {
    # row and code point as one number (code points are below 2^21)
    key <- do.call(paste0, lapply(dots, function(a) rep_len(if (length(a)) paste(a) else "", n)))
    sc <- chr_chars(key)
    which(!(ch$row * 2^21 + ch$cp) %in% (sc$row * 2^21 + sc$cp))
  } else {
    which(!ch$cp %in% utf8ToInt(paste(set, collapse = "")))
  }
  q <- q[!duplicated(ch$row[q])]
  out[ch$row[q]] <- ch$lead[q]
  out
}

#' SAS `COUNT(string, substring <, modifiers>)`
#'
#' Number of occurrences of a substring. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the string searched.
#' @param sub Character substring to count; occurrences do not overlap. A blank substring gives 0.
#' @param mods Optional modifier string, default none. i ignores case; t trims trailing blanks from `x` and `sub`.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_count.R
#' @family character functions
#' @name sas_fn_count
NULL

#' @export
sas_fn_count <- function(x, sub, mods = "", .at = NULL) {
  if (chr_any_wide(x, sub)) {
    return(chr_bytes_call("count", sys.function(), list(x, sub, mods)))
  }
  a <- recycle_n(auto_num_to_chr(x), sub, mods)
  s <- a[[1]]
  b <- a[[2]]
  if (anyNA(b)) {
    abort_unsupported("COUNT with a missing substring")
  }
  # arguments that are not character are used as their text
  s <- as.character(s)
  b <- as.character(b)
  md <- ascii_lower(a[[3]])
  tm <- grepl("t", md, fixed = TRUE)
  if (any(tm)) {
    s[tm] <- chr_rtrim(s[tm])
    b[tm] <- chr_rtrim(b[tm])
  }
  im <- grepl("i", md, fixed = TRUE)
  if (any(im)) {
    s[im] <- ascii_lower(s[im])
    b[im] <- ascii_lower(b[im])
  }
  # an empty substring counts 0, also for a missing value
  out <- numeric(length(s))
  hit <- nzchar(b)
  u <- hit & !(is.na(s) | validUTF8(s))
  v <- which(hit & !u)
  out[v] <- as.numeric(stringr::str_count(s[v], stringr::fixed(b[v])))
  # values that are not valid UTF-8: base R's fixed search, one call per
  # distinct substring
  for (bb in unique(b[u])) {
    i <- which(u & b == bb)
    first <- regexpr(bb, s[i], fixed = TRUE)
    out[i] <- ifelse(first > 0L, lengths(gregexpr(bb, s[i], fixed = TRUE)), 0)
  }
  out
}

#' SAS `COUNTC(string, characters <, modifiers>)`
#'
#' Number of occurrences of the listed characters. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the string searched.
#' @param chars Character string; each character is a separate item of the list (order does not matter). Characters of `x` that appear in it are counted.
#' @param mods Optional modifier string. i ignores case; k or v counts characters NOT in the list; t trims trailing blanks; a, d, l, u, s, p, n, f, x, c, h add letters, digits, lowercase, uppercase, whitespace, punctuation, name characters, name-start characters, hexadecimal digits, control characters or tabs to the list.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_countc.R
#' @family character functions
#' @name sas_fn_countc
NULL

#' @export
sas_fn_countc <- function(x, chars = "", mods = "", .at = NULL) {
  if (chr_any_wide(x, chars)) {
    return(chr_bytes_call("countc", sys.function(), list(x, chars, mods)))
  }
  a <- recycle_n(auto_num_to_chr(x), chars %||% "", mods)
  n <- length(a[[1]])
  if (n == 0L) {
    return(numeric())
  }
  s <- a[[1]]
  cs <- a[[2]]
  md <- ascii_lower(a[[3]])
  md[is.na(md)] <- ""
  tm <- grepl("t", md, fixed = TRUE)
  # the list and the value are split into characters: text only, unless T
  # trims (and so converts) them first
  if (!is.character(cs) || !is.character(s)) {
    if (!all(tm)) {
      stop("non-character argument", call. = FALSE)
    }
    s <- as.character(s)
    cs <- as.character(cs)
  }
  s[tm] <- chr_rtrim(s[tm])
  cs[tm] <- chr_rtrim(cs[tm])
  # K or V with a blank and other characters in the list: what is counted is
  # not known
  # (COUNTC('abc', 'a ', 'k') is 1)
  if (any(grepl("[kv]", md) & grepl(" ", cs, fixed = TRUE) & grepl("[^ ]", cs))) {
    abort_unsupported("COUNTC with the K or V modifier and a blank in the character list")
  }
  if (chr_one_set_ok(s, cs, md)) {
    cls <- ascii_set_class(cs[1L], md[1L], grepl("[kv]", md[1L]))
    if (is.null(cls)) {
      return(numeric(n))
    }
    return(as.numeric(stringi::stri_count_regex(s, cls)))
  }
  ch <- chr_chars(s)
  hit <- chr_in_set(ch, chr_chars(cs), md, grepl("i", md, fixed = TRUE))
  # K and V count the characters that are not in the list
  hit <- xor(hit, grepl("[kv]", md)[ch$row])
  as.numeric(tabulate(ch$row[hit], n))
}

# The ASCII characters (codes 1 to 127) that one character list `cs` and one
# modifier string `md` (lower case) select, as chr_in_set() decides for the
# characters of a value (I: either case; `negate`: the other characters), as
# a regular-expression character class; NULL when there are none.  The fast
# paths of COUNTC and FINDC on ASCII values with one list and one modifier
# string use it.
ascii_set_class <- function(cs, md, negate) {
  ch <- chr_chars(intToUtf8(1:127))
  hit <- chr_in_set(ch, chr_chars(cs), md, grepl("i", md, fixed = TRUE))
  if (negate) {
    hit <- !hit
  }
  if (!any(hit)) {
    return(NULL)
  }
  regex_char_class(intToUtf8(ch$cp[hit], multiple = TRUE))
}

# One list and one modifier string for all values, all of them ASCII text
# without missing values (the fast paths of COUNTC and FINDC).
chr_one_set_ok <- function(s, cs, md) {
  n <- length(s)
  n > 0L &&
    class_pos_ascii_ok(s) &&
    is.character(cs) &&
    class_pos_ascii_ok(cs[1L]) &&
    all(cs == cs[1L]) &&
    all(md == md[1L])
}

scan_default_dlm <- " !$%&()*+,-./;<^|"

# The words of SCAN and COUNTW for all values at once.  `s`, `dlm` and `mods`
# have one element per row.  Every value is split into characters
# (chr_chars()); a character is a delimiter when it is in the delimiter list or
# a class of the modifiers (chr_in_set(); I: either case; K: the characters
# not in the set); with Q, delimiters inside quoted substrings are not
# delimiters; with M, trailing blanks are removed first and every delimiter
# separates words (consecutive delimiters give empty words), otherwise a word
# is a run of characters that are not delimiters.  A missing value is one
# character written "NA", as in the row-wise code.
# Returns list(count, word(j)): the number of words per row and a function
# giving the text of word j[row] (j between 1 and count).
scan_split <- function(s, dlm, mods) {
  n <- length(s)
  md <- ascii_lower(mods)
  md[is.na(md)] <- ""
  mm <- grepl("m", md, fixed = TRUE)
  se <- s
  se[mm] <- chr_rtrim(s[mm])
  ch <- chr_chars(se)
  row <- ch$row
  len <- tabulate(row, n)
  if (!is.character(dlm)) {
    # the row-wise code splits the list into characters for values that are
    # not empty
    if (any(len > 0L)) {
      stop("non-character argument", call. = FALSE)
    }
    dlm <- as.character(dlm)
  }
  cls_md <- gsub("[kmbqrot]", "", md)
  fold <- grepl("i", md, fixed = TRUE)
  is_d <- chr_in_set(ch, chr_chars(dlm), cls_md, fold)
  is_d <- xor(is_d, grepl("k", md, fixed = TRUE)[row])
  qm <- grepl("q", md, fixed = TRUE)
  if (any(qm)) {
    is_d[scan_quoted(ch, qm)] <- FALSE
  }
  pos <- sequence(len)
  first <- pos == 1L
  prev_d <- c(TRUE, is_d[-length(is_d)]) | first
  m_row <- mm[row]
  # words that are runs of non-delimiters (no M)
  run_start <- which(!is_d & prev_d & !m_row)
  next_d <- c(is_d[-1L], TRUE) | c(pos[-1L] == 1L, TRUE)
  run_end <- which(!is_d & next_d & !m_row)
  # words between delimiters (M)
  dl <- which(is_d & m_row)
  count <- tabulate(row[run_start], n)
  count[mm] <- tabulate(row[dl], n)[mm] + 1L
  key <- function(r, j) r * 2^31 + j
  run_j <- sequence(tabulate(row[run_start], n))
  dl_j <- sequence(tabulate(row[dl], n))
  word <- function(j) {
    out <- rep(" ", n)
    a <- b <- integer(n)
    plain <- which(!mm & j >= 1L & j <= count)
    k <- match(key(plain, j[plain]), key(row[run_start], run_j))
    a[plain] <- pos[run_start[k]]
    b[plain] <- pos[run_end[k]]
    mw <- which(mm & j >= 1L & j <= count)
    kd0 <- match(key(mw, j[mw] - 1L), key(row[dl], dl_j))
    kd1 <- match(key(mw, j[mw]), key(row[dl], dl_j))
    a[mw] <- ifelse(is.na(kd0), 1L, pos[dl[kd0]] + 1L)
    b[mw] <- ifelse(is.na(kd1), len[mw], pos[dl[kd1]] - 1L)
    i <- c(plain, mw)
    i <- i[a[i] <= b[i]]
    out[i] <- substring(se[i], a[i], b[i])
    out[i[is.na(se[i])]] <- "NA"
    out
  }
  list(count = count, word = word)
}

# The characters inside quoted substrings (Q), as flat indices of `ch`: in a
# row with Q, a ' or " outside quotes opens a quoted substring that the next
# same character closes (the quotes included; an unclosed one runs to the end).
# Each round finds the next opening quote of every row at once.  The cost grows
# with the square of the number of quotes in a value (each round scans the
# remaining quotes); values have few quotes, so this is left as it is.
scan_quoted <- function(ch, qm) {
  row <- ch$row
  qi <- which((ch$cp == 39L | ch$cp == 34L) & qm[row])
  inside <- logical(length(row))
  if (!length(qi)) {
    return(inside)
  }
  row_last <- integer(max(row))
  row_last[row] <- seq_along(row)
  after <- integer(max(row))
  repeat {
    cand <- qi[qi > after[row[qi]]]
    if (!length(cand)) {
      break
    }
    open <- cand[!duplicated(row[cand])]
    r <- row[open]
    rest <- cand[ch$cp[cand] == ch$cp[open][match(row[cand], r)] & cand > open[match(row[cand], r)]]
    close <- rest[!duplicated(row[rest])]
    end <- row_last[r]
    end[match(row[close], r)] <- close
    span <- sequence(end - open + 1L, from = open)
    inside[span] <- TRUE
    after[r] <- end
  }
  inside
}

#' SAS `COUNTW(string <, delimiters> <, modifiers>)`
#'
#' Number of words. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Words are counted in it.
#' @param dlm Optional character list of delimiters, each character a separate delimiter. Default: blank ! $ percent-sign & ( ) * + , - . / ; < ^ |.
#' @param mods Optional modifier string. m makes every delimiter separate words, so adjacent delimiters enclose an empty word; q ignores delimiters inside quoted substrings; b counts words from the end; i ignores case; k makes the delimiters all characters NOT listed; a, d, l, u, s, p, n, f, x, c, h add letters, digits, lowercase, uppercase, whitespace, punctuation, name characters, name-start characters, hexadecimal digits, control characters or tabs to the delimiters.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_countw.R
#' @family character functions
#' @name sas_fn_countw
NULL

#' @export
sas_fn_countw <- function(x, dlm = scan_default_dlm, mods = "", .at = NULL) {
  dlm <- dlm %||% scan_default_dlm
  # modifiers with values outside ASCII: not supported
  if (chr_any_wide(x, dlm) && any(nzchar(gsub(" ", "", mods)))) {
    chr_wide_gate("countw")
  }
  if (chr_any_wide(x, dlm)) {
    return(chr_bytes_call("countw", sys.function(), list(x, dlm, mods)))
  }
  # Fast C++ stringi path for scalar delimiter & modifiers without Q or K
  if (
    is.character(dlm) &&
      length(dlm) == 1L &&
      !is.na(dlm) &&
      is.character(mods) &&
      length(mods) == 1L
  ) {
    md <- ascii_lower(if (is.na(mods)) "" else mods)
    if (!grepl("q", md, fixed = TRUE) && !grepl("k", md, fixed = TRUE)) {
      sx <- auto_num_to_chr(x)
      if (!anyNA(sx) && all(validUTF8(sx))) {
        return(countw_fast_ascii(sx, dlm, md))
      }
    }
  }
  a <- recycle_n(auto_num_to_chr(x), dlm, mods)
  as.numeric(scan_split(a[[1]], a[[2]], a[[3]])$count)
}

# Vectorized C++ COUNTW for pure-ASCII non-NA inputs with scalar delimiter and
# scalar modifiers (no Q or K).
countw_fast_ascii <- function(s, dlm, md) {
  n <- length(s)
  if (n == 0L) {
    return(numeric())
  }
  has_m <- grepl("m", md, fixed = TRUE)
  if (has_m) {
    s <- chr_rtrim(s)
  }
  cls_md <- gsub("[kmbqrot]", "", md)
  dset <- unique(c(chars_of(dlm), class_chars(cls_md)))
  if (grepl("i", md, fixed = TRUE)) {
    dset <- unique(c(dset, ascii_upper(dset), ascii_lower(dset)))
  }
  dset <- unique(dset)
  if (!length(dset)) {
    return(if (has_m) rep(1, n) else as.numeric(nzchar(s)))
  }
  one_d <- length(dset) == 1L
  if (has_m) {
    if (one_d) {
      return(as.numeric(stringi::stri_count_fixed(s, dset) + 1L))
    }
    cp <- utf8ToInt(paste(dset, collapse = ""))
    cls <- paste0("[", paste0(sprintf("\\u%04X", cp), collapse = ""), "]")
    return(as.numeric(stringi::stri_count_charclass(s, cls) + 1L))
  }
  cp <- utf8ToInt(paste(dset, collapse = ""))
  rx <- paste0("[^", paste0(sprintf("\\u%04X", cp), collapse = ""), "]+")
  as.numeric(stringi::stri_count_regex(s, rx))
}

#' SAS `SCAN(string, count <, character-list <, modifiers>>)`
#'
#' The n-th word. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Words are extracted from it.
#' @param n Nonzero integer word number. A positive value counts words from the left, a negative value from the right (-1 is the last word); 0 or missing gives a blank result with a note in the log.
#' @param dlm Optional character list of delimiters, each character a separate delimiter. Default: blank ! $ percent-sign & ( ) * + , - . / ; < ^ |.
#' @param mods Optional modifier string. m makes every delimiter separate words, so adjacent delimiters enclose an empty word; q ignores delimiters inside quoted substrings; b counts words from the end; i ignores case; k makes the delimiters all characters NOT listed; a, d, l, u, s, p, n, f, x, c, h add letters, digits, lowercase, uppercase, whitespace, punctuation, name characters, name-start characters, hexadecimal digits, control characters or tabs to the delimiters.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_scan.R
#' @family character functions
#' @name sas_fn_scan
NULL

#' @export
sas_fn_scan <- function(x, n, dlm = scan_default_dlm, mods = "", .at = NULL) {
  dlm <- dlm %||% scan_default_dlm
  if (any(grepl("[^abcdfghiklmnpqsuwx ]", tolower(mods)))) {
    abort_unsupported("SCAN modifiers O, R, T")
  }
  # n = 0, missing or not an integer: invalid argument (blank result, _ERROR_)
  bad <- is.na(n) | n == 0 | n != trunc(n)
  if (any(bad)) {
    note_invalid_arg(
      "scan",
      2L,
      .at,
      list(auto_num_to_chr(x), n),
      rep_len(bad, max(length(x), length(n))),
      numbered = TRUE,
      math = FALSE
    )
  }
  # modifiers with values outside ASCII: not supported
  if (chr_any_wide(x, dlm) && any(nzchar(gsub(" ", "", mods)))) {
    chr_wide_gate("scan")
  }
  if (chr_any_wide(x, dlm)) {
    return(chr_bytes_call("scan", scan_all, list(x, n, dlm, mods), chr = TRUE))
  }
  scan_all(x, n, dlm, mods)
}

# SCAN for all rows: word n (from the end for a negative n; B counts from the
# end for a positive n); an invalid n gives a blank.
scan_all <- function(x, n, dlm, mods) {
  # Fast C++ stringi path for scalar delimiter & modifiers without Q or K
  if (
    !isTRUE(.fn_state$scan_macro) &&
      is.character(dlm) &&
      length(dlm) == 1L &&
      !is.na(dlm) &&
      is.character(mods) &&
      length(mods) == 1L
  ) {
    md <- ascii_lower(if (is.na(mods)) "" else mods)
    if (!grepl("q", md, fixed = TRUE) && !grepl("k", md, fixed = TRUE)) {
      sx <- auto_num_to_chr(x)
      if (!anyNA(sx) && all(validUTF8(sx))) {
        return(scan_fast_ascii(sx, n, dlm, md))
      }
    }
  }
  a <- recycle_n(auto_num_to_chr(x), n, dlm, mods)
  k <- a[[2]]
  out <- character(length(a[[1]]))
  ok <- which(!(is.na(k) | k == 0 | k != trunc(k)))
  if (!length(ok)) {
    return(out)
  }
  sp <- scan_split(a[[1]][ok], a[[3]][ok], a[[4]][ok])
  k <- as.double(k[ok])
  b <- grepl("b", tolower(a[[4]][ok]), fixed = TRUE)
  k[b] <- -k[b]
  k <- ifelse(k < 0, sp$count + k + 1, k)
  j <- ifelse(k >= 1 & k <= sp$count, k, 0)
  w <- sp$word(as.integer(j))
  if (isTRUE(.fn_state$scan_macro)) {
    w[j == 0] <- ""
  }
  out[ok] <- w
  out
}

# Vectorized C++ SCAN for pure-ASCII non-NA inputs with scalar delimiter and
# scalar modifiers (no Q or K).
scan_fast_ascii <- function(sx, n, dlm, md) {
  len <- max(length(sx), length(n))
  if (len == 0L || length(sx) == 0L || length(n) == 0L) {
    return(character())
  }
  if (length(sx) != len) {
    sx <- rep_len(sx, len)
  }
  scalar_k <- length(n) == 1L
  kv <- as.double(n)
  if (scalar_k) {
    if (is.na(kv) || kv == 0 || kv != trunc(kv)) {
      return(character(len))
    }
    ok <- NULL
    s <- sx
  } else {
    if (length(kv) != len) {
      kv <- rep_len(kv, len)
    }
    ok <- which(!(is.na(kv) | kv == 0 | kv != trunc(kv)))
    if (!length(ok)) {
      return(character(len))
    }
    if (length(ok) == len) {
      ok <- NULL
      s <- sx
    } else {
      s <- sx[ok]
      kv <- kv[ok]
    }
  }
  has_m <- grepl("m", md, fixed = TRUE)
  has_b <- grepl("b", md, fixed = TRUE)
  if (has_m) {
    s <- chr_rtrim(s)
  }
  if (has_b) {
    kv <- -kv
  }
  cls_md <- gsub("[kmbqrot]", "", md)
  dset <- unique(c(chars_of(dlm), class_chars(cls_md)))
  if (grepl("i", md, fixed = TRUE)) {
    dset <- unique(c(dset, ascii_upper(dset), ascii_lower(dset)))
  }
  dset <- unique(dset)
  m_len <- length(s)
  if (!length(dset)) {
    w <- if (scalar_k) {
      if (kv == 1 || kv == -1) s else rep(" ", m_len)
    } else {
      ifelse(kv == 1 | kv == -1, s, " ")
    }
  } else {
    one_d <- length(dset) == 1L
    cls <- if (!one_d) {
      cp <- utf8ToInt(paste(dset, collapse = ""))
      paste0("[", paste0(sprintf("\\u%04X", cp), collapse = ""), "]")
    }
    if (scalar_k && kv > 0 && kv < 10000) {
      ki <- as.integer(kv)
      mat <- if (one_d) {
        stringi::stri_split_fixed(s, dset, n = ki + 1L, omit_empty = !has_m, simplify = TRUE)
      } else {
        stringi::stri_split_charclass(s, cls, n = ki + 1L, omit_empty = !has_m, simplify = TRUE)
      }
      if (ncol(mat) >= ki) {
        w <- mat[, ki]
        if (has_m) {
          cnt <- if (one_d) {
            stringi::stri_count_fixed(s, dset) + 1L
          } else {
            stringi::stri_count_charclass(s, cls) + 1L
          }
          w[is.na(w) | cnt < ki] <- " "
        } else {
          w[is.na(w) | !nzchar(w)] <- " "
        }
      } else {
        w <- rep(" ", m_len)
      }
    } else {
      sp <- if (one_d) {
        stringi::stri_split_fixed(s, dset, omit_empty = !has_m)
      } else {
        stringi::stri_split_charclass(s, cls, omit_empty = !has_m)
      }
      cnt <- lengths(sp)
      if (scalar_k) {
        kv <- rep(kv, m_len)
      }
      neg <- kv < 0
      if (any(neg)) {
        kv[neg] <- cnt[neg] + kv[neg] + 1
      }
      hit <- which(kv >= 1 & kv <= cnt)
      w <- rep(" ", m_len)
      if (length(hit)) {
        flat <- unlist(sp, use.names = FALSE)
        off <- cumsum(cnt) - cnt
        w[hit] <- flat[off[hit] + as.integer(kv[hit])]
      }
    }
  }
  if (is.null(ok)) {
    return(w)
  }
  out <- character(len)
  out[ok] <- w
  out
}

#' SAS `TRANSTRN(source, target, replacement)`
#'
#' Replaces substrings (zero-length allowed). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the source.
#' @param from Character target substring; every occurrence is replaced.
#' @param to Replacement string; may be zero-length (e.g. `TRIMN('')`), which deletes the target.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_transtrn.R
#' @family character functions
#' @name sas_fn_transtrn
NULL

#' @export
sas_fn_transtrn <- function(x, from, to, .at = NULL) {
  if (chr_any_wide(x, from, to)) {
    return(chr_bytes_call("transtrn", sys.function(), list(x, from, to), chr = TRUE))
  }
  a <- recycle_n(auto_num_to_chr(x), auto_num_to_chr(from), auto_num_to_chr(to))
  s <- a[[1]]
  f <- a[[2]]
  t <- a[[3]]
  out <- as.character(s)
  # one fixed replacement per distinct pair of from and to; an empty from
  # leaves the value unchanged
  g <- vctrs::vec_group_loc(data.frame(f = f, t = t))
  for (j in seq_len(nrow(g))) {
    i <- g$loc[[j]]
    ff <- f[i[1L]]
    if (nzchar(ff)) {
      out[i] <- gsub(ff, t[i[1L]], s[i], fixed = TRUE)
    }
  }
  out
}

#' SAS `TRANSLATE(source, to-1, from-1 <, ..., to-n, from-n>)`
#'
#' Replaces characters. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the source.
#' @param ... Pairs of character arguments to, from: each character of from is replaced by the character at the same position in to (blank if to is shorter). Several pairs may be given.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_translate.R
#' @family character functions
#' @name sas_fn_translate
NULL

#' @export
sas_fn_translate <- function(x, ..., .at = NULL) {
  if (chr_any_wide(x, ...)) {
    return(chr_bytes_call("translate", sys.function(), list(x, ...), chr = TRUE))
  }
  pairs <- list(...)
  x <- auto_num_to_chr(x)
  # an unpaired last to-argument is ignored
  for (k in seq(1, length(pairs) - 1L, by = 2)) {
    x <- translate_pair(x, pairs[[k]], pairs[[k + 1]])
  }
  x
}

# One to/from pair of TRANSLATE, all rows at once: each character of a value
# that is in the row's from list (its first occurrence) becomes the character
# at the same position of the to list, or a blank beyond its end.  One
# stringi::stri_trans_char() call per distinct pair of lists, with the
# repeated from characters dropped (the first occurrence decides) and the to
# list padded with blanks; characters are code points, so byte text (values
# outside ASCII, chr_bytes_call()) maps byte by byte.  A missing argument is
# one character written "NA".
translate_pair <- function(x, to, from) {
  a <- recycle_n(x, to, from)
  n <- length(a[[1]])
  if (n == 0L) {
    return(character())
  }
  if (!is.character(a[[1]]) || !is.character(a[[2]]) || !is.character(a[[3]])) {
    stop("non-character argument", call. = FALSE)
  }
  # a missing value: one character (a noncharacter code point) written "NA"
  na_ch <- "\ufdd0"
  any_na <- anyNA(a[[1]]) || anyNA(a[[2]]) || anyNA(a[[3]])
  if (any_na && any(grepl(na_ch, unlist(a), fixed = TRUE))) {
    abort_unsupported("TRANSLATE of a missing value together with the character U+FDD0")
  }
  na_fix <- function(v) {
    v[is.na(v)] <- na_ch
    v
  }
  s <- na_fix(a[[1]])
  t <- na_fix(a[[2]])
  f <- na_fix(a[[3]])
  out <- s
  # one pair of lists for all rows (constant to and from, the usual call):
  # one group without grouping
  loc <- if (length(to) == 1L && length(from) == 1L) {
    list(seq_len(n))
  } else {
    vctrs::vec_group_loc(data.frame(t = t, f = f))$loc
  }
  for (i in loc) {
    fc <- strsplit(f[i[1L]], "", fixed = TRUE)[[1]]
    if (!length(fc)) {
      next
    }
    tc <- c(strsplit(t[i[1L]], "", fixed = TRUE)[[1]], rep(" ", length(fc)))[seq_along(fc)]
    keep <- !duplicated(fc)
    out[i] <- stringi::stri_trans_char(
      s[i],
      paste(fc[keep], collapse = ""),
      paste(tc[keep], collapse = "")
    )
  }
  if (any_na) {
    out <- gsub(na_ch, "NA", out, fixed = TRUE)
  }
  attributes(out) <- NULL
  out
}

#' SAS `PROPCASE(argument <, delimiters>)`
#'
#' Converts to proper case. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. The first letter of each word is uppercased and all other letters lowercased.
#' @param dlm Optional characters that start a new word, replacing the default set: blank, slash, hyphen, open parenthesis, period and tab. Other characters do not start a word: `"o'brien"` gives `"O'brien"`, `"a.b,c;d"` gives `"A.B,c;d"`, and `"a(b"` gives `"A(B"` while `"a)b"` gives `"A)b"`.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @section Letters outside ASCII: Letters outside ASCII get the upper or lower case of a UTF-8 session (e with acute accent becomes E with acute accent). In an R session that is not UTF-8, and for a letter whose other case has a different number of bytes, the function fails loud.
#' @example examples/sas_fn_propcase.R
#' @family character functions
#' @name sas_fn_propcase
NULL

#' @export
sas_fn_propcase <- function(x, dlm = " /-(.\t", .at = NULL) {
  a <- recycle_n(auto_num_to_chr(x), dlm)
  s <- a[[1]]
  n <- length(s)
  if (n == 0L) {
    return(character())
  }
  low <- tolower(s)
  d <- a[[2]]
  # ASCII values and one ASCII delimiter list: the first character and every
  # character after a delimiter in upper case, by one regular expression
  if (chr_one_set_ok(s, d, "")) {
    after <- if (nzchar(d[1L])) {
      paste0("|(?<=", regex_char_class(chars_of(d[1L])), ")")
    }
    return(gsub(paste0("(?:^", after, ")([a-z])"), "\\U\\1", low, perl = TRUE))
  }
  ch <- chr_chars(low)
  len <- tabulate(ch$row, n)
  if (!is.character(d) && any(len > 0L)) {
    stop("non-character argument", call. = FALSE)
  }
  # the first character and every character after a delimiter in upper case
  dc <- chr_chars(as.character(d))
  key <- function(r, v) r * 2^22 + v + 1
  first <- ch$lead == 1
  prev <- c(-2L, ch$cp[-length(ch$cp)])
  up <- first | !is.na(match(key(ch$row, prev), key(dc$row, dc$cp)))
  txt <- chr_text(ch$cp)
  txt[up] <- toupper(txt[up])
  out <- chr_join(txt, ch$row, n)
  # a value without characters is returned as it is
  out[len == 0L] <- low[len == 0L]
  out
}

#' SAS `LENGTHC(string)`
#'
#' Number of bytes including trailing blanks. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. The result includes trailing blanks.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length. In a UTF-8 session the length counts bytes: a character outside ASCII takes two to four bytes, while `nchar()` counts it once.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_lengthc.R
#' @family character functions
#' @name sas_fn_lengthc
NULL

# a zero-length value (from TRIMN, STRIP, ...) has length 0; variables and literals are at least 1 long;
# the length counts bytes (chr_bytes())
#' @export
sas_fn_lengthc <- function(x, .at = NULL) as.numeric(chr_bytes(auto_num_to_chr(x)))
#' SAS `LENGTHM(string)`
#'
#' Bytes allocated for the string. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. The result is the number of bytes allocated, including trailing blanks.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_lengthm.R
#' @family character functions
#' @name sas_fn_lengthm
NULL

#' @export
sas_fn_lengthm <- function(x, .at = NULL) sas_fn_lengthc(x)

#' SAS `REPEAT(argument, n)`
#'
#' Repeats a string n + 1 times. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format.
#' @param n Number of additional copies, a nonnegative integer; the result has n + 1 copies of `x`.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_repeat.R
#' @family character functions
#' @name sas_fn_repeat
NULL

#' @export
sas_fn_repeat <- function(x, n, .at = NULL) {
  if (chr_any_wide(x)) {
    return(chr_bytes_call("repeat", sys.function(), list(x, n), chr = TRUE))
  }
  a <- recycle_n(auto_num_to_chr(x), n)
  s <- a[[1]]
  k <- a[[2]]
  out <- character(length(s))
  # the value and n more copies, at most 32767 characters; a missing or
  # negative n or an empty value gives an empty result
  i <- which(!is.na(k) & k >= 0 & nzchar(s))
  times <- pmin(trunc(k[i]), ceiling(32767 / nchar(s[i]))) + 1
  out[i] <- substr(strrep(s[i], times), 1L, 32767L)
  out
}

#' SAS `QUOTE(argument <, character>)`
#'
#' Adds quotation marks (trailing blanks kept). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Embedded quotation marks of the chosen kind are doubled.
#' @param q Optional quotation mark character, a double quote (default) or a single quote.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_quote.R
#' @family character functions
#' @name sas_fn_quote
NULL

#' @export
sas_fn_quote <- function(x, q = "\"", .at = NULL) {
  sx <- auto_num_to_chr(x)
  if (length(q) == 1L && is.character(sx) && all(validUTF8(sx))) {
    if (!length(sx)) {
      return(character())
    }
    g <- substr(q, 1L, 1L)
    if (is.na(g) || !g %in% c("'", "\"")) {
      g <- "\""
    }
    return(paste0(g, stringi::stri_replace_all_fixed(sx, g, strrep(g, 2L)), g))
  }
  a <- recycle_n(sx, q)
  s <- a[[1]]
  qq <- substr(a[[2]], 1L, 1L)
  qq[is.na(qq) | !qq %in% c("'", "\"")] <- "\""
  out <- character(length(s))
  for (g in c("'", "\"")) {
    i <- which(qq == g)
    out[i] <- paste0(g, gsub(g, strrep(g, 2), s[i], fixed = TRUE), g)
  }
  out
}

#' SAS `DEQUOTE(string)`
#'
#' Removes matching quotation marks. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. If it starts with a quotation mark, the quoted part is returned with doubled quotes undoubled and the rest discarded; otherwise it is returned unchanged.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_dequote.R
#' @family character functions
#' @name sas_fn_dequote
NULL

#' @export
sas_fn_dequote <- function(x, .at = NULL) {
  s <- auto_num_to_chr(x)
  out <- as.character(s)
  attributes(out) <- NULL
  q <- substr(out, 1L, 1L)
  # a value that starts with a quote: the text up to the matching quote, with
  # doubled quotes written once
  for (g in c("'", "\"")) {
    i <- which(q == g)
    if (!length(i)) {
      next
    }
    t <- substring(out[i], 2L)
    m <- regexpr(paste0("^(?:[^", g, "]++|", g, g, ")*+"), t, perl = TRUE)
    out[i] <- gsub(strrep(g, 2), g, substr(t, 1L, attr(m, "match.length")), fixed = TRUE)
  }
  out
}
# the characters of an ANY*/NOT* class; "w" is the printable class (blank to tilde)
any_class_chars <- function(mods) {
  if (identical(mods, "w")) {
    return(intToUtf8(32:126, multiple = TRUE))
  }
  class_chars(mods)
}

class_pos <- function(x, mods, negate, start) {
  # values with bytes outside ASCII (outside a byte-text call): each character
  # has a class (class_table_wide) and positions count bytes
  wide_mode <- chr_any_wide(x)
  s <- auto_num_to_chr(x)
  set <- any_class_chars(mods)
  n <- if (length(s) == 0L || length(start) == 0L) 0L else max(length(s), length(start))
  if (is.character(start) && any(!is.na(rep_len(start, n)))) {
    stop("non-numeric argument to mathematical function", call. = FALSE)
  }
  s <- rep_len(s, n)
  st <- rep_len(as.double(start), n)
  out <- numeric(n)
  big <- !is.na(st) & abs(st) >= 2^31
  st[is.na(st)] <- 1
  st <- trunc(st)
  rows <- which(!big)
  if (wide_mode && length(rows)) {
    s[rows] <- class_pos_wide_check(s[rows], rows, mods)
  }
  # ASCII values without missing ones: one regular-expression search per value
  if (!wide_mode && length(rows) && class_pos_ascii_ok(s[rows])) {
    out[rows] <- class_pos_ascii(s[rows], set, negate, st[rows])
    out[big] <- NA_real_
    return(out)
  }
  ch <- chr_chars(s[rows], wide_mode)
  row <- rows[ch$row]
  cp <- ch$cp
  # a character of the class: ASCII by the set; outside ASCII by the table
  # (values with bytes outside ASCII) or never (byte text); a missing value
  # is one character of no class
  ascii_tab <- logical(128L)
  ascii_tab[utf8ToInt(paste(set, collapse = "")) + 1L] <- TRUE
  hit <- logical(length(cp))
  a <- cp >= 0L & cp < 128L
  hit[a] <- ascii_tab[cp[a] + 1L]
  if (wide_mode) {
    w <- cp >= 128L
    hit[w] <- class_of_wide(cp[w], mods)
  }
  if (negate) {
    hit <- !hit
  }
  srow <- st[row]
  ok <- hit & ((srow > 0 & ch$lead >= srow) | (srow < 0 & ch$lead <= -srow))
  q <- which(ok)
  fw <- q[srow[q] > 0]
  fw <- fw[!duplicated(row[fw])]
  bw <- q[srow[q] < 0]
  bw <- bw[!duplicated(row[bw], fromLast = TRUE)]
  out[row[fw]] <- ch$lead[fw]
  out[row[bw]] <- ch$lead[bw]
  out[big] <- NA_real_
  out
}

# class_pos() for character values that are all ASCII and none missing.
class_pos_ascii_ok <- function(s) {
  is.character(s) && !anyNA(s) && !any(chr_wide(s))
}

# The position of the first character of the class (`set`; any other
# character when `negate`) at or after position st (st > 0), or of the last
# one at or before position -st (st < 0); 0 when there is none or st is 0.
# `st` is whole and not missing; the values are ASCII, one byte a character.
# `cls`: the class as a regular expression instead of `set` and `negate`.
class_pos_ascii <- function(s, set, negate, st, cls = regex_char_class(set, negate)) {
  out <- numeric(length(s))
  len <- nchar(s, "bytes")
  fw <- which(st > 0 & st <= len)
  if (length(fw)) {
    p <- st[fw]
    one <- p == 1
    sub <- s[fw]
    sub[!one] <- substr(sub[!one], p[!one], len[fw][!one])
    m <- stringi::stri_locate_first_regex(sub, cls)[, 1L]
    hit <- !is.na(m)
    out[fw[hit]] <- m[hit] + p[hit] - 1
  }
  bw <- which(st < 0 & len > 0)
  if (length(bw)) {
    q <- pmin(-st[bw], len[bw])
    sub <- substr(s[bw], 1L, q)
    m <- stringi::stri_locate_last_regex(sub, cls)[, 1L]
    hit <- !is.na(m)
    out[bw[hit]] <- m[hit]
  }
  out
}
# index, the code point and the position of the character (its first byte
# when `bytes`; a missing value is one character of code point -1).
chr_chars <- function(s, bytes = FALSE) {
  na <- is.na(s)
  cps <- stringi::stri_enc_toutf32(s)
  cps[na] <- list(-1L)
  len <- lengths(cps)
  row <- rep.int(seq_along(s), len)
  cp <- as.integer(unlist(cps, use.names = FALSE))
  nb <- if (bytes) {
    1L + (cp >= 0x80L) + (cp >= 0x800L) + (cp >= 0x10000L)
  } else {
    rep.int(1L, length(cp))
  }
  excl <- cumsum(nb) - nb
  first <- cumsum(len) - len + 1L
  base <- excl[first[len > 0L]]
  base_row <- integer(length(s))
  base_row[len > 0L] <- base
  list(row = row, cp = cp, lead = as.numeric(excl - base_row[row] + 1L))
}

# The checks of ANY* and NOT* on values with bytes outside ASCII, in the order
# the values are read (`rows`: their row numbers): a value whose bytes are not
# valid UTF-8 or a character outside ASCII whose class is not documented
# fails loud, and a missing value is an error; the first such value decides.
# Returns the UTF-8 text of the values.
class_pos_wide_check <- function(s, rows, mods) {
  chr_utf8(character())
  u <- enc2utf8(s)
  inval <- !is.na(u) & !validUTF8(u)
  u[inval] <- NA_character_
  ch <- chr_chars(u, TRUE)
  w <- which(ch$cp >= 128L)
  undoc <- ch$row[w[is.na(class_of_wide(ch$cp[w], mods))]]
  ev <- c(which(inval), which(is.na(s)), undoc)
  if (length(ev)) {
    r <- min(ev)
    if (inval[r]) {
      abort_unsupported("a character value whose bytes are not valid UTF-8")
    }
    if (is.na(s[r])) {
      stop("missing value where TRUE/FALSE needed", call. = FALSE)
    }
    abort_unsupported(
      "a character class function with a character outside ASCII whose class is not documented"
    )
  }
  u
}

# A PCRE character class of the single characters `set` (escaped by code
# point), or of every other character when `negate`.
regex_char_class <- function(set, negate = FALSE) {
  paste0(
    "[",
    if (negate) "^",
    paste0("\\x{", sprintf("%X", utf8ToInt(paste(set, collapse = ""))), "}", collapse = ""),
    "]"
  )
}

# Character values that are all ASCII and none missing (the vectorised paths
# of the character functions; anything else keeps its row-wise path).
chr_ascii_all <- function(x) is.character(x) && !anyNA(x) && !any(chr_wide(x))

# column of class_table_wide (R/any_classes.R) for each ANY*/NOT* class
class_wide_col <- c(
  a = "alpha",
  u = "upper",
  l = "lower",
  p = "punct",
  s = "space",
  ad = "alnum",
  d = "digit",
  w = "print"
)

# class of a character outside ASCII: TRUE/FALSE, or NA when not documented.
# The table covers U+00A0..U+00FF and a few other code points; for
# U+1D11E only the alpha and punctuation classes are documented (neither).
class_of_wide <- function(cp, mods) {
  col <- class_wide_col[[mods]]
  out <- class_table_wide[[col]][match(cp, class_table_wide$cp)]
  if (col %in% c("alpha", "punct")) {
    out[cp == 0x1D11E] <- FALSE
  }
  out
}

#' SAS `ANYALPHA(string <, start>)`
#'
#' Position of the first alphabetic character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_anyalpha.R
#' @family character functions
#' @name sas_fn_anyalpha
NULL

#' @export
sas_fn_anyalpha <- function(x, start = 1, .at = NULL) class_pos(x, "a", FALSE, start)
#' SAS `ANYDIGIT(string <, start>)`
#'
#' Position of the first digit. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_anydigit.R
#' @family character functions
#' @name sas_fn_anydigit
NULL

#' @export
sas_fn_anydigit <- function(x, start = 1, .at = NULL) class_pos(x, "d", FALSE, start)
#' SAS `ANYALNUM(string <, start>)`
#'
#' Position of the first alphanumeric character (0 if none). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_anyalnum.R
#' @family character functions
#' @name sas_fn_anyalnum
NULL

#' @export
sas_fn_anyalnum <- function(x, start = 1, .at = NULL) class_pos(x, "ad", FALSE, start)
#' SAS `ANYSPACE(string <, start>)`
#'
#' Position of the first white-space character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_anyspace.R
#' @family character functions
#' @name sas_fn_anyspace
NULL

#' @export
sas_fn_anyspace <- function(x, start = 1, .at = NULL) class_pos(x, "s", FALSE, start)
#' SAS `ANYPRINT(string <, start>)`
#'
#' Position of the first printable character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_anyprint.R
#' @family character functions
#' @name sas_fn_anyprint
NULL

#' @export
sas_fn_anyprint <- function(x, start = 1, .at = NULL) class_pos(x, "w", FALSE, start)
#' SAS `ANYPUNCT(string <, start>)`
#'
#' Position of the first punctuation character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_anypunct.R
#' @family character functions
#' @name sas_fn_anypunct
NULL

#' @export
sas_fn_anypunct <- function(x, start = 1, .at = NULL) class_pos(x, "p", FALSE, start)
#' SAS `ANYUPPER(string <, start>)`
#'
#' Position of the first uppercase letter. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_anyupper.R
#' @family character functions
#' @name sas_fn_anyupper
NULL

#' @export
sas_fn_anyupper <- function(x, start = 1, .at = NULL) class_pos(x, "u", FALSE, start)
#' SAS `ANYLOWER(string <, start>)`
#'
#' Position of the first lowercase letter. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_anylower.R
#' @family character functions
#' @name sas_fn_anylower
NULL

#' @export
sas_fn_anylower <- function(x, start = 1, .at = NULL) class_pos(x, "l", FALSE, start)
#' SAS `NOTALPHA(string <, start>)`
#'
#' Position of the first non-alphabetic character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_notalpha.R
#' @family character functions
#' @name sas_fn_notalpha
NULL

#' @export
sas_fn_notalpha <- function(x, start = 1, .at = NULL) class_pos(x, "a", TRUE, start)
#' SAS `NOTDIGIT(string <, start>)`
#'
#' Position of the first non-digit. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_notdigit.R
#' @family character functions
#' @name sas_fn_notdigit
NULL

#' @export
sas_fn_notdigit <- function(x, start = 1, .at = NULL) class_pos(x, "d", TRUE, start)
#' SAS `NOTALNUM(string <, start>)`
#'
#' Position of the first non-alphanumeric character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_notalnum.R
#' @family character functions
#' @name sas_fn_notalnum
NULL

#' @export
sas_fn_notalnum <- function(x, start = 1, .at = NULL) class_pos(x, "ad", TRUE, start)
#' SAS `NOTSPACE(string <, start>)`
#'
#' Position of the first non-blank character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_notspace.R
#' @family character functions
#' @name sas_fn_notspace
NULL

#' @export
sas_fn_notspace <- function(x, start = 1, .at = NULL) class_pos(x, "s", TRUE, start)
#' SAS `NOTUPPER(string <, start>)`
#'
#' Position of the first character that is not uppercase. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_notupper.R
#' @family character functions
#' @name sas_fn_notupper
NULL

#' @export
sas_fn_notupper <- function(x, start = 1, .at = NULL) class_pos(x, "u", TRUE, start)
#' SAS `NOTLOWER(string <, start>)`
#'
#' Position of the first character that is not lowercase. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_notlower.R
#' @family character functions
#' @name sas_fn_notlower
NULL

#' @export
sas_fn_notlower <- function(x, start = 1, .at = NULL) class_pos(x, "l", TRUE, start)
#' SAS `NOTPRINT(string <, start>)`
#'
#' Position of the first character that is not printable. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_notprint.R
#' @family character functions
#' @name sas_fn_notprint
NULL

#' @export
sas_fn_notprint <- function(x, start = 1, .at = NULL) class_pos(x, "w", TRUE, start)
#' SAS `NOTPUNCT(string <, start>)`
#'
#' Position of the first non-punctuation character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_notpunct.R
#' @family character functions
#' @name sas_fn_notpunct
NULL

#' @export
sas_fn_notpunct <- function(x, start = 1, .at = NULL) class_pos(x, "p", TRUE, start)

# element k + 1 is the character of code k; code 0 gives an empty string
byte_lut <- c(
  "",
  vapply(
    1:255,
    function(k) iconv(rawToChar(as.raw(k)), "latin1", "UTF-8"),
    "",
    USE.NAMES = FALSE
  )
)

#' SAS `BYTE(n)`
#'
#' Character with the given byte code. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param n Integer code from 0 to 255 in the ASCII (Latin-1) collating sequence. A missing value gives a blank result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @example examples/sas_fn_byte.R
#' @family character functions
#' @name sas_fn_byte
NULL

#' @export
sas_fn_byte <- function(n, .at = NULL) {
  out <- rep(" ", length(n))
  if (!length(n)) {
    return(out)
  }
  ok <- !is.na(n) & !(n < 0 | n > 255) & n != 0
  if (any(ok)) {
    # a value in (0, 1) truncates to byte 0, which gives an empty string
    k <- as.integer(n[ok])
    out[ok] <- byte_lut[k + 1L]
  }
  out
}
#' SAS `RANK(x)`
#'
#' Position of a character in the collating sequence. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character value; the ASCII code (0 to 255) of its first character is returned.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_rank.R
#' @family character functions
#' @name sas_fn_rank
NULL

#' @export
sas_fn_rank <- function(x, .at = NULL) {
  s <- auto_num_to_chr(x)
  n <- length(s)
  if (n == 0L) {
    return(numeric())
  }
  out <- rep(32, n)
  na <- is.na(s)
  if (any(na)) {
    out[na] <- NA_real_
  }
  nz <- which(!na & nzchar(s))
  if (!length(nz)) {
    return(out)
  }
  first <- substr(s[nz], 1L, 1L)
  wide <- chr_wide(first)
  if (!any(wide)) {
    out[nz] <- as.numeric(charToRaw(paste0(first, collapse = "")))
    return(out)
  }
  asc <- which(!wide)
  if (length(asc)) {
    out[nz[asc]] <- as.numeric(charToRaw(paste0(first[asc], collapse = "")))
  }
  # the first character is read as UTF-8 bytes: a single latin1 or bytes
  # character above 127 is not a UTF-8 character and gives a missing value
  wide <- which(wide)
  one_byte <- Encoding(first[wide]) %in% c("latin1", "bytes")
  if (any(one_byte)) {
    out[nz[wide[one_byte]]] <- NA_real_
  }
  utf <- wide[!one_byte]
  if (length(utf)) {
    cp <- utf8ToInt(paste0(first[utf], collapse = ""))
    if (length(cp) != length(utf) || anyNA(cp)) {
      abort_unsupported("RANK of a value that is not valid UTF-8")
    }
    out[nz[utf]] <- as.numeric(cp)
  }
  out
}

#' SAS `IFC(condition, true, false <, missing>)`
#'
#' Character value chosen by a condition. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param cond Numeric condition: nonzero and nonmissing is true, 0 is false, missing selects `m`.
#' @param a Character value returned when the condition is true.
#' @param b Character value returned when the condition is false.
#' @param m Optional character value returned when the condition is missing; when omitted, `b` is returned.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_ifc.R
#' @family character functions
#' @name sas_fn_ifc
NULL

#' @export
sas_fn_ifc <- function(cond, a, b, m = NULL, .at = NULL) {
  ab <- recycle_n(
    cond,
    auto_num_to_chr(a),
    auto_num_to_chr(b),
    if (is.null(m)) "" else auto_num_to_chr(m)
  )
  out <- ifelse(sas_true(ab[[1]]), ab[[2]], ab[[3]])
  if (!is.null(m)) {
    out[is.na(ab[[1]])] <- ab[[4]][is.na(ab[[1]])]
  }
  out
}

#' SAS `CHOOSEC(index, value-1 <, ..., value-n>)`
#'
#' Character value selected by index. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param k Numeric index of the value to return. A negative index counts from the end of the list (-1 is the last); 0, missing, or an index beyond the list gives a blank result with a note in the log.
#' @param ... Character values to choose from.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_choosec.R
#' @family character functions
#' @name sas_fn_choosec
NULL

#' @export
sas_fn_choosec <- function(k, ..., .at = NULL) {
  vals <- lapply(list(...), auto_num_to_chr)
  ab <- rlang::exec(recycle_n, k, !!!vals)
  n <- length(ab[[1L]])
  nc <- length(vals)
  if (n == 0L) {
    return(character())
  }
  j <- floor(ab[[1L]])
  out <- rep("", n)
  ok <- !is.na(j) & j != 0 & abs(j) <= nc
  if (any(ok)) {
    idx <- which(ok)
    col <- as.integer(j[idx])
    neg <- col < 0L
    if (any(neg)) {
      col[neg] <- nc + col[neg] + 1L
    }
    for (c_idx in unique(col)) {
      rows <- idx[col == c_idx]
      out[rows] <- ab[[c_idx + 1L]][rows]
    }
  }
  out
}

#' SAS `WHICHC(string, value-1 <, ..., value-n>)`
#'
#' Index of the first matching character value. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character value to look up; trailing blanks are ignored. A blank value is looked up like any other.
#' @param ... Character values; the result is the index of the first one equal to `x`, or 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_whichc.R
#' @family character functions
#' @name sas_fn_whichc
NULL

#' @export
sas_fn_whichc <- function(x, ..., .at = NULL) {
  vals <- lapply(list(...), auto_num_to_chr)
  ab <- rlang::exec(recycle_n, auto_num_to_chr(x), !!!vals)
  n <- length(ab[[1L]])
  if (n == 0L) {
    return(numeric())
  }
  target <- chr_rtrim(ab[[1L]])
  out <- rep(0, n)
  todo <- seq_len(n)
  for (j in seq_along(vals)) {
    if (!length(todo)) {
      break
    }
    hit <- chr_rtrim(ab[[j + 1L]][todo]) == target[todo]
    hit[is.na(hit)] <- FALSE
    if (any(hit)) {
      out[todo[hit]] <- as.numeric(j)
      todo <- todo[!hit]
    }
  }
  out
}

#' SAS `COMPARE(string-1, string-2 <, modifiers>)`
#'
#' Position of the first difference (signed). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a First character string (SAS string-1).
#' @param b Second character string (SAS string-2); the shorter string is padded with blanks.
#' @param mods Optional modifier string, default none. i ignores case; l removes leading blanks before comparing; n treats both strings as SAS name literals (quotes and n removed, case ignored); : truncates the longer string to the length of the shorter one.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_compare.R
#' @family character functions
#' @name sas_fn_compare
NULL

#' @export
sas_fn_compare <- function(a, b, mods = "", .at = NULL) {
  # values with bytes outside ASCII: compared byte by byte (byte text)
  if (chr_any_wide(a, b)) {
    return(chr_bytes_call("compare", sys.function(), list(a, b, mods)))
  }
  ab <- recycle_n(auto_num_to_chr(a), auto_num_to_chr(b), mods)
  x <- ab[[1]]
  y <- ab[[2]]
  md <- tolower(ab[[3]])
  nrow <- length(x)
  if (nrow == 0L) {
    return(numeric())
  }
  # control characters: their padding and order are not established
  if (any(grepl("[\\x01-\\x1f\\x7f]", c(x, y), perl = TRUE, useBytes = TRUE))) {
    abort_unsupported("COMPARE of a value with a control character (not supported)")
  }
  # a missing value given in R: the previous row-wise code stopped on it
  if (anyNA(x) || anyNA(y)) {
    stop("missing value where TRUE/FALSE needed", call. = FALSE)
  }
  # N: a name literal ('...'n) compares as the name, case-insensitively
  nm <- grepl("n", md, fixed = TRUE)
  if (any(nm)) {
    unname_lit <- function(z) {
      t <- strip_both(z)
      lit <- grepl("^([\"']).*\\1[nN]$", t)
      z[lit] <- substr(t[lit], 2L, nchar(t[lit]) - 2L)
      z
    }
    x[nm] <- unname_lit(x[nm])
    y[nm] <- unname_lit(y[nm])
    md[nm] <- paste0(md[nm], "i")
  }
  # I: ASCII letters only, in every locale
  im <- grepl("i", md, fixed = TRUE)
  x[im] <- ascii_lower(x[im])
  y[im] <- ascii_lower(y[im])
  lm <- grepl("l", md, fixed = TRUE)
  x[lm] <- sub("^ +", "", x[lm])
  y[lm] <- sub("^ +", "", y[lm])
  cm <- grepl(":", md, fixed = TRUE)
  if (any(cm)) {
    m <- pmin(nchar(chr_rtrim(x[cm])), nchar(chr_rtrim(y[cm])))
    x[cm] <- substr(x[cm], 1L, m)
    y[cm] <- substr(y[cm], 1L, m)
  }
  # the shorter value is padded with blanks to the length of the longer one
  nx <- nchar(x)
  ny <- nchar(y)
  n <- pmax(nx, ny)
  xp <- if (any(nx < n)) paste0(x, strrep(" ", n - nx)) else x
  yp <- if (any(ny < n)) paste0(y, strrep(" ", n - ny)) else y
  out <- numeric(nrow)
  open <- which(xp != yp)
  if (!length(open)) {
    return(out)
  }
  # binary search over prefixes finds the first differing position of all open
  # rows in ceil(log2(max_len)) C calls; each character is one byte (ASCII or
  # U+0000..U+00FF byte text from chr_bytes_call())
  xo <- xp[open]
  yo <- yp[open]
  lo <- rep(1L, length(open))
  hi <- n[open]
  while (any(lo < hi)) {
    mid <- (lo + hi) %/% 2L
    same <- substr(xo, lo, mid) == substr(yo, lo, mid)
    lo[same] <- mid[same] + 1L
    hi[!same] <- mid[!same]
  }
  a1 <- utf8ToInt(paste0(substr(xo, lo, lo), collapse = ""))
  b1 <- utf8ToInt(paste0(substr(yo, lo, lo), collapse = ""))
  k <- as.numeric(lo)
  out[open] <- ifelse(a1 < b1, -k, k)
  out
}

#' SAS `COLLATE(start-position <, end-position> | <, , length>)`
#'
#' String of characters in collating order. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param start Numeric code of the first character (0 to 255) in the ASCII collating sequence. Missing gives a blank result.
#' @param end Optional numeric code of the last character; when omitted the string runs to code 255 or for `len` characters.
#' @param len Optional length of the result, used only when `end` is omitted (written in SAS as the third argument after an empty second one). Default 200 characters at most.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @example examples/sas_fn_collate.R
#' @family character functions
#' @name sas_fn_collate
NULL

#' @export
sas_fn_collate <- function(start, end = NULL, len = NULL, .at = NULL) {
  has_end <- !is.null(end)
  a <- recycle_n(
    start,
    if (has_end) end else NA_real_,
    if (is.null(len)) NA_real_ else len
  )
  s <- a[[1]]
  out <- character(length(s))
  # missing or invalid arguments: blank (and _ERROR_, see fn_policy)
  ok <- !is.na(s) & s >= 0
  if (has_end) {
    e <- a[[2]]
    ok <- ok & !is.na(e) & e >= s
    last <- e
  } else {
    l <- a[[3]]
    hl <- !is.na(l)
    ok <- ok & (!hl | l > 0)
    last <- ifelse(hl, s + l - 1, 255)
  }
  i <- which(ok)
  if (!length(i)) {
    return(out)
  }
  from <- trunc(s[i])
  to <- pmin(255, trunc(last[i]))
  # the codes from `from` to `to` (descending when `to` is below `from`: a
  # length below 1, or a start beyond 255); codes above 255 are written as
  # nothing, with R's warning for each; an infinite start stops the call
  bad <- which(!is.finite(from))
  upto <- if (length(bad)) bad[1L] - 1L else length(i)
  big <- pmax(0, from - pmax(to, 256) + 1)
  for (j in which(seq_along(i) <= upto & is.finite(from) & big > 0)) {
    for (k in seq_len(big[j])) {
      warning("out-of-range values treated as 0 in coercion to raw", call. = FALSE)
    }
  }
  if (length(bad)) {
    stop("'from' must be a finite number", call. = FALSE)
  }
  lo <- pmax(1, pmin(from, to))
  hi <- pmin(255, pmax(from, to))
  txt <- substring(collate_chars(), lo, hi)
  down <- to < from
  txt[down] <- stringi::stri_reverse(txt[down])
  out[i] <- txt
  out
}
# The characters of the codes 1 to 255 (Latin-1) in one string, built once.
collate_chars <- local({
  tab <- NULL
  function() {
    if (is.null(tab)) {
      tab <<- paste(
        vapply(1:255, function(k) iconv(rawToChar(as.raw(k)), "latin1", "UTF-8"), ""),
        collapse = ""
      )
    }
    tab
  }
})
#' SAS `TRIM(argument)`
#'
#' Removes trailing blanks (one blank for a blank string). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Trailing blanks are removed; an all-blank value gives one blank.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_trim.R
#' @family character functions
#' @name sas_fn_trim
NULL

#' @export
sas_fn_trim <- function(x, .at = NULL) {
  if (chr_any_wide(x)) {
    return(chr_bytes_call("trim", sys.function(), list(x), chr = TRUE))
  }
  out <- chr_rtrim(auto_num_to_chr(x))
  out[!nzchar(out)] <- " "
  out
}
#' SAS `TRIMN(argument)`
#'
#' Removes trailing blanks (empty for a blank string). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Trailing blanks are removed; an all-blank value gives a zero-length string.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_trimn.R
#' @family character functions
#' @name sas_fn_trimn
NULL

#' @export
sas_fn_trimn <- function(x, .at = NULL) chr_rtrim(auto_num_to_chr(x))
#' SAS `STRIP(string)`
#'
#' Removes leading and trailing blanks. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Leading and trailing blanks are removed; an all-blank value gives a zero-length string.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_strip.R
#' @family character functions
#' @name sas_fn_strip
NULL

#' @export
sas_fn_strip <- function(x, .at = NULL) {
  if (chr_any_wide(x)) {
    return(chr_bytes_call("strip", sys.function(), list(x), chr = TRUE))
  }
  remove_blanks(auto_num_to_chr(x), "\\A +| +\\z", strip_both)
}
#' SAS `LEFT(string)`
#'
#' Left-aligns a string. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Leading blanks are moved to the end; the length is unchanged.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_left.R
#' @family character functions
#' @name sas_fn_left
NULL

#' @export
sas_fn_left <- function(x, .at = NULL) {
  if (chr_any_wide(x)) {
    return(chr_bytes_call("left", sys.function(), list(x), chr = TRUE))
  }
  x <- auto_num_to_chr(x)
  s <- sub("^ +", "", x)
  paste0(s, strrep(" ", nchar(x) - nchar(s)))
}
#' SAS `RIGHT(argument)`
#'
#' Right-aligns a string. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Trailing blanks are moved to the front; the length is unchanged.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_right.R
#' @family character functions
#' @name sas_fn_right
NULL

#' @export
sas_fn_right <- function(x, .at = NULL) {
  if (chr_any_wide(x)) {
    return(chr_bytes_call("right", sys.function(), list(x), chr = TRUE))
  }
  x <- auto_num_to_chr(x)
  s <- chr_rtrim(x)
  paste0(strrep(" ", nchar(x) - nchar(s)), s)
}
#' SAS `UPCASE(argument)`
#'
#' Converts to uppercase. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @section Letters outside ASCII: Letters outside ASCII get the upper or lower case of a UTF-8 session (e with acute accent becomes E with acute accent). In an R session that is not UTF-8, and for a letter whose other case has a different number of bytes, the function fails loud.
#' @example examples/sas_fn_upcase.R
#' @family character functions
#' @name sas_fn_upcase
NULL

#' @export
sas_fn_upcase <- function(x, .at = NULL) toupper(auto_num_to_chr(x))
#' SAS `LOWCASE(argument)`
#'
#' Converts to lowercase. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @section Letters outside ASCII: Letters outside ASCII get the upper or lower case of a UTF-8 session (e with acute accent becomes E with acute accent). In an R session that is not UTF-8, and for a letter whose other case has a different number of bytes, the function fails loud.
#' @example examples/sas_fn_lowcase.R
#' @family character functions
#' @name sas_fn_lowcase
NULL

#' @export
sas_fn_lowcase <- function(x, .at = NULL) tolower(auto_num_to_chr(x))
#' SAS `CATS(item-1 <, ..., item-n>)`
#'
#' Concatenates after removing leading and trailing blanks. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Character or numeric items to concatenate. Numeric items are converted with the BESTw. format and leading blanks are removed; a missing number becomes `.`. Leading and trailing blanks are removed from every item.
#' @param .len Internal: length of the result buffer (the length of the target variable).
#' @param .self Internal: `TRUE` when the target variable is also one of the items.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_cats.R
#' @family character functions
#' @name sas_fn_cats
NULL

#' @export
sas_fn_cats <- function(..., .at = NULL, .len = NULL, .self = FALSE) {
  if (chr_any_wide(...)) {
    return(chr_bytes_call(
      "cats",
      sys.function(),
      c(list(...), list(.at = .at, .len = .len, .self = .self)),
      chr = TRUE
    ))
  }
  cat_fit(
    rlang::exec(paste0, !!!lapply(list(...), cat_item, trim = strip_both)),
    .len,
    "cats",
    list(...),
    .at,
    strip_both,
    .self
  )
}
#' SAS `CATT(item-1 <, ..., item-n>)`
#'
#' Concatenates after removing trailing blanks. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Character or numeric items to concatenate. Numeric items are converted with the BESTw. format and leading blanks are removed; a missing number becomes `.`. Trailing blanks are removed from every item; leading blanks are kept.
#' @param .len Internal: length of the result buffer (the length of the target variable).
#' @param .self Internal: `TRUE` when the target variable is also one of the items.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_catt.R
#' @family character functions
#' @name sas_fn_catt
NULL

#' @export
sas_fn_catt <- function(..., .at = NULL, .len = NULL, .self = FALSE) {
  if (chr_any_wide(...)) {
    return(chr_bytes_call(
      "catt",
      sys.function(),
      c(list(...), list(.at = .at, .len = .len, .self = .self)),
      chr = TRUE
    ))
  }
  cat_fit(
    rlang::exec(paste0, !!!lapply(list(...), cat_item, trim = chr_rtrim)),
    .len,
    "catt",
    list(...),
    .at,
    chr_rtrim,
    .self
  )
}
#' SAS `CAT(item-1 <, ..., item-n>)`
#'
#' Concatenates without removing blanks. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Character or numeric items to concatenate. Numeric items are converted with the BESTw. format and leading blanks are removed; a missing number becomes `.`. Character items are used as is, with all leading and trailing blanks kept.
#' @param .len Internal: length of the result buffer (the length of the target variable).
#' @param .self Internal: `TRUE` when the target variable is also one of the items.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_cat.R
#' @family character functions
#' @name sas_fn_cat
NULL

#' @export
sas_fn_cat <- function(..., .at = NULL, .len = NULL, .self = FALSE) {
  if (chr_any_wide(...)) {
    return(chr_bytes_call(
      "cat",
      sys.function(),
      c(list(...), list(.at = .at, .len = .len, .self = .self)),
      chr = TRUE
    ))
  }
  cat_fit(
    rlang::exec(paste0, !!!lapply(list(...), cat_item, trim = identity)),
    .len,
    "cat",
    list(...),
    .at,
    identity,
    .self
  )
}
#' SAS `CATX(delimiter, item-1 <, ..., item-n>)`
#'
#' Strips items and joins the non-blank ones with a delimiter. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param sep Delimiter string inserted between consecutive nonblank items, used as given (its blanks are kept).
#' @param ... Character or numeric items to concatenate. Numeric items are converted with the BESTw. format and leading blanks are removed; a missing number becomes `.`. Leading and trailing blanks are removed from every item, and blank or missing items are skipped together with their delimiter.
#' @param .len Internal: length of the result buffer (the length of the target variable).
#' @param .self Internal: `TRUE` when the target variable is also one of the items.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_catx.R
#' @family character functions
#' @name sas_fn_catx
NULL

#' @export
sas_fn_catx <- function(sep, ..., .at = NULL, .len = 200L, .self = FALSE) {
  if (chr_any_wide(sep, ...)) {
    return(chr_bytes_call(
      "catx",
      sys.function(),
      c(list(sep), list(...), list(.at = .at, .len = .len, .self = .self)),
      chr = TRUE
    ))
  }
  args <- list(...)
  # numeric items: BEST32. without blanks (missing values are written, not
  # skipped: '.', 'A'); only blank character items are skipped
  parts <- lapply(args, cat_item, trim = strip_both)
  n <- max(lengths(parts), length(sep))
  if (n == 0L) {
    return(character())
  }
  parts <- lapply(parts, function(p) if (length(p) == n) p else rep_len(p, n))
  scalar_sep <- length(sep) == 1L
  if (!scalar_sep && length(sep) != n) {
    sep <- rep_len(sep, n)
  }
  # the checks of the previous row-wise code, row by row: an invalid
  # separator stops at its row, an invalid buffer length at the first row
  bad_sep <- if (is.character(sep)) which(is.na(sep)) else 1L
  stop_at <- if (length(bad_sep)) bad_sep[1L] else n + 1L
  if (stop_at == 1L) {
    stop("invalid 'collapse' argument", call. = FALSE)
  }
  if (length(.len) == 0L) {
    stop("argument is of length zero", call. = FALSE)
  }
  if (length(.len) > 1L) {
    stop("the condition has length > 1", call. = FALSE)
  }
  if (is.na(.len)) {
    stop("missing value where TRUE/FALSE needed", call. = FALSE)
  }
  rows <- seq_len(stop_at - 1L)
  # the non-blank items joined by the separator, item by item over all rows
  if (length(parts) == 0L) {
    out <- character(n)
  } else if (all(vapply(parts, function(p) !anyNA(p) && all(nzchar(p)), TRUE))) {
    if (length(parts) == 1L) {
      out <- parts[[1L]]
    } else if (scalar_sep) {
      out <- rlang::exec(paste, !!!parts, sep = sep)
    } else {
      inter <- vector("list", 2L * length(parts) - 1L)
      for (j in seq_along(parts)) {
        inter[[2L * j - 1L]] <- parts[[j]]
        if (j < length(parts)) inter[[2L * j]] <- sep
      }
      out <- rlang::exec(paste0, !!!inter)
    }
  } else {
    out <- character(n)
    started <- logical(n)
    for (p in parts) {
      k <- nzchar(p)
      both <- k & started
      if (any(both)) {
        out[both] <- paste0(out[both], if (scalar_sep) sep else sep[both], p[both])
      }
      first <- k & !started
      if (any(first)) {
        out[first] <- paste0(p[first]) # a missing item is written "NA"
      }
      started <- started | k
    }
  }
  nch_type <- if (isTRUE(.fn_state$chr_bytes)) "chars" else "bytes"
  over <- if (stop_at > n) {
    which(nchar(out, type = nch_type) > .len)
  } else {
    rows[nchar(out[rows], type = nch_type) > .len]
  }
  if (length(over)) {
    if (isTRUE(.self)) {
      abort_unsupported(
        "CATX result longer than its target variable when the target is also an argument"
      )
    }
    if (isTRUE(.fn_state$where)) {
      out[over] <- NA_character_
    } else {
      sep_over <- if (scalar_sep) rep_len(sep, length(over)) else sep[over]
      # the buffer is too short: blank result, WARNING, NOTE and _ERROR_; the
      # left-most argument that does not fit (the separator counts before every
      # item but the first kept one)
      cum <- numeric(length(over))
      kept <- integer(length(over))
      argn <- rep(NA_integer_, length(over))
      for (j in seq_along(parts)) {
        v <- parts[[j]][over]
        k <- nzchar(v)
        kept <- kept + k
        cum <- cum + ifelse(k, nchar(v), 0L) + ifelse(k & kept > 1L, nchar(sep_over), 0L)
        argn[which(is.na(argn) & cum > .len)] <- j + 1L
      }
      lens <- nchar(out[over])
      # one WARNING and NOTE per row, in row order (log lines)
      for (r in seq_along(over)) {
        i <- over[r]
        cat_overflow_log("catx", lens[r], .len, .at)
        note_invalid_arg(
          "catx",
          argn[r],
          .at,
          lapply(
            c(list(sep_over[r]), lapply(args, function(a) a[min(i, length(a))])),
            chr_from_bytes,
            "catx"
          ),
          NULL,
          numbered = TRUE,
          math = FALSE,
          trim = FALSE
        )
      }
      out[over] <- ""
    }
  }
  if (stop_at <= n) {
    stop("invalid 'collapse' argument", call. = FALSE)
  }
  out
}
#' SAS `SUBSTR(string, position <, length>)`
#'
#' Extracts a substring. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format.
#' @param pos Starting position, an integer from 1 to the length of `x`; a missing, smaller or larger position writes a note and sets the error flag. In a UTF-8 session positions count bytes: a character outside ASCII takes two to four positions.
#' @param len Optional number of bytes; when omitted the rest of the string is returned. A length running past the end returns the rest of the string; a missing or nonpositive length is invalid (blank result). A start or end inside a multi-byte character is not supported (fails loud).
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Invalid positions or lengths set `_ERROR_` and write a NOTE; the result length is that of the source. `SUBSTR()` counts bytes, `substr()` counts characters (see `KSUBSTR()`). SUBSTR on the left of `=` with a value that has bytes outside ASCII, and `%SYSFUNC(SUBSTR())` or PROC SQL calls with such a value, are not supported.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_substr.R
#' @family character functions
#' @name sas_fn_substr
NULL

#' @export
sas_fn_substr <- function(x, pos, len = NULL, .at = NULL, .where = FALSE) {
  substr_impl(x, pos, len, .at, "substr", where = .where)
}
#' SAS `KSUBSTR(string, position <, length>)`
#'
#' Extracts a substring, counting positions and the length in characters. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. A value with bytes outside ASCII is not supported (fails loud): the length of a variable that takes its length from `KSUBSTR()` is not implemented for such values.
#' @param pos Starting character, an integer from 1 to the number of characters of `x`; a missing, smaller or larger position writes a note and sets the error flag.
#' @param len Optional number of characters; when omitted the rest of the string is returned. A length running past the end returns the rest of the string; a missing or nonpositive length is invalid (blank result).
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: An invalid position or length gives a blank result, sets `_ERROR_` and writes a NOTE (a nonpositive length also an ERROR); unlike `SUBSTR()`, a missing or nonpositive length does not return the rest, and a length past the end writes no NOTE. Arguments of magnitude between 32767 and 1E300, and lengths between 0 and 1, are not supported (fail loud). The result length is that of the source. `SUBSTR()` counts bytes, `KSUBSTR()` counts characters, as `substr()` does.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_ksubstr.R
#' @family character functions
#' @name sas_fn_ksubstr
NULL

# KSUBSTR(x, pos <, len>): positions and length in characters; n is the length
# of x (trailing blanks included); the result has the length of x.
#   - pos or len of magnitude 1E300 or more: "Invalid argument to function
#     KSUBSTR(args)", _ERROR_ = 1, blank result.
#   - pos (truncated) missing (any kind), < 1 or > n: "Argument 2 to function
#     KSUBSTR(args) ... is invalid.", _ERROR_ = 1, blank result.
#   - len missing (any kind): "Argument 3 ... is invalid.", _ERROR_ = 1, blank.
#   - len <= 0: "ERROR: Argument three to KSUBSTR is invalid. The value must be
#     greater than zero." then the Argument 3 NOTE, _ERROR_ = 1, blank.
#   - len (truncated) past the end of x: the rest of x, no NOTE.
# Not supported (fail loud): an argument of magnitude between 32767 and 1E300;
# len between 0 and 1; an invalid pos together with an invalid or huge len (or
# a huge pos with an invalid len); a value with bytes outside ASCII whose pos
# or len is invalid or past the end.
#' @export
sas_fn_ksubstr <- function(x, pos, len = NULL, .at = NULL) {
  x <- auto_num_to_chr(x)
  m <- max(length(x), length(pos), length(len))
  x <- rep_len(x, m)
  pos <- rep_len(as.numeric(pos), m)
  has_len <- !is.null(len)
  len <- if (has_len) rep_len(as.numeric(len), m) else rep(NA_real_, m)
  wide <- chr_wide(x) & !is.na(x)
  if (any(wide)) {
    x[wide] <- chr_utf8(x[wide])
  }
  n <- nchar(x, type = "chars")
  huge_p <- !is.na(pos) & abs(pos) >= 1e300
  huge_l <- has_len & !is.na(len) & abs(len) >= 1e300
  mid <- (!is.na(pos) & abs(pos) > 32767 & !huge_p) |
    (has_len & !is.na(len) & abs(len) > 32767 & !huge_l)
  p <- trunc(pos)
  bad_p <- !huge_p & (is.na(p) | p < 1 | p > n)
  miss_l <- has_len & is.na(len)
  neg_l <- has_len & !is.na(len) & !huge_l & len <= 0
  bad_l <- miss_l | neg_l
  frac_l <- has_len & !is.na(len) & len > 0 & len < 1
  over <- !bad_p & !huge_p & has_len & !bad_l & !huge_l & p + trunc(len) - 1 > n
  if (any(mid | frac_l | (bad_p & (bad_l | huge_l)) | (huge_p & bad_l))) {
    abort_unsupported("KSUBSTR with these position and length arguments")
  }
  if (any(wide & (bad_p | bad_l | huge_p | huge_l | over))) {
    abort_unsupported(
      "KSUBSTR with an invalid position or length for a value with bytes outside ASCII"
    )
  }
  args <- if (has_len) list(x, pos, len) else list(x, pos)
  huge <- huge_p | huge_l
  if (any(huge)) {
    note_invalid_arg("ksubstr", NULL, .at, args, huge, math = FALSE)
  }
  if (any(bad_p)) {
    note_invalid_arg("ksubstr", 2L, .at, args, bad_p, numbered = TRUE, math = FALSE)
  }
  bad_l <- bad_l & !bad_p & !huge_p
  if (any(neg_l & bad_l)) {
    .fn_sink$event("fn.ksubstr_arg3")
  }
  if (any(bad_l)) {
    note_invalid_arg("ksubstr", 3L, .at, args, bad_l, numbered = TRUE, math = FALSE)
  }
  ok <- !(huge | bad_p | bad_l)
  end <- if (has_len) pmin(p + trunc(len) - 1, n) else n
  out <- character(m)
  out[ok] <- substr(x[ok], p[ok], end[ok])
  out
}
#' Replace part of a string: `SUBSTR(string, position <, length>) = value`
#'
#' The left-hand SUBSTR assignment replaces the characters of `x` starting at
#' `pos` with `value`. An invalid position is a SAS data error (the variable
#' keeps its value); a replacement shorter than the target window is padded
#' with blanks, a longer one is cut to the room that remains.
#'
#' @rdname sas_fn_substr
#' @param value The replacement string.
#' @export
`sas_fn_substr<-` <- function(x, pos, len = NULL, .at = NULL, value) {
  x <- auto_num_to_chr(x)
  value <- auto_num_to_chr(value)
  # values with bytes outside ASCII: not supported
  if (any(chr_wide(x) | chr_wide(value), na.rm = TRUE)) {
    abort_unsupported("SUBSTR on the left of = with a value that has bytes outside ASCII")
  }
  m <- max(length(x), length(pos), length(value), if (is.null(len)) 1L else length(len))
  x <- rep_len(x, m)
  value <- rep_len(value, m)
  pos <- rep_len(trunc(pos), m)
  n <- nchar(x)
  bad <- is.na(pos) | pos < 1 | pos > n
  if (any(bad)) {
    note_invalid_arg("substr", 2L, .at)
  }
  if (is.null(len)) {
    fill <- n - pos + 1L
  } else {
    len <- rep_len(trunc(len), m)
    bad_len <- !bad & (is.na(len) | len < 0)
    if (any(bad_len)) {
      note_invalid_arg("substr", 3L, .at)
    }
    fill <- ifelse(is.na(len), n - pos + 1L, pmin(len, n - pos + 1L))
  }
  fill[bad] <- 0L
  fill <- pmax(0L, fill)
  out <- x
  ok <- !is.na(fill) & fill > 0L
  if (any(ok)) {
    p <- pos[ok]
    f <- fill[ok]
    rep_txt <- substr(value[ok], 1L, f)
    padded <- paste(rep_txt, strrep(" ", pmax(f - nchar(rep_txt), 0L)), sep = "")
    out[ok] <- paste0(
      substr(x[ok], 1L, p - 1L),
      padded,
      substr(x[ok], p + f, n[ok])
    )
  }
  out
}
#' SAS `INDEX(source, excerpt)`
#'
#' Position of a substring. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the source searched.
#' @param s Character excerpt to find, including its trailing blanks. The result is the start position of the first occurrence, or 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_index.R
#' @family character functions
#' @name sas_fn_index
NULL

#' @export
sas_fn_index <- function(x, s, .at = NULL) {
  if (chr_any_wide(x, s)) {
    return(chr_bytes_call("index", sys.function(), list(x, s)))
  }
  ab <- recycle2(auto_num_to_chr(x), s)
  # one fixed search per distinct excerpt
  a <- ab[[1]]
  out <- rep(NA_real_, length(a))
  g <- vctrs::vec_group_loc(ab[[2]])
  for (j in seq_along(g$loc)) {
    i <- g$loc[[j]]
    out[i] <- regexpr(g$key[j], a[i], fixed = TRUE)
  }
  as.numeric(pmax(out, 0))
}
#' SAS `INDEXC(source, excerpt-1 <, ..., excerpt-n>)`
#'
#' Position of the first character from a list. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the source searched.
#' @param ... One or more character excerpts; each character of any excerpt is a search target. The search is case sensitive.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_indexc.R
#' @family character functions
#' @name sas_fn_indexc
NULL

#' @export
sas_fn_indexc <- function(x, ..., .at = NULL) {
  if (chr_any_wide(x, ...)) {
    return(chr_bytes_call("indexc", sys.function(), list(x, ...)))
  }
  # the characters of all excerpts form one set (INDEXC(source, excerpt-1,
  # ..., excerpt-n)); the first character of the source in the set, 0 when
  # none: one regular-expression character class (every character written
  # as its code point) per distinct set of excerpts.  A missing value is one
  # character of its own (a missing source is found only in a set with a
  # missing excerpt).
  ab <- rlang::exec(recycle_n, auto_num_to_chr(x), !!!lapply(list(...), auto_num_to_chr))
  n <- length(ab[[1L]])
  out <- numeric(n)
  if (n == 0L || length(ab) < 2L) {
    return(out)
  }
  na_ch <- "\ufdd0"
  if (anyNA(unlist(ab))) {
    if (any(grepl(na_ch, unlist(ab), fixed = TRUE))) {
      abort_unsupported("INDEXC of a missing value together with the character U+FDD0")
    }
    ab <- lapply(ab, function(v) {
      v[is.na(v)] <- na_ch
      v
    })
  }
  ex <- ab[-1L]
  loc <- if (all(lengths(list(...)) == 1L)) {
    list(seq_len(n))
  } else {
    vctrs::vec_group_loc(vctrs::new_data_frame(
      stats::setNames(ex, paste0("e", seq_along(ex))),
      n = n
    ))$loc
  }
  for (i in loc) {
    cp <- unique(utf8ToInt(paste(vapply(ex, `[[`, "", i[1L]), collapse = "")))
    if (!length(cp)) {
      next
    }
    cls <- paste0("[", paste0("\\x{", sprintf("%x", cp), "}", collapse = ""), "]")
    k <- stringi::stri_locate_first_regex(ab[[1L]][i], cls)[, 1L]
    k[is.na(k)] <- 0L
    out[i] <- k
  }
  out
}
#' SAS `LENGTH(string)`
#'
#' Number of bytes up to the last non-blank character (1 for a blank string). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. The result excludes trailing blanks and is 1 for a blank string.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length. In a UTF-8 session the length counts bytes: a character outside ASCII takes two to four bytes, while `nchar()` counts it once.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_length.R
#' @family character functions
#' @name sas_fn_length
NULL

#' @export
sas_fn_length <- function(x, .at = NULL) {
  # one plain ASCII value (row-wise code): its characters without trailing
  # blanks, at least 1
  if (chr_ascii1(x)) {
    n <- chr_ascii1_rtrim_n(x)
    return(as.numeric(if (n < 1L) 1L else n))
  }
  n <- chr_bytes(chr_rtrim(auto_num_to_chr(x)))
  as.numeric(pmax(n, 1L))
}
#' SAS `LENGTHN(string)`
#'
#' Number of bytes without trailing blanks (0 for a blank string). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. The result excludes trailing blanks and is 0 for a blank string.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length. In a UTF-8 session the length counts bytes: a character outside ASCII takes two to four bytes, while `nchar()` counts it once.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_lengthn.R
#' @family character functions
#' @name sas_fn_lengthn
NULL

#' @export
sas_fn_lengthn <- function(x, .at = NULL) as.numeric(chr_bytes(chr_rtrim(auto_num_to_chr(x))))
#' SAS `KLENGTH(string)`
#'
#' Number of characters up to the last non-blank character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. The result excludes trailing blanks; it is 0 for a blank string.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. `LENGTH()` counts bytes, `KLENGTH()` counts characters, as `nchar()` does. For a blank value `LENGTH()` returns 1 and `KLENGTH()` returns 0.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_klength.R
#' @family character functions
#' @name sas_fn_klength
NULL

# Number of characters without trailing blanks; 0 for a blank value.
#' @export
sas_fn_klength <- function(x, .at = NULL) {
  s <- chr_rtrim(auto_num_to_chr(x))
  wide <- chr_wide(s)
  if (any(wide)) {
    s[wide] <- chr_utf8(s[wide])
  }
  as.numeric(nchar(s, type = "chars"))
}
#' SAS `TRANWRD(source, target, replacement)`
#'
#' Replaces substrings. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the source.
#' @param from Character target substring; every occurrence is replaced.
#' @param to Replacement string. A blank literal is one blank, so the target cannot be deleted; use TRANSTRN with TRIMN for that.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_tranwrd.R
#' @family character functions
#' @name sas_fn_tranwrd
NULL

#' @export
sas_fn_tranwrd <- function(x, from, to, .at = NULL) {
  if (chr_any_wide(x, from, to)) {
    return(chr_bytes_call("tranwrd", sys.function(), list(x, from, to), chr = TRUE))
  }
  a <- recycle_n(auto_num_to_chr(x), from, to)
  # a target of zero length (not a SAS value) is an error, as before
  if (length(a[[1L]]) && any(!nzchar(a[[2L]]), na.rm = TRUE)) {
    stop("zero-length pattern", call. = FALSE)
  }
  # a replacement of zero length (TRIMN of a blank value) is one blank
  to <- a[[3L]]
  empty <- !is.na(to) & !nzchar(to)
  to[empty] <- " "
  # every row at once: each occurrence of the row's target, left to right and
  # without overlaps, becomes the row's replacement (blanks kept on both); a
  # missing argument gives a missing result where it matters, as gsub() did
  # (a missing replacement leaves a value without the target unchanged)
  stringi::stri_replace_all_fixed(a[[1L]], a[[2L]], to)
}
#' SAS `COALESCEC(argument-1 <, ..., argument-n>)`
#'
#' First non-blank character argument. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Character values; the first one that is not blank is returned. If all are blank the result is blank.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_coalescec.R
#' @family character functions
#' @name sas_fn_coalescec
NULL

#' @export
sas_fn_coalescec <- function(..., .at = NULL) {
  parts <- lapply(list(...), auto_num_to_chr)
  n <- max(lengths(parts))
  parts <- lapply(parts, rep_len, n)
  # every argument is text
  bad <- which(!vapply(parts, is.character, TRUE))
  if (length(bad) && n > 0L) {
    rlang::abort(
      sprintf("COALESCEC: argument %d is not text (%s).", bad[1L], typeof(parts[[bad[1L]]])),
      class = c("sasonr_argument_error", "sasonr_error")
    )
  }
  # the first argument that is not blank, else ""
  out <- character(n)
  todo <- seq_len(n)
  for (v in parts) {
    if (!length(todo)) {
      break
    }
    hit <- nzchar(chr_rtrim(v[todo]))
    out[todo[hit]] <- v[todo[hit]]
    todo <- todo[!hit]
  }
  out
}
#' SAS `REVERSE(argument)`
#'
#' Reverses a string. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Trailing blanks become leading blanks.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_reverse.R
#' @family character functions
#' @name sas_fn_reverse
NULL

#' @export
sas_fn_reverse <- function(x, .at = NULL) {
  if (chr_any_wide(x)) {
    return(chr_bytes_call("reverse", sys.function(), list(x), chr = TRUE))
  }
  s <- auto_num_to_chr(x)
  if (!length(s)) {
    return(character())
  }
  out <- s
  if (any(chr_wide(s))) {
    raw_s <- iconv(s, from = "UTF-8", to = "ISO-8859-1")
    Encoding(raw_s) <- "bytes"
    lens <- nchar(raw_s, type = "bytes")
    nz <- which(!is.na(raw_s) & lens > 1L)
    if (length(nz)) {
      rev_b <- rev_bytes_vec(raw_s[nz], lens[nz])
      Encoding(rev_b) <- "latin1"
      out[nz] <- iconv(rev_b, from = "ISO-8859-1", to = "UTF-8")
    }
    return(out)
  }
  lens <- nchar(s, type = "bytes")
  nz <- which(!is.na(s) & lens > 1L)
  if (length(nz)) {
    out[nz] <- rev_bytes_vec(s[nz], lens[nz])
  }
  out
}
