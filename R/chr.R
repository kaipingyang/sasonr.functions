chars_of <- function(s) strsplit(s, "")[[1]]
# Character classes used by ANY*/NOT*/COMPRESS/FINDC/COUNTC modifiers.
class_chars <- function(mods) {
  m <- chars_of(tolower(mods))
  up <- LETTERS
  lo <- letters
  dg <- as.character(0:9)
  punct <- chars_of("!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~")
  groups <- list(
    a = c(up, lo),
    u = up,
    l = lo,
    d = dg,
    s = c(" ", "\t", "\n", "\r", "\f", "\v"),
    h = "\t",
    p = punct,
    n = c(up, lo, dg, "_"),
    f = c(up, lo, "_"),
    x = c(dg, LETTERS[1:6], letters[1:6]),
    c = vapply(c(0:31, 127), function(k) rawToChar(as.raw(k)), "", USE.NAMES = FALSE)[-1]
  )
  out <- unlist(groups[names(groups) %in% m], use.names = FALSE)
  if (is.null(out)) {
    return(character())
  }
  unique(out)
}
# Character helpers -----------------------------------------------------

# The value without its trailing blanks (the blanks that pad a character
# variable to its length).
chr_rtrim <- function(x) {
  # a plain character vector of ASCII values: one pass in C++ that trims
  # each distinct value once (chr_trim.cpp); NULL for other bytes.  The
  # registered routine is called directly: the function layer does not use
  # the wrappers of cpp11.R (the lexer layer)
  if (is.character(x) && is.null(attributes(x))) {
    r <- .Call(`_sasonr_functions_chr_rtrim_cpp`, x)
    if (!is.null(r)) {
      return(r)
    }
  }
  d <- chr_distinct(x)
  if (is.null(d)) {
    return(sub(" +$", "", x))
  }
  t <- sub(" +$", "", d$u)
  # no distinct value has trailing blanks: the vector as it is (no spreading)
  if (identical(t, d$u)) {
    return(x)
  }
  chr_distinct_map(d, t)
}

# The distinct values of a plain character vector (no attributes) whose
# values are all ASCII (NA allowed): `u`, the distinct values in order of
# first appearance, `g`, the position in `u` of each value, and `rep`,
# whether a value repeats (else `u` is the vector itself).  A per-value
# function runs once per distinct value (a padded column repeats few values);
# without a byte outside ASCII equal strings are the same string, so the
# result of each value is the result of its distinct value.  NULL for short
# vectors, vectors with attributes and vectors with a byte outside ASCII.
# (One hash pass gives both `u` and `g`: collapse::qG(); unique() and a
# match() for the spreading took two.)
chr_distinct <- function(x) {
  if (!is.character(x) || length(x) < 32L || !is.null(attributes(x))) {
    return(NULL)
  }
  g <- collapse::qG(x, sort = FALSE, na.exclude = FALSE, return.groups = TRUE)
  u <- attr(g, "groups")
  if (!all(stringi::stri_enc_isascii(u), na.rm = TRUE)) {
    return(NULL)
  }
  attributes(g) <- NULL
  list(u = u, g = g, rep = length(u) < length(x))
}

# The values of a per-distinct-value result `r` (one element per `d$u`)
# spread to all values.
chr_distinct_map <- function(d, r) if (d$rep) r[d$g] else r

# The data set with chr_rtrim() applied to its character columns (what
# dplyr::mutate(df, dplyr::across(dplyr::where(is.character), chr_rtrim))
# gives, without the cost of a mutate() for every data set of a result).
chr_rtrim_cols <- function(df) {
  for (j in which(vapply(df, is.character, NA, USE.NAMES = FALSE))) {
    df[[j]] <- chr_rtrim(df[[j]])
  }
  df
}

# Character values as keys of a byte-wise order (radix order): SAS compares
# character values as if the shorter one were padded with blanks, so a value
# that goes on with a byte below the blank sorts before its prefix ('a' || '02'x
# before 'a').  Without such bytes the values without trailing blanks are in
# the same order.  With them every byte of a value becomes two: a byte that is
# not blank is followed by 02x; a blank by 01x when the next byte that is not
# blank is below the blank, else 03x; the value ends with blank 02x (the
# blanks that pad it).  A key is twice as long as its value plus two bytes;
# three vectorised substitutions, linear in the total length.  NA stays NA.
# A padded column repeats few values: the keys are made once per distinct
# value (chr_distinct()) and spread to all values.
chr_order_key <- function(x) {
  d <- chr_distinct(x)
  if (!is.null(d)) {
    k <- chr_order_key_trimmed(sub(" +$", "", d$u))
    if (identical(k, d$u)) {
      return(x)
    }
    return(chr_distinct_map(d, k))
  }
  chr_order_key_trimmed(chr_rtrim(x))
}

# chr_order_key() of values without their trailing blanks.
chr_order_key_trimmed <- function(x) {
  if (!any(grepl("[\001-\037]", x, useBytes = TRUE))) {
    return(x)
  }
  ok <- which(!is.na(x))
  k <- gsub("([^ ])", "\\1\002", x[ok], useBytes = TRUE)
  # a blank: the next byte that is not blank (in the value: trailing blanks
  # are gone) below the blank, or not
  k <- gsub(" (?= *[\001-\037])", " \001", k, perl = TRUE, useBytes = TRUE)
  k <- gsub(" (?!\001)", " \003", k, perl = TRUE, useBytes = TRUE)
  k <- paste(k, "\002", sep = " ")
  # keys compare byte by byte (a radix order needs a declared encoding)
  Encoding(k) <- "bytes"
  x[ok] <- k
  x
}

# Values with a byte outside ASCII.
chr_wide <- function(x) {
  # one value (row-wise code): its bytes, without compiling the pattern
  if (length(x) == 1L && is.character(x) && !is.na(x)) {
    return(any(charToRaw(x) > chr_ascii_max))
  }
  if (is.character(x)) {
    # a byte test without a pattern (NA: no byte outside ASCII)
    w <- !stringi::stri_enc_isascii(x)
    if (anyNA(w)) {
      w[is.na(w)] <- FALSE
    }
    return(w)
  }
  grepl("[^\\x01-\\x7f]", x, perl = TRUE, useBytes = TRUE)
}
chr_ascii_max <- as.raw(0x7f)

# One plain ASCII value: a character value of length 1, not missing, without
# attributes and without bytes outside ASCII (the single-value fast paths).
chr_ascii1 <- function(x) {
  is.character(x) &&
    length(x) == 1L &&
    !is.na(x) &&
    is.null(attributes(x)) &&
    !any(charToRaw(x) > chr_ascii_max)
}

# The number of characters of one plain ASCII value without its trailing
# blanks (chr_rtrim(), counted).
chr_ascii1_rtrim_n <- function(x) {
  r <- charToRaw(x)
  k <- length(r)
  while (k > 0L && r[k] == chr_blank_raw) {
    k <- k - 1L
  }
  k
}
chr_blank_raw <- as.raw(0x20)
# Blanks to pad with: element k + 1 has k blanks.
chr_blanks <- strrep(" ", 0:256)

# The UTF-8 text of values with bytes outside ASCII: not supported in an R
# session that is not UTF-8, nor for bytes that are not valid UTF-8.
chr_utf8 <- function(x) {
  if (!isTRUE(l10n_info()[["UTF-8"]])) {
    abort_unsupported(
      "a character value with bytes outside ASCII in an R session that is not UTF-8"
    )
  }
  x <- enc2utf8(x)
  if (!all(validUTF8(x))) {
    abort_unsupported("a character value whose bytes are not valid UTF-8")
  }
  x
}

# Number of bytes of each value (the storage length of a character value).
chr_bytes <- function(x) {
  d <- chr_distinct(x)
  if (!is.null(d)) {
    return(chr_distinct_map(d, nchar(d$u)))
  }
  wide <- chr_wide(x) & !is.na(x)
  if (!any(wide)) {
    return(nchar(x))
  }
  n <- nchar(x, type = "bytes")
  n[is.na(x)] <- NA_integer_
  n[wide] <- nchar(chr_utf8(x[wide]), type = "bytes")
  n
}

# The byte counts of the values for max() and any(): those of the distinct
# values when chr_distinct() applies (not one per value), else chr_bytes().
chr_bytes_set <- function(x) {
  d <- chr_distinct(x)
  if (!is.null(d)) {
    return(nchar(d$u))
  }
  chr_bytes(x)
}

# Byte semantics of the character functions (UTF-8 session) -----------------
#
# Positions, lengths, counts and character lists count bytes.  A value with
# bytes outside ASCII is mapped to "byte text" (one character U+0000 to U+00FF
# per byte), so that the character-level code of a function works on bytes;
# a character result is mapped back and must be valid UTF-8 (a result that
# leaves part of a multi-byte character fails loud).  Case folding (the I
# modifier) and the class modifiers recognise ASCII letters only.

# Does a call need byte text?  Not inside a call that already uses it.
chr_any_wide <- function(...) {
  if (isTRUE(.fn_state$chr_bytes)) {
    return(FALSE)
  }
  for (a in list(...)) {
    if (is.character(a) && any(chr_wide(a), na.rm = TRUE)) return(TRUE)
  }
  FALSE
}

chr_to_bytes <- function(x) {
  if (!is.character(x)) {
    return(x)
  }
  w <- chr_wide(x) & !is.na(x)
  if (!any(w)) {
    return(x)
  }
  y <- chr_utf8(x[w])
  # one code point per byte (raw values: no code page mapping of 0x80-0x9F):
  # the bytes read as ISO-8859-1, whose code points are the byte values
  x[w] <- iconv(y, from = "ISO-8859-1", to = "UTF-8")
  x
}

chr_from_bytes <- function(x, name) {
  if (!is.character(x)) {
    return(x)
  }
  w <- chr_wide(x) & !is.na(x)
  if (!any(w)) {
    return(x)
  }
  # code points above 255 (or invalid text) have no byte: NA
  y <- iconv(x[w], from = "UTF-8", to = "ISO-8859-1")
  Encoding(y) <- "UTF-8"
  if (anyNA(y) || !all(validUTF8(y))) {
    abort_unsupported(sprintf("%s with a result that cuts a multi-byte character", toupper(name)))
  }
  x[w] <- y
  x
}

# Call `f` with its character arguments as byte text; `chr` maps a character
# result back.
chr_bytes_call <- function(name, f, args, chr = FALSE) {
  args <- lapply(args, chr_to_bytes)
  old <- .fn_state$chr_bytes
  .fn_state$chr_bytes <- TRUE
  on.exit(.fn_state$chr_bytes <- old, add = TRUE)
  out <- do.call(f, args)
  .fn_state$chr_bytes <- old
  if (chr) chr_from_bytes(out, name) else out
}

# Case folding of ASCII letters only (the I modifier).
ascii_lower <- function(x) chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", x)
ascii_upper <- function(x) chartr("abcdefghijklmnopqrstuvwxyz", "ABCDEFGHIJKLMNOPQRSTUVWXYZ", x)

# sas_as_char() for values with bytes outside ASCII: the stored value is the
# first `len` bytes, padded with blanks to `len` bytes.  A cut inside a
# multi-byte character leaves bytes that are not a character: not supported.
sas_char_bytes <- function(x, len, wide) {
  len <- rep_len(len, length(x))
  out <- character(length(x))
  if (any(!wide)) {
    out[!wide] <- sas_as_char(x[!wide], len[!wide])
  }
  w <- which(wide)
  n <- len[w]
  if (anyNA(n) || any(n < 0)) {
    rlang::abort("sas_as_char(): a length that is missing or negative.", .internal = TRUE)
  }
  b <- chr_bytes_view(chr_utf8(x[w]))
  nb <- nchar(b)
  long <- nb > n
  if (any(long)) {
    t <- chr_bytes_back(substr(b[long], 1L, n[long]))
    cut <- !validUTF8(t)
    if (any(cut)) {
      abort_unsupported(sprintf(
        "a character value cut to %d bytes inside a multi-byte character",
        as.integer(n[long][which(cut)[1L]])
      ))
    }
    b[long] <- substr(b[long], 1L, n[long])
  }
  v <- chr_bytes_back(paste0(b, strrep(" ", pmax(0, n - nchar(b)))))
  out[w] <- v
  out
}

# Source text in UTF-8.  A string marked latin1 is read as ISO-8859-1 (the
# LATIN1 encoding, whose code points are the byte values): enc2utf8() would
# read it as CP1252 and turn the bytes 0x80-0x9F into other characters.
src_utf8 <- function(x) {
  l <- Encoding(x) == "latin1"
  if (any(l)) {
    x[l] <- iconv(x[l], "ISO-8859-1", "UTF-8")
  }
  enc2utf8(x)
}

# Values (valid UTF-8) as byte text: one character U+0000 to U+00FF per byte.
chr_bytes_view <- function(x) {
  # (ISO-8859-1, not R's "latin1", which may stand for CP1252)
  iconv(x, "ISO-8859-1", "UTF-8")
}

# Byte text back to the values whose bytes it holds (marked UTF-8).
chr_bytes_back <- function(x) {
  out <- iconv(x, "UTF-8", "ISO-8859-1")
  Encoding(out) <- "UTF-8"
  out
}

# A value as SAS character text: a number written with BEST12.  (A character
# NA passes through: the function layer has made it the blank value before,
# fn_layer_na_blank().)
as_sas_chr <- function(x) if (is.numeric(x)) fmt_best(x, 12L) else x

# Character values of the value layer (comparisons, IN, BETWEEN, MIN/MAX,
# FIRST./LAST., ||, sas_as_char()): NA is the blank value " " (the missing
# value of a $1 variable), as a SAS character value is never missing; the one
# place of this rule for the value layer, as fn_layer_na_blank() is for the
# function layer.  Trailing blanks then count as for any blank value.
chr_blank_na <- function(x) {
  if (is.character(x) && anyNA(x)) {
    x[is.na(x)] <- " "
  }
  x
}

# Character functions -----------------------------------------------------

strip_both <- function(x) {
  if (is.character(x) && all(validUTF8(x))) {
    out <- stringi::stri_trim_both(x, "[^\\u0020]")
    attributes(out) <- attributes(x)
    return(out)
  }
  sub("^ +", "", chr_rtrim(x))
}

# STRIP: remove the blanks matched by `pattern` with stringi/stringr.  The
# result keeps the attributes of `x`, as sub() does.  A value that is not
# valid UTF-8 (a latin1 value, or invalid bytes, which must stay an error)
# takes the base function `base`.
remove_blanks <- function(x, pattern, base) {
  if (!is.character(x) || !all(validUTF8(x))) {
    return(base(x))
  }
  out <- if (identical(pattern, "\\A +| +\\z")) {
    stringi::stri_trim_both(x, "[^\\u0020]")
  } else {
    stringr::str_remove_all(x, pattern)
  }
  attributes(out) <- attributes(x)
  out
}

# CAT, CATS, CATT and CATX write a numeric item with BEST32. (whole numbers)
# or BEST12. without blanks; missing values are written ('.', 'A'; under
# OPTIONS MISSING=' ' nothing).
cat_num_text <- function(a) {
  a[!is.na(a) & a == 0] <- 0
  whole <- !is.na(a) & a == trunc(a)
  code <- sas_miss_code(a)
  miss <- !is.na(code)
  num <- !miss
  out <- character(length(a))
  out[miss] <- trimws(miss_text(code[miss]), "left")
  # BEST32. of whole numbers, BEST12. of values with decimals, decided value
  # by value: each value is written in its own format only, so whether a
  # value fails loud does not depend on the other values of the vector.
  big <- num & abs(a) >= 1e32
  tiny <- num & !whole & abs(a) < 1e-5
  # BEST32.: exact digits of a whole number below 1E32; the engine for the rest
  i32 <- which(whole & !big)
  out[i32] <- sprintf("%.0f", a[i32])
  via32 <- which(whole & big)
  t32 <- fmt_best(a[via32], 32L)
  # BEST12. of the values with decimals (and of the whole numbers above 12
  # digits when some value has decimals)
  fi <- which(num & !whole & !tiny)
  # a value with decimals whose shortest exact text (at most 15 significant
  # digits) is longer than 12 characters is not written with BEST12.
  # (CATX('-', 123456789012.5) keeps every digit); the rule is not known
  if (length(fi)) {
    v <- a[fi]
    short <- rep(NA_character_, length(v))
    for (k in 1:15) {
      todo <- is.na(short)
      if (!any(todo)) {
        break
      }
      t <- sprintf("%.*g", k, v[todo])
      hit <- as.numeric(t) == v[todo]
      short[which(todo)[hit]] <- t[hit]
    }
    if (any(!is.na(short) & nchar(sprintf("%.15g", v)) > 12L & nchar(short) > 12L)) {
      abort_unsupported("CAT functions of a number with decimals and more than 12 digits")
    }
  }
  via12 <- sort(c(which(tiny), fi))
  t12 <- fmt_best(a[via12], 12L)
  out[via32] <- strip_both(t32)
  out[via12] <- strip_both(t12)
  out
}

cat_item <- function(a, trim) if (is.numeric(a)) cat_num_text(a) else trim(a)

# The result buffer of CAT, CATS, CATT and CATX is as long as the target
# variable (`.len`; 200 for a new variable or a value used in an expression).
# A longer result is blank, with the buffer WARNING, the NOTE on the left-most
# argument that does not fit and _ERROR_ = 1.  After five WARNINGs from one
# call a NOTE says that further WARNINGs from it are suppressed; the NOTE on
# the argument is still written.
#
# When the target variable is one of the arguments (`.self`, as in
# t = cats(t, c)), CATS fills a 200-byte buffer and the assignment truncates
# the value; a longer result of CAT, CATT or CATX in that case is not
# supported.
cat_fit <- function(
  out,
  .len,
  fname = NULL,
  args = NULL,
  .at = NULL,
  trim = identity,
  .self = FALSE
) {
  if (is.null(.len)) {
    return(out)
  }
  if (isTRUE(.self)) {
    if (!identical(fname, "cats") && any(nchar(out) > .len)) {
      abort_unsupported(sprintf(
        "%s result longer than its target variable when the target is also an argument",
        toupper(fname %||% "cat")
      ))
    }
    .len <- 200L
  }
  if (isTRUE(.fn_state$chr_bytes) && !is.null(fname)) {
    long <- nchar(out) > 200L
    if (any(long)) {
      .fn_sink$error()
      out[long] <- ""
    }
    return(cat_fit_bytes(out, .len, fname, args, .at, trim))
  }
  long <- which(nchar(out) > .len)
  if (!length(long)) {
    return(out)
  }
  if (isTRUE(.fn_state$where)) {
    for (i in long) {
      if (!identical(fname, "catx")) {
        cat_overflow_log(fname, nchar(out[i]), .len, .at)
      }
      out[i] <- NA_character_
    }
    return(out)
  }
  if (is.null(fname) || is.null(.at)) {
    # vectorised code (re-run row by row when _ERROR_ is set) or a value
    # without a call position: blank result and _ERROR_ only
    .fn_sink$error()
    out[long] <- ""
    return(out)
  }
  for (i in long) {
    v <- vapply(args, function(a) cat_item(a[min(i, length(a))], trim), "")
    argn <- which(cumsum(nchar(v)) > .len)[1]
    cat_overflow_log(fname, nchar(out[i]), .len, .at)
    note_invalid_arg(
      fname,
      argn,
      .at,
      lapply(args, function(a) a[min(i, length(a))]),
      NULL,
      numbered = TRUE,
      math = FALSE,
      trim = FALSE
    )
    out[i] <- ""
  }
  out
}

# The buffer WARNING of a CAT function call, written at most five times per
# call (the fifth time followed by a NOTE that further WARNINGs from the call
# are suppressed).
cat_overflow_log <- function(fname, n_correct, .len, .at) {
  rt <- .fn_sink$state()
  key <- paste(c(fname, .at), collapse = ":")
  k <- (rt$cat_warn[[key]] %||% 0L) + 1L
  rt$cat_warn[[key]] <- k
  if (k > 5L) {
    return(invisible())
  }
  .fn_sink$event(
    "cat.truncated",
    fn = toupper(fname),
    n_correct = n_correct,
    len = .len
  )
  if (k == 5L) {
    .fn_sink$event("cat.warning_suppressed", fn = toupper(fname))
  }
  invisible()
}

# A target variable shorter than the result of CAT, CATS or CATT, for values
# with bytes outside ASCII (byte text, `out`): when the cut falls inside a
# multi-byte character the result is blank, with the buffer WARNING, the NOTE
# on the left-most argument that does not fit and _ERROR_ = 1.  A cut between
# characters is not supported.
cat_fit_bytes <- function(out, .len, fname, args, .at, trim) {
  short <- nchar(out) > .len
  if (!any(short)) {
    return(out)
  }
  n <- max(lengths(args))
  for (i in which(short)) {
    nxt <- utf8ToInt(substr(out[i], .len + 1L, .len + 1L))
    # (vectorised code has no call position for the NOTE: not supported)
    if (!(nxt >= 0x80 && nxt < 0xC0) || is.null(.at)) {
      abort_unsupported(sprintf(
        "%s with a result longer than its target variable (bytes outside ASCII)",
        toupper(fname)
      ))
    }
    v <- vapply(args, function(a) cat_item(a[min(i, length(a))], trim), "")
    argn <- which(cumsum(nchar(v)) > .len)[1]
    .fn_sink$event(
      "cat.truncated",
      fn = toupper(fname),
      n_correct = nchar(out[i]),
      len = .len
    )
    note_invalid_arg(
      fname,
      argn,
      .at,
      lapply(args, function(a) chr_from_bytes(a[min(i, length(a))], fname)),
      NULL,
      numbered = TRUE,
      math = FALSE
    )
    out[i] <- ""
  }
  out
}

# SUBSTR counts positions and lengths in bytes (a UTF-8 session).  ASCII
# values: one byte per character.
substr_impl <- function(x, pos, len, .at, fname, where = FALSE) {
  # one plain ASCII value and valid whole-row arguments (row-wise code): the
  # part of the value, without the checks of the general case below
  if (
    is.numeric(pos) &&
      length(pos) == 1L &&
      !is.na(pos) &&
      (is.null(len) || (is.numeric(len) && length(len) == 1L && !is.na(len))) &&
      chr_ascii1(x)
  ) {
    n <- nchar(x)
    p <- trunc(pos)
    if (p >= 1 && p <= n) {
      if (is.null(len)) {
        return(substr(x, p, n))
      }
      l <- trunc(len)
      if (l > 0 && p + l - 1 <= n) {
        return(substr(x, p, p + l - 1))
      }
    }
  }
  x <- as_sas_chr(x)
  m <- max(length(x), length(pos), length(len))
  x <- rep_len(x, m)
  wide <- chr_wide(x) & !is.na(x)
  if (any(wide)) {
    x[wide] <- chr_utf8(x[wide])
  }
  n <- nchar(x, type = if (fname == "substr") "bytes" else "chars")
  pos <- rep_len(trunc(pos), m)
  # a position or length from 2^31 up to 1E300 stops SAS with an abnormal
  # error: not supported
  mid <- function(v) !is.na(v) & abs(v) >= 2^31 & abs(v) < 1e300
  if (any(mid(pos)) || (!is.null(len) && any(mid(as.numeric(len))))) {
    abort_unsupported(sprintf("%s with a position or length of 2^31 or more", toupper(fname)))
  }
  bad_pos <- is.na(pos) | pos < 1 | pos > n
  bad_len <- rep(FALSE, m)
  if (is.null(len)) {
    end <- n
  } else {
    len <- rep_len(trunc(len), m)
    # a nonpositive or missing length returns the remainder (a NOTE: invalid argument)
    bad_len <- !bad_pos & (is.na(len) | len <= 0 | pos + len - 1 > n)
    end <- ifelse(is.na(len) | len <= 0, n, pmin(pos + len - 1, n))
  }
  if (any(bad_len)) {
    note_invalid_arg(fname, 3L, .at)
  }
  if (any(bad_pos)) {
    note_invalid_arg(fname, 2L, .at)
  }
  out <- character(m)
  byte_cut <- fname == "substr" & wide & !bad_pos
  chr_cut <- !bad_pos & !byte_cut
  out[chr_cut] <- substr(x[chr_cut], pos[chr_cut], end[chr_cut])
  if (any(byte_cut)) {
    v <- chr_bytes_back(substr(chr_bytes_view(x[byte_cut]), pos[byte_cut], end[byte_cut]))
    # a start or end inside a multi-byte character leaves bytes that are not a
    # character: not supported
    cut <- !validUTF8(v)
    if (any(cut)) {
      i <- which(cut)[1L]
      abort_unsupported(sprintf(
        "SUBSTR from byte %d to byte %d inside a multi-byte character",
        as.integer(pos[byte_cut][i]),
        as.integer(end[byte_cut][i])
      ))
    }
    out[byte_cut] <- v
  }
  # an invalid position returns blank (a NOTE: invalid argument)
  if (where) {
    out[which(bad_pos)] <- NA_character_
  }
  out
}

sas_exist_one <- function(nm, type, .work, .at) {
  nm <- trimws(nm)
  if (is.na(nm) || !nzchar(nm)) {
    abort_unsupported("EXIST() of a missing or blank member name (not supported)")
  }
  # an explicit TYPE='ANY' is not a valid member type: EXIST returns 0
  if (!is.na(type) && identical(type, "ANY")) {
    return(0)
  }
  if (!is.na(type) && !identical(type, "DATA")) {
    abort_unsupported(paste0("EXIST() with TYPE='", type, "' (only DATA is supported)"))
  }
  dot <- regexpr("\\.", nm)
  if (dot > 0) {
    lib <- tolower(substr(nm, 1L, dot - 1L))
    mem <- substr(nm, dot + 1L, nchar(nm))
  } else {
    lib <- "work"
    mem <- nm
  }
  mem <- tolower(trimws(mem))
  if (!nzchar(mem)) {
    abort_unsupported("EXIST() with an empty member name (not supported)")
  }
  if (lib %in% c("work", "w")) {
    if (is.null(.work)) {
      abort_unsupported("EXIST() outside a DATA step environment")
    }
    return(as.numeric(mem %in% tolower(work_view_names(.work))))
  }
  if (lib == "sashelp") {
    # a member missing from the SASHELP directory may still be a SASHELP
    # member: only a member found there answers (1)
    if (fn_sashelp_has(mem)) {
      return(1)
    }
    abort_unsupported(paste0(
      "EXIST('SASHELP.",
      toupper(mem),
      "'): the member is not in the SASHELP directory ",
      "(EXIST cannot tell whether it is a SASHELP member)"
    ))
  }
  abort_unsupported(paste0(
    "EXIST('",
    toupper(lib),
    ".",
    toupper(mem),
    "') for a library other than WORK or SASHELP (not supported)"
  ))
}

rev_bytes_vec <- function(s, lens) {
  total <- sum(as.numeric(lens))
  if (total <= 6.4e7) {
    rev_big <- rawToChar(rev(charToRaw(paste0(s, collapse = ""))))
    Encoding(rev_big) <- "bytes"
    rlens <- rev(lens)
    ends <- cumsum(rlens)
    starts <- ends - rlens + 1L
    return(rev(substring(rev_big, starts, ends)))
  }
  out <- character(length(s))
  i <- 1L
  n <- length(s)
  while (i <= n) {
    acc <- 0
    j <- i
    while (j <= n && (j == i || acc + lens[j] <= 6.4e7)) {
      acc <- acc + lens[j]
      j <- j + 1L
    }
    idx <- i:(j - 1L)
    rev_big <- rawToChar(rev(charToRaw(paste0(s[idx], collapse = ""))))
    Encoding(rev_big) <- "bytes"
    rlens <- rev(lens[idx])
    ends <- cumsum(rlens)
    starts <- ends - rlens + 1L
    out[idx] <- rev(substring(rev_big, starts, ends))
    i <- j
  }
  out
}
