# Informats ----------------------------------------------------------------------

# fmt: skip
num_informats <- c(
  "w", "f", "best", "bestd", "comma", "commax", "dollar", "dollarx", "percent", "e", "date",
  "yymmdd", "mmddyy", "ddmmyy", "e8601da", "is8601da", "b8601da", "e8601dt", "is8601dt", "datetime",
  "time", "monyy", "anydtdte", "anydtdtm", "anydttme", "julian", "yymmn", "nlnum", "trailsgn",
  "e8601tm", "is8601tm", "hhmmss", "yyq", "bz", "hex"
)
char_informats <- c("", "char", "upcase", "quote", "hex")

infmt_known <- function(fmt) {
  if (!is.null(user_fmt(fmt$name, fmt$char, "invalue"))) {
    return(TRUE)
  }
  if (fmt$char) {
    return(fmt$name %in% char_informats)
  }
  nm <- if (fmt$name == "") "w" else fmt$name
  nm %in%
    num_informats ||
    (substr(nm, 1L, nchar(nm) - 1L) %in%
      c("yymmdd", "mmddyy", "ddmmyy") &&
      substring(nm, nchar(nm)) %in% names(sep_variants))
}

infmt_is_char <- function(fmt) {
  if (fmt$char) {
    return(TRUE)
  }
  FALSE
}

std_num_re <- "^[+-]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eEdD][+-]?[0-9]+)?$"

# grepl(std_num_re, t) for one string `t` (not missing), by its characters:
# a sign, digits with at most one decimal point (at least one digit), an
# exponent of E or D, an optional sign and digits.
std_num_is1 <- function(t) {
  k <- utf8ToInt(t)
  n <- length(k)
  if (anyNA(k)) {
    return(grepl(std_num_re, t))
  }
  i <- 1L
  if (n && (k[1L] == 43L || k[1L] == 45L)) {
    i <- 2L
  }
  nd <- 0L
  while (i <= n && k[i] >= 48L && k[i] <= 57L) {
    i <- i + 1L
    nd <- nd + 1L
  }
  if (i <= n && k[i] == 46L) {
    i <- i + 1L
    while (i <= n && k[i] >= 48L && k[i] <= 57L) {
      i <- i + 1L
      nd <- nd + 1L
    }
  }
  if (nd == 0L) {
    return(FALSE)
  }
  if (i > n) {
    return(TRUE)
  }
  if (!k[i] %in% c(69L, 101L, 68L, 100L)) {
    return(FALSE)
  }
  i <- i + 1L
  if (i <= n && (k[i] == 43L || k[i] == 45L)) {
    i <- i + 1L
  }
  ne <- 0L
  while (i <= n && k[i] >= 48L && k[i] <= 57L) {
    i <- i + 1L
    ne <- ne + 1L
  }
  ne > 0L && i > n
}

# Standard numeric read; returns list(v, ok)
read_std_num <- function(s, d) {
  t <- strip_both(s)
  if (!nzchar(t) || t == ".") {
    return(list(v = NA_real_, ok = TRUE))
  }
  if (nchar(t) == 2 && substr(t, 1, 1) == "." && grepl("^[A-Za-z_]$", substr(t, 2, 2))) {
    return(list(v = sas_na(t), ok = TRUE))
  }
  if (!grepl(std_num_re, t)) {
    return(list(v = NA_real_, ok = FALSE))
  }
  t2 <- chartr("dD", "ee", t)
  v <- as.numeric(t2)
  # implied decimals also apply to E notation without a decimal point ('1e3' with 8.2 is 10)
  if (!is.na(d) && d > 0 && !grepl(".", t, fixed = TRUE)) {
    v <- v / 10^d
  }
  if (!is.finite(v)) {
    return(list(v = NA_real_, ok = FALSE))
  }
  list(v = v, ok = TRUE)
}

# The number in the fields of the COMMA family (`mode` "comma": COMMA,
# DOLLAR, COMMAX, DOLLARX, PERCENT), of NLNUM and of TRAILSGN.  COMMA and
# NLNUM: a left parenthesis first makes the value negative; commas, blanks,
# dollar and percent signs, dashes after the first character and right
# parentheses are removed; NLNUM reads a trailing minus sign as the sign.
# TRAILSGN: a value in parentheses is negative, commas and blanks are
# removed, a trailing minus sign is the sign.  PERCENT divides by 100 when
# the field has a percent sign.
comma_clean <- function(t, pct_div, mode) {
  if (mode == "trailsgn") {
    # parentheses are not a sign: (12) is invalid
    neg <- rep(FALSE, length(t))
    t <- gsub("[, ]", "", t)
    trail <- endsWith(t, "-") & !startsWith(t, "-")
    t[trail] <- paste0("-", substr(t[trail], 1L, nchar(t[trail]) - 1L))
    return(list(t = t, neg = neg, pct = rep(FALSE, length(t))))
  }
  neg <- startsWith(t, "(")
  t[neg] <- substr(t[neg], 2L, nchar(t[neg]))
  pct <- pct_div & grepl("%", t, fixed = TRUE)
  lead <- startsWith(t, "-")
  trail <- mode == "nlnum" & !lead & grepl("-[,$%) ]*$", t)
  body <- ifelse(lead, substr(t, 2L, nchar(t)), t)
  # (a minus sign of an exponent stays: 1E-2 is 0.01)
  body <- gsub("(?<![EeDd])-", "", body, perl = TRUE)
  t <- paste0(ifelse(lead | trail, "-", ""), gsub("[,$%) ]", "", body))
  list(t = t, neg = neg, pct = pct)
}

month_num <- function(s) match(toupper(s), month_abb)

read_num_field <- function(s, fmt) {
  # the common fields of the INPUT statement first, as read_num_field_vec()
  # reads them: a plain decimal number (w.d, BESTw.) and a DATE9. date
  if (length(s) == 1L && !is.na(s)) {
    nm <- fmt$name
    if (nm %in% c("", "f", "best", "bestd")) {
      t <- strip_both(s)
      if (grepl("^-?[0-9]{1,15}(\\.[0-9]{0,15})?$", t)) {
        x <- as.numeric(t)
        d <- fmt$d
        if (!is.na(d) && d > 0 && !grepl(".", t, fixed = TRUE)) {
          x <- x / 10^d
        }
        return(list(v = x, ok = TRUE))
      }
    } else if (nm == "date") {
      t <- strip_both(s)
      if (grepl("^[0-9]{2}[A-Za-z]{3}[0-9]{4}$", t)) {
        x <- read_date9_vec(t)
        return(list(v = x, ok = !is.na(x)))
      }
    }
  }
  # any other field: the reading of all fields at once (read_num_field_vec());
  # a condition of the field is signalled
  r <- read_num_field_vec(s, fmt)
  if (!is.null(r$cond[[1L]])) {
    stop(r$cond[[1L]])
  }
  list(v = r$v, ok = r$ok)
}

read_char_field <- function(s, fmt, keep_lead = FALSE) {
  out <- switch(
    fmt$name,
    char = s,
    upcase = toupper(s),
    hex = read_hex_field(s, fmt),
    quote = {
      t <- strip_both(s)
      if (
        nchar(t) >= 2 &&
          substr(t, 1, 1) %in% c("'", "\"") &&
          substring(t, nchar(t)) == substr(t, 1, 1)
      ) {
        q <- substr(t, 1, 1)
        # doubled quotation marks inside become single ones
        t <- gsub(paste0(q, q), q, substr(t, 2L, nchar(t) - 1L), fixed = TRUE)
      } else {
        # a value that is not quoted keeps its leading blanks
        t <- s
      }
      t
    },
    {
      t <- if (keep_lead) s else sub("^ +", "", s)
      if (strip_both(t) == ".") "" else t
    }
  )
  out
}

# $HEXw.: two hex digits per byte, so w gives w/2 bytes of output; an odd
# number of digits is completed with 0.  A non-hex field is invalid data: the
# INPUT function gives a blank, _ERROR_ and "Invalid argument to function
# INPUT" without the mathematical-operations NOTE.  list(v, ok).
hex_field <- function(s, fmt) {
  w <- fmt$w
  if (is.na(w)) {
    w <- nchar(strip_both(s))
  }
  t <- substr(sub("^ +", "", s), 1L, w)
  if (nchar(t) %% 2L == 1L) {
    t <- paste(t, "0", sep = "")
  }
  if (!grepl("^[0-9A-Fa-f]*$", t)) {
    return(list(v = "", ok = FALSE))
  }
  if (!nzchar(t)) {
    return(list(v = "", ok = TRUE))
  }
  hi <- strtoi(substring(t, seq(1L, nchar(t), by = 2L), seq(2L, nchar(t), by = 2L)), 16L)
  # an R string cannot hold the byte 00
  if (any(hi == 0L)) {
    abort_unsupported("$HEX informat of the byte 00")
  }
  list(v = rawToChar(as.raw(hi)), ok = TRUE)
}

# the INPUT statement: invalid $HEX data is not supported there (only in the
# INPUT function), so it fails loud
read_hex_field <- function(s, fmt) {
  r <- hex_field(s, fmt)
  if (!r$ok) {
    abort_unsupported("invalid data for the $HEX informat in an INPUT statement (not supported)")
  }
  r$v
}

apply_user_invalue <- function(s, uf) {
  t <- strip_both(s)
  if (isTRUE(uf$upcase)) {
    t <- toupper(t)
  }
  e <- NULL
  for (en in uf$entries) {
    if (isTRUE(en$other)) {
      next
    }
    if (en$num_key) {
      r <- read_std_num(t, NA_integer_)
      if (!r$ok || is.na(r$v)) {
        next
      }
      v <- r$v
      lo_ok <- isTRUE(en$lo_low) || (if (en$lo_excl) v > en[["lo"]] else v >= en[["lo"]])
      hi_ok <- isTRUE(en$hi_high) || (if (en$hi_excl) v < en[["hi"]] else v <= en[["hi"]])
      if (lo_ok && hi_ok) {
        e <- en
        break
      }
    } else if (is.null(en[["hi"]])) {
      if (identical(chr_rtrim(en[["lo"]]), t)) {
        e <- en
        break
      }
    } else if (chr_cmp(t, chr_rtrim(en[["lo"]])) >= 0 && chr_cmp(t, chr_rtrim(en[["hi"]])) <= 0) {
      e <- en
      break
    }
  }
  if (is.null(e)) {
    for (en in uf$entries) {
      if (isTRUE(en$other)) e <- en
    }
  }
  if (is.null(e) || identical(e$action, "_same_")) {
    if (uf$char) {
      return(list(v = t, ok = TRUE))
    }
    return(read_std_num(t, NA_integer_))
  }
  if (identical(e$action, "_error_")) {
    return(list(v = if (uf$char) "" else NA_real_, ok = FALSE))
  }
  if (!is.null(e$value_miss)) {
    return(list(v = sas_na(e$value_miss), ok = TRUE))
  }
  list(v = e$value, ok = TRUE)
}

#' Read text with an informat (one value)
#' @return list(v, ok): the value and FALSE when the data are invalid.
#' @keywords internal
sas_informat_read <- function(s, fmt, keep_lead = FALSE) {
  uf <- user_fmt(fmt$name, fmt$char, "invalue")
  if (!is.null(uf)) {
    return(apply_user_invalue(s, uf))
  }
  if (fmt$char && fmt$name == "hex") {
    return(hex_field(s, fmt))
  }
  if (fmt$char) {
    return(list(v = read_char_field(s, fmt, keep_lead), ok = TRUE))
  }
  read_num_field(s, fmt)
}

# read_std_num() for many fields (none missing): list(v, ok) of vectors.
read_std_num_vec <- function(s, d) {
  t <- strip_both(s)
  # one field that is a number (row-wise code): the steps below for it
  if (length(t) == 1L && !is.na(t) && std_num_is1(t)) {
    x <- as.numeric(chartr("dD", "ee", t))
    if (!is.na(d) && d > 0 && !grepl(".", t, fixed = TRUE)) {
      x <- x / 10^d
    }
    if (is.finite(x) && (x == 0 || abs(x) >= sas_double_min)) {
      return(list(v = x, ok = TRUE))
    }
    return(list(v = NA_real_, ok = FALSE))
  }
  n <- length(t)
  v <- rep(NA_real_, n)
  ok <- rep(TRUE, n)
  blank <- !nzchar(t) | t == "."
  sm <- which(
    !blank &
      nchar(t) == 2L &
      substr(t, 1L, 1L) == "." &
      grepl("^[A-Za-z_]$", substr(t, 2L, 2L))
  )
  if (length(sm)) {
    v[sm] <- sas_missing_vec(t[sm])
  }
  rest <- which(!blank)
  rest <- rest[!rest %in% sm]
  num <- grepl(std_num_re, t[rest])
  ok[rest[!num]] <- FALSE
  j <- rest[num]
  x <- as.numeric(chartr("dD", "ee", t[j]))
  # implied decimals also apply to E notation without a decimal point
  if (!is.na(d) && d > 0) {
    nodot <- !grepl(".", t[j], fixed = TRUE)
    x[nodot] <- x[nodot] / 10^d
  }
  # a number below the smallest normal number is invalid data (1e-310)
  fin <- is.finite(x) & (x == 0 | abs(x) >= sas_double_min)
  v[j[fin]] <- x[fin]
  ok[j[!fin]] <- FALSE
  list(v = v, ok = ok)
}
# INPUT() reading all fields at once --------------------------------------------
#
# The vectorised counterpart of sas_informat_read() for the INPUT function
# (the INPUT statement keeps the field-by-field readers): every reader takes a
# character vector and returns list(v, ok, cond) with `cond` a list holding,
# per field, NULL or the condition the field-by-field reader signalled (fail
# loud, or an R error for a missing value given in R); the caller signals the
# condition of the first such field.

# Captured groups of a regular expression for all values: a character matrix
# (one column per group, "" for a group that did not take part, NA rows for
# values that do not match).  `pat` is a POSIX pattern of the field-by-field
# readers anchored with ^ and $; PCRE needs \z for its end and (?s) for '.'.
re_caps <- function(x, pat) {
  pcre <- paste0("(?s)", sub("\\$$", "\\\\z", pat))
  m <- regexpr(pcre, x, perl = TRUE)
  st <- attr(m, "capture.start")
  ln <- attr(m, "capture.length")
  out <- matrix(NA_character_, length(x), ncol(st))
  hit <- which(m > 0L)
  if (length(hit)) {
    for (j in seq_len(ncol(st))) {
      out <- `[<-`(
        out,
        hit,
        j,
        ifelse(
          st[hit, j] > 0L,
          substring(x[hit], st[hit, j], st[hit, j] + ln[hit, j] - 1L),
          ""
        )
      )
    }
  }
  out
}

# expand_year() for vectors: one- and two-digit years use the YEARCUTOFF
# window (1940-2039); `digits` is recycled to the years (one number of digits
# for all of them is allowed).
expand_year_vec <- function(y, digits) {
  digits <- rep_len(digits, length(y))
  ifelse(digits <= 2, ifelse(y < 40, 2000 + y, 1900 + y), y)
}

valid_ymd_vec <- function(y, m, d) {
  out <- rep(NA_real_, max(length(y), length(m), length(d)))
  y <- rep_len(y, length(out))
  m <- rep_len(m, length(out))
  d <- rep_len(d, length(out))
  ok <- !is.na(y) & !is.na(m) & !is.na(d)
  ok[ok] <- !(m[ok] < 1 | m[ok] > 12 | d[ok] < 1 | d[ok] > 31 | y[ok] < 1582 | y[ok] > 20000)
  i <- which(ok)
  v <- from_ymd(y[i], m[i], d[i])
  good <- !is.na(v) & fn_layer_impl[["day"]](v) == d[i]
  good[is.na(good)] <- FALSE
  out[i[good]] <- v[good]
  out
}

read_date9_vec <- function(t) {
  m <- re_caps(t, "^([0-9]{1,2})[-/ .]?([A-Za-z]{3})[-/ .]?([0-9]{2}|[0-9]{4})$")
  valid_ymd_vec(
    expand_year_vec(as.numeric(m[, 3]), nchar(m[, 3])),
    month_num(m[, 2]),
    as.numeric(m[, 1])
  )
}

# Dates of three numeric fields in the order `order` ("ymd", "mdy", "dmy"):
# the fixed forms (yyyy-mm-dd for ymd, mm-dd-yyyy for the others, any
# separator that is not a letter or digit; eight and six digits) are read
# from their bytes at once (read_date3_fixed()); other texts go to
# read_date3_general().
read_date3_vec <- function(t, order) {
  if (!length(t)) {
    return(numeric())
  }
  out <- rep(NA_real_, length(t))
  done <- rep(FALSE, length(t))
  nb <- nchar(t, "bytes")
  for (len in c(10L, 8L, 6L)) {
    i <- which(nb == len)
    if (length(i)) {
      r <- read_date3_fixed(t[i], order, len)
      if (!is.null(r)) {
        out[i[r$ok]] <- r$v[r$ok]
        done[i[r$ok]] <- TRUE
      }
    }
  }
  if (!all(done)) {
    j <- which(!done)
    out[j] <- read_date3_general(t[j], order)
  }
  out
}

# Texts of `len` bytes (all of them): list(ok, v) with `ok` the texts of the
# fixed form, `v` their values; NULL when the bytes do not line up (texts
# whose encoding paste() changes).
read_date3_fixed <- function(t, order, len) {
  b <- charToRaw(paste(t, collapse = ""))
  if (length(b) != len * length(t)) {
    return(NULL)
  }
  b <- matrix(as.integer(b), nrow = len) - 48L
  # field positions (rows of b) and separator positions
  if (len == 10L) {
    if (order == "ymd") {
      f <- list(1:4, 6:7, 9:10)
      sep <- c(5L, 8L)
    } else {
      f <- list(1:2, 4:5, 7:10)
      sep <- c(3L, 6L)
    }
  } else if (len == 8L) {
    f <- if (order == "ymd") list(1:4, 5:6, 7:8) else list(1:2, 3:4, 5:8)
    sep <- integer()
  } else {
    f <- list(1:2, 3:4, 5:6)
    sep <- integer()
  }
  dig <- unlist(f)
  ok <- colSums(b[dig, , drop = FALSE] < 0L | b[dig, , drop = FALSE] > 9L) == 0L
  if (length(sep)) {
    # an ASCII byte that is not a letter or digit (bytes are minus 48 here)
    for (k in sep) {
      v <- b[k, ] + 48L
      ok <- ok &
        v >= 1L &
        v <= 127L &
        !(v >= 48L & v <= 57L) &
        !(v >= 65L & v <= 90L) &
        !(v >= 97L & v <= 122L)
    }
  }
  val <- function(rows) {
    out <- b[rows[1L], ]
    for (r in rows[-1L]) {
      out <- out * 10L + b[r, ]
    }
    out
  }
  yi <- switch(order, ymd = 1L, 3L)
  mi <- switch(order, ymd = 2L, mdy = 1L, dmy = 2L)
  di <- switch(order, ymd = 3L, mdy = 2L, dmy = 1L)
  y <- val(f[[yi]])
  m <- val(f[[mi]])
  d <- val(f[[di]])
  if (length(f[[yi]]) == 2L) {
    y <- y + 1900L + 100L * (y < 40L)
  }
  v <- rep(NA_real_, length(t))
  # years 1582-3999 by make_date(); other years, months and days by
  # valid_ymd_vec()
  inr <- ok & y >= 1582L & y <= 3999L & m >= 1L & m <= 12L & d >= 1L & d <= 31L
  i <- which(inr)
  if (length(i)) {
    v[i] <- as.numeric(lubridate::make_date(y[i], m[i], d[i])) + 3653
  }
  j <- which(ok & !inr)
  if (length(j)) {
    v[j] <- valid_ymd_vec(as.numeric(y[j]), as.numeric(m[j]), as.numeric(d[j]))
  }
  list(ok = ok, v = v)
}

read_date3_general <- function(t, order) {
  n <- length(t)
  parts <- matrix(NA_character_, n, 3L)
  dig <- grepl("^[0-9]+$", t)
  len <- nchar(t)
  p8 <- dig & len == 8L
  p6 <- dig & len == 6L
  if (order == "ymd") {
    parts <- `[<-`(
      parts,
      p8,
      ,
      cbind(substr(t[p8], 1, 4), substr(t[p8], 5, 6), substr(t[p8], 7, 8))
    )
  } else {
    parts <- `[<-`(
      parts,
      p8,
      ,
      cbind(substr(t[p8], 1, 2), substr(t[p8], 3, 4), substr(t[p8], 5, 8))
    )
  }
  parts <- `[<-`(parts, p6, , cbind(substr(t[p6], 1, 2), substr(t[p6], 3, 4), substr(t[p6], 5, 6)))
  oth <- which(!dig)
  if (length(oth)) {
    parts <- `[<-`(
      parts,
      oth,
      ,
      re_caps(
        t[oth],
        "^([0-9]{1,4})[^0-9A-Za-z]+([0-9]{1,2}|[A-Za-z]{3})[^0-9A-Za-z]+([0-9]{1,4})$"
      )
    )
  }
  num <- function(s) {
    out <- suppressWarnings(as.numeric(s))
    mon <- grepl("^[A-Za-z]{3}$", s)
    out[mon] <- month_num(s[mon])
    out
  }
  yi <- switch(order, ymd = 1L, 3L)
  mi <- switch(order, ymd = 2L, mdy = 1L, dmy = 2L)
  di <- switch(order, ymd = 3L, mdy = 2L, dmy = 1L)
  py <- parts[, yi]
  out <- valid_ymd_vec(
    expand_year_vec(as.numeric(py), nchar(py)),
    num(parts[, mi]),
    num(parts[, di])
  )
  out[!nchar(py) %in% c(1L, 2L, 4L)] <- NA_real_
  out
}

# `overflow = TRUE`: minutes above 59 and seconds of 60 or more add up
# (10:61 is 11:01, as ANYDTTME and ANYDTDTM read them); otherwise invalid.
# Attribute "carry": the values with AM or PM whose parts would add up (not
# supported).
read_time_vec <- function(t, overflow = FALSE) {
  t <- toupper(t)
  ampm <- ifelse(grepl("(AM|PM)$", t), substring(t, nchar(t) - 1L), "")
  ap <- nzchar(ampm)
  t[ap] <- trimws(substr(t[ap], 1L, nchar(t[ap]) - 2L))
  m <- re_caps(t, "^([0-9]{1,2})[:.]([0-9]{1,2})([:.]([0-9]{1,2}(\\.[0-9]*)?))?$")
  hh <- is.na(m[, 1]) & grepl("^[0-9]{1,2}$", t)
  m <- `[<-`(m, hh, , cbind(t[hh], "0", "", "", ""))
  h <- as.numeric(m[, 1])
  mi <- as.numeric(m[, 2])
  s <- ifelse(!is.na(m[, 4]) & nzchar(m[, 4]), suppressWarnings(as.numeric(m[, 4])), 0)
  out <- h * 3600 + mi * 60 + s
  h <- ifelse(ampm == "PM" & h < 12, h + 12, ifelse(ampm == "AM" & h == 12, 0, h))
  out <- h * 3600 + mi * 60 + s
  out[is.na(m[, 1]) | (!overflow & (mi > 59 | s >= 60))] <- NA_real_
  carry <- overflow & ap & !is.na(out) & (mi > 59 | s >= 60)
  carry[is.na(carry)] <- FALSE
  out[carry] <- NA_real_
  attr(out, "carry") <- carry
  out
}

# An ISO 8601 date and time.  Attribute "range": the values written in the
# form but with an hour above 23, minutes above 59 or seconds of 60 or more
# (their value here is the sum of the parts, hour 24 the next day, or missing).
read_iso_dt_vec <- function(t) {
  m <- re_caps(
    t,
    "^([0-9]{4})-([0-9]{2})-([0-9]{2})[T ]([0-9]{2}):([0-9]{2})(:([0-9]{2}(\\.[0-9]*)?))?$"
  )
  dd <- valid_ymd_vec(as.numeric(m[, 1]), as.numeric(m[, 2]), as.numeric(m[, 3]))
  s <- ifelse(!is.na(m[, 7]) & nzchar(m[, 7]), suppressWarnings(as.numeric(m[, 7])), 0)
  h <- as.numeric(m[, 4])
  mi <- as.numeric(m[, 5])
  out <- dd * 86400 + h * 3600 + mi * 60 + s
  range <- !is.na(dd) & (h > 23 | mi > 59 | s >= 60)
  range[is.na(range)] <- FALSE
  out[is.na(m[, 1]) | h > 24 | mi > 59 | s >= 60] <- NA_real_
  attr(out, "range") <- range
  out
}

read_datetime_vec <- function(t, overflow = FALSE) {
  m <- re_caps(t, "^([0-9]{1,2}[-/ ]?[A-Za-z]{3}[-/ ]?([0-9]{4}|[0-9]{2}))(([: ]|:[ ]*)(.*))?$")
  dd <- read_date9_vec(gsub("[-/ ]", "", m[, 1]))
  tm <- rep(0, length(t))
  has <- !is.na(m[, 5]) & nzchar(m[, 5])
  tv <- read_time_vec(trimws(m[has, 5]), overflow)
  tm[has] <- tv
  carry <- rep(FALSE, length(t))
  carry[has] <- attr(tv, "carry")
  out <- dd * 86400 + tm
  out[is.na(m[, 1])] <- NA_real_
  # values whose time would add up with AM or PM (read_time_vec())
  attr(out, "carry") <- carry & !is.na(m[, 1])
  out
}

read_anydate_vec <- function(t) {
  out <- read_date9_vec(t)
  try_next <- function(f) {
    i <- which(is.na(out))
    if (length(i)) out[i] <<- f(t[i])
  }
  try_next(function(s) {
    v <- rep(NA_real_, length(s))
    k <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", s)
    v[k] <- read_date3_vec(s[k], "ymd")
    v
  })
  try_next(function(s) floor(read_iso_dt_vec(s) / 86400))
  try_next(function(s) {
    v <- read_datetime_vec(s)
    ifelse(is.na(v) | !grepl(":", s, fixed = TRUE), NA_real_, floor(v / 86400))
  })
  try_next(function(s) {
    v <- rep(NA_real_, length(s))
    k <- grepl("^[0-9]{8}$", s)
    k[k] <- as.numeric(substr(s[k], 1, 4)) > 1581
    v[k] <- read_date3_vec(s[k], "ymd")
    v
  })
  try_next(function(s) {
    # Julian yyyyddd (2012024 is 24 January 2012)
    v <- rep(NA_real_, length(s))
    k <- which(grepl("^[0-9]{7}$", s))
    y <- as.numeric(substr(s[k], 1, 4))
    dd <- as.numeric(substr(s[k], 5, 7))
    leap <- y %% 4 == 0 & (y %% 100 != 0 | y %% 400 == 0)
    ok <- !(y < 1582 | dd < 1 | dd > ifelse(leap, 366, 365))
    v[k[ok]] <- valid_ymd_vec(y[ok], 1, 1) + dd[ok] - 1
    v
  })
  try_next(function(s) {
    v <- rep(NA_real_, length(s))
    k <- grepl("^[0-9]{4}[^0-9][0-9]{1,2}[^0-9][0-9]{1,2}$", s)
    v[k] <- read_date3_vec(s[k], "ymd")
    v
  })
  try_next(function(s) read_date3_vec(s, "mdy"))
  try_next(function(s) read_date3_vec(s, "dmy"))
  try_next(function(s) {
    m <- re_caps(s, "^([A-Za-z]{3})[-/ ]?([0-9]{4}|[0-9]{2})$")
    valid_ymd_vec(expand_year_vec(as.numeric(m[, 2]), nchar(m[, 2])), month_num(m[, 1]), 1)
  })
  try_next(function(s) {
    m <- re_caps(s, "^([0-9]{4})-([0-9]{2})$")
    valid_ymd_vec(as.numeric(m[, 1]), as.numeric(m[, 2]), 1)
  })
  # a year and a quarter (20Q3 is 1 July 2020)
  try_next(function(s) {
    m <- re_caps(s, "^([0-9]{2}|[0-9]{4})[Qq]([1-4])$")
    valid_ymd_vec(
      expand_year_vec(as.numeric(m[, 1]), nchar(m[, 1])),
      (as.numeric(m[, 2]) - 1) * 3 + 1,
      1
    )
  })
  out
}

read_comma_num_vec <- function(s, d, swap = FALSE, pct_div = FALSE, mode = "comma") {
  t <- strip_both(s)
  n <- length(t)
  v <- rep(NA_real_, n)
  ok <- rep(TRUE, n)
  live <- which(!(!nzchar(t) | t == "."))
  t <- t[live]
  if (swap) {
    t <- chartr(",.", ".,", t)
  }
  cl <- comma_clean(t, pct_div, mode)
  t <- cl$t
  neg <- cl$neg
  pct <- cl$pct
  r <- read_std_num_vec(t, d)
  x <- r$v
  adj <- r$ok & !is.na(x)
  x[adj & neg] <- -x[adj & neg]
  x[adj & pct] <- x[adj & pct] / 100
  v[live] <- x
  ok[live] <- r$ok
  list(v = v, ok = ok)
}

read_hex_num_vec <- function(t, w) {
  n <- length(t)
  v <- rep(NA_real_, n)
  ok <- rep(FALSE, n)
  cond <- vector("list", n)
  hex <- grepl("^[0-9A-Fa-f]+$", t)
  if (identical(as.integer(w), 16L)) {
    short <- which(hex & nchar(t) != 16L)
    if (length(short)) {
      cond[short] <- list(unsupported_cond(
        "HEX16. informat with fewer than 16 hexadecimal digits"
      ))
    }
    i <- which(hex & nchar(t) == 16L)
    if (length(i)) {
      st <- rep(seq(1L, 15L, 2L), length(i))
      b <- as.raw(strtoi(substring(rep(t[i], each = 8L), st, st + 1L), 16L))
      x <- readBin(b, "double", n = length(i), size = 8L, endian = "big")
      # NaN / infinity bit patterns are not supported
      fin <- is.finite(x)
      v[i[fin]] <- x[fin]
      ok[i[fin]] <- TRUE
      if (!all(fin)) {
        cond[i[!fin]] <- list(unsupported_cond("HEX16. informat of an infinity or NaN bit pattern"))
      }
    }
    return(list(v = v, ok = ok, cond = cond))
  }
  long <- which(hex & nchar(t) > 13L)
  if (length(long)) {
    cond[long] <- list(unsupported_cond(paste0(
      "HEX",
      w,
      ". informat with more than 13 hexadecimal digits"
    )))
  }
  i <- which(hex & nchar(t) <= 13L)
  x <- numeric(length(i))
  len <- nchar(t[i])
  for (j in seq_len(13L)) {
    k <- len >= j
    x[k] <- x[k] * 16 + strtoi(substr(t[i][k], j, j), 16L)
  }
  v[i] <- x
  ok[i] <- TRUE
  list(v = v, ok = ok, cond = cond)
}

read_num_field_vec <- function(s, fmt) {
  n <- length(s)
  cond <- vector("list", n)
  nm <- if (fmt$name %in% c("", "f", "best", "bestd")) "w" else fmt$name
  d <- fmt$d
  t <- strip_both(s)
  v <- rep(NA_real_, n)
  ok <- rep(TRUE, n)
  # a missing value (from R code): the field-by-field reader stopped on it
  if (anyNA(t)) {
    cond[is.na(t)] <- list(simpleError("missing value where TRUE/FALSE needed"))
  }
  bz0 <- nm == "bz" & !is.na(t) & nzchar(s) & !nzchar(t)
  v[bz0] <- 0
  live <- which(!is.na(t) & !bz0 & !(!nzchar(t) | t == "."))
  if (!length(live)) {
    return(list(v = v, ok = ok, cond = cond))
  }
  sl <- s[live]
  tl <- t[live]
  put <- function(r) {
    v[live] <<- r$v
    ok[live] <<- r$ok
    if (!is.null(r$cond)) cond[live] <<- r$cond
  }
  if (nm %in% c("w", "e")) {
    put(read_std_num_vec(sl, d))
  } else if (nm == "bz") {
    put(read_std_num_vec(gsub(" ", "0", sl), d))
  } else if (nm == "hex") {
    put(read_hex_num_vec(tl, fmt$w))
  } else if (nm %in% c("comma", "dollar", "trailsgn", "commax", "dollarx", "percent", "nlnum")) {
    if (nm == "trailsgn") {
      plus <- grepl("\\+$", tl)
      sl[plus] <- sub("\\+\\s*$", "", sl[plus])
    }
    put(read_comma_num_vec(
      sl,
      d,
      swap = nm %in% c("commax", "dollarx"),
      pct_div = nm == "percent",
      mode = if (nm %in% c("trailsgn", "nlnum")) nm else "comma"
    ))
  } else {
    base <- nm
    if (substr(nm, 1L, nchar(nm) - 1L) %in% c("yymmdd", "mmddyy", "ddmmyy")) {
      base <- substr(nm, 1L, nchar(nm) - 1L)
    }
    x <- rep(NA_real_, length(tl))
    xok <- NULL
    xcond <- vector("list", length(tl))
    switch(
      base,
      date = {
        x <- read_date9_vec(tl)
        # a date followed by a colon (a datetime cut by the width): not known
        dc <- which(grepl("^[0-9]{1,2}[A-Za-z]{3}[0-9]{2,4}:", tl))
        if (length(dc)) {
          xcond[dc] <- list(unsupported_cond(paste0(
            "informat ",
            fmt$text,
            " of a date and a time"
          )))
        }
      },
      yymmdd = {
        x <- read_date3_vec(tl, "ymd")
      },
      mmddyy = {
        x <- read_date3_vec(tl, "mdy")
      },
      ddmmyy = {
        x <- read_date3_vec(tl, "dmy")
      },
      e8601da = ,
      is8601da = {
        k <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", tl)
        x[k] <- read_date3_vec(tl[k], "ymd")
      },
      b8601da = {
        k <- grepl("^[0-9]{8}$|^[0-9]{4}-[0-9]{2}-[0-9]{2}$", tl)
        x[k] <- read_date3_vec(tl[k], "ymd")
        # a year and a month (202403, 2024-03): the first day of the month
        ym <- re_caps(tl, "^([0-9]{4})-?([0-9]{2})$")
        k <- which(!is.na(ym[, 1]))
        x[k] <- valid_ymd_vec(as.numeric(ym[k, 1]), as.numeric(ym[k, 2]), 1)
      },
      e8601dt = ,
      is8601dt = {
        x <- read_iso_dt_vec(tl)
        # an hour above 23, minutes above 59, seconds of 60 or more: missing
        # without an error
        rg <- attr(x, "range")
        x <- as.vector(x)
        x[rg] <- NA_real_
        xok <- !is.na(x) | rg
      },
      datetime = {
        x <- read_datetime_vec(tl)
      },
      time = {
        # a leading minus sign is allowed; digits alone (no separator) are invalid
        neg <- startsWith(tl, "-")
        tt <- ifelse(neg, substring(tl, 2L), tl)
        x <- read_time_vec(tt)
        x[neg] <- -x[neg]
        x[grepl("^[0-9]+$", tt)] <- NA_real_
        # a value that ends with a period (1:02:03.) is invalid
        x[endsWith(tt, ".")] <- NA_real_
      },
      e8601tm = ,
      is8601tm = {
        # only hh:mm and hh:mm:ss[.fff] with two-digit parts; an hour above
        # 23, minutes above 59 or seconds of 60 or more: missing without an
        # error
        m <- re_caps(tl, "^([0-9]{2}):([0-9]{2})(:([0-9]{2})(\\.[0-9]*)?)?$")
        form <- !is.na(m[, 1])
        x <- read_time_vec(tl, overflow = TRUE)
        x[!form] <- NA_real_
        sec <- ifelse(!is.na(m[, 4]) & nzchar(m[, 4]), suppressWarnings(as.numeric(m[, 4])), 0)
        rg <- form & (as.numeric(m[, 1]) > 23 | as.numeric(m[, 2]) > 59 | sec >= 60)
        rg[is.na(rg)] <- FALSE
        x[rg] <- NA_real_
        xok <- !is.na(x) | rg
      },
      hhmmss = {
        dg <- grepl("^[0-9]+$", tl)
        t2 <- tl[dg]
        t2 <- ifelse(nchar(t2) %% 2 == 1, paste0("0", t2), t2)
        len <- nchar(t2)
        p1 <- as.numeric(substr(t2, 1, 2))
        p2 <- ifelse(len >= 4L, as.numeric(substr(t2, 3, 4)), 0)
        p3 <- ifelse(len >= 6L, as.numeric(substr(t2, 5, 6)), 0)
        x[dg] <- ifelse(len > 6L | p2 > 59 | p3 > 59, NA_real_, p1 * 3600 + p2 * 60 + p3)
        # other values: a leading minus sign, parts separated by colons, a
        # fraction of the last part; AM/PM and periods as separators are
        # invalid
        nd <- which(!dg)
        neg <- startsWith(tl[nd], "-")
        tt <- ifelse(neg, substring(tl[nd], 2L), tl[nd])
        y <- floor(read_time_vec(tt))
        y[neg] <- -y[neg]
        y[!grepl("^[0-9]+(:[0-9]+){1,2}(\\.[0-9]*)?$", tt)] <- NA_real_
        x[nd] <- y
      },
      monyy = {
        m <- re_caps(tl, "^([A-Za-z]{3})[-/ ]?([0-9]{4}|[0-9]{2})$")
        x <- valid_ymd_vec(expand_year_vec(as.numeric(m[, 2]), nchar(m[, 2])), month_num(m[, 1]), 1)
      },
      yymmn = {
        k6 <- grepl("^[0-9]{6}$", tl)
        k4 <- grepl("^[0-9]{4}$", tl)
        x[k6] <- valid_ymd_vec(
          as.numeric(substr(tl[k6], 1, 4)),
          as.numeric(substr(tl[k6], 5, 6)),
          1
        )
        x[k4] <- valid_ymd_vec(
          expand_year_vec(as.numeric(substr(tl[k4], 1, 2)), 2),
          as.numeric(substr(tl[k4], 3, 4)),
          1
        )
      },
      yyq = {
        m <- re_caps(tl, "^([0-9]{2}|[0-9]{4})[Qq]([1-4])$")
        x <- valid_ymd_vec(
          expand_year_vec(as.numeric(m[, 1]), nchar(m[, 1])),
          (as.numeric(m[, 2]) - 1) * 3 + 1,
          1
        )
      },
      julian = {
        k <- which(grepl("^[0-9]{5}$|^[0-9]{7}$", tl))
        yd <- nchar(tl[k]) - 3L
        y <- expand_year_vec(as.numeric(substr(tl[k], 1, yd)), yd)
        dd <- as.numeric(substring(tl[k], yd + 1L))
        st <- valid_ymd_vec(y, 1, 1)
        good <- !(dd < 1 | dd > 366 | fn_layer_impl[["year"]](st + dd - 1) != y)
        x[k[good %in% TRUE]] <- st[good %in% TRUE] + dd[good %in% TRUE] - 1
        # a missing start year: the field-by-field reader stopped on it
        xcond[k[is.na(good)]] <- list(simpleError("missing value where TRUE/FALSE needed"))
      },
      anydtdte = {
        x <- read_anydate_vec(tl)
      },
      anydtdtm = {
        # a time alone is a datetime on 1 January 1960
        tonly <- grepl("^[0-9]{1,2}:[0-9]{2}(:[0-9]{2}(\\.[0-9]*)?)?$", tl)
        x[tonly] <- read_time_vec(tl[tonly], overflow = TRUE)
        # other times (a minus sign, AM/PM, one-digit minutes)
        ot <- anydt_time_vec(tl)
        carry <- attr(ot, "carry")
        tonly <- tonly | !is.na(ot)
        x[tonly & is.na(x)] <- ot[tonly & is.na(x)]
        r <- which(!tonly)
        y <- read_iso_dt_vec(tl[r])
        # an ISO 8601 value with a part out of range: missing without an error
        rg <- attr(y, "range")
        y <- as.vector(y)
        y[rg] <- NA_real_
        k <- is.na(y) & !rg
        dtv <- read_datetime_vec(tl[r][k], overflow = TRUE)
        carry[r[k]] <- carry[r[k]] | attr(dtv, "carry")
        y[k] <- dtv
        k <- is.na(y) & !rg
        dd <- anydt_date_alone(tl[r][k], xcond, r[k], fmt)
        xcond <- attr(dd, "cond")
        y[k] <- ifelse(is.na(dd), NA_real_, dd * 86400)
        x[r] <- y
        # a value that ends with a period (a fraction cut by the width) is invalid
        x[endsWith(tl, ".")] <- NA_real_
        xok <- (!is.na(x) | tonly | seq_along(tl) %in% r[rg]) & !endsWith(tl, ".")
        xcond[which(carry)] <- list(anydt_carry_cond(fmt))
      },
      anydttme = {
        x <- anydt_time_vec(tl)
        carry <- attr(x, "carry")
        x <- as.vector(x)
        k <- which(is.na(x))
        dtv <- read_iso_dt_vec(tl[k])
        rg <- which(attr(dtv, "range"))
        if (length(rg)) {
          xcond[k[rg]] <- list(unsupported_cond(paste0(
            "informat ",
            fmt$text,
            " of an ISO 8601 datetime with a part out of range"
          )))
        }
        dtv <- as.vector(dtv)
        j <- is.na(dtv)
        dtv[j] <- read_datetime_vec(tl[k][j])
        x[k] <- ifelse(is.na(dtv), NA_real_, dtv - floor(dtv / 86400) * 86400)
        # a date alone is the time 0
        k <- which(is.na(x))
        dd <- anydt_date_alone(tl[k], xcond, k, fmt)
        xcond <- attr(dd, "cond")
        x[k] <- ifelse(is.na(dd), NA_real_, 0)
        xcond[which(carry)] <- list(anydt_carry_cond(fmt))
      },
      {
        xcond[] <- list(unsupported_cond(paste0("informat ", fmt$text)))
      }
    )
    put(list(v = x, ok = xok %||% !is.na(x), cond = xcond))
  }
  list(v = v, ok = ok, cond = cond)
}

# A date alone read by ANYDTDTM or ANYDTTME (read_anydate_vec()): three
# one-digit numbers separated by commas (1,2,3, the measured form) are
# invalid; other values with a comma are not known (their condition in `cond`
# at rows `rows`, returned as attribute "cond").
anydt_date_alone <- function(t, cond, rows, fmt) {
  dd <- read_anydate_vec(t)
  comma <- grepl(",", t, fixed = TRUE)
  dd[comma] <- NA_real_
  odd <- which(comma & !grepl("^[0-9],[0-9],[0-9]$", t))
  if (length(odd)) {
    cond[rows[odd]] <- list(unsupported_cond(paste0(
      "informat ",
      fmt$text,
      " of a value with a comma"
    )))
  }
  attr(dd, "cond") <- cond
  dd
}

# A time of the ANYDT informats: TIME's reading (a minus sign, AM/PM) of the
# values with a colon; periods as separators (23.59.59) are invalid.
anydt_time_vec <- function(t) {
  neg <- startsWith(t, "-")
  tt <- ifelse(neg, substring(t, 2L), t)
  x <- read_time_vec(tt, overflow = TRUE)
  # parts that add up: only without a sign and without AM or PM (attribute
  # "carry": the other values whose parts would add up, not supported)
  carry <- attr(x, "carry") | (neg & !is.na(x) & is.na(read_time_vec(tt)))
  x <- as.vector(x)
  x[neg] <- -x[neg]
  x[carry] <- NA_real_
  bad <- !grepl(":", tt, fixed = TRUE) | grepl("^[0-9]+\\.[0-9]+\\.", tt)
  x[bad] <- NA_real_
  attr(x, "carry") <- carry & !bad
  x
}

# The condition of the ANYDTTME / ANYDTDTM values whose parts would add up
# with a sign or AM/PM (anydt_time_vec(), read_datetime_vec()).
anydt_carry_cond <- function(fmt) {
  unsupported_cond(paste0(
    "informat ",
    fmt$text,
    " of a time with AM, PM or a sign whose minutes or seconds are out of range"
  ))
}

read_char_field_vec <- function(s, fmt, keep_lead = FALSE) {
  n <- length(s)
  cond <- vector("list", n)
  out <- switch(
    fmt$name,
    char = s,
    upcase = toupper(s),
    quote = {
      t <- strip_both(s)
      q1 <- substr(t, 1L, 1L)
      lit <- nchar(t) >= 2 & q1 %in% c("'", "\"") & substring(t, nchar(t)) == q1
      lit <- lit %in% TRUE
      body <- substr(t, 2L, nchar(t) - 1L)
      sq <- lit & q1 == "'"
      dq <- lit & q1 == "\""
      # doubled quotation marks inside become single ones
      t[sq] <- gsub("''", "'", body[sq], fixed = TRUE)
      t[dq] <- gsub("\"\"", "\"", body[dq], fixed = TRUE)
      # a value that is not quoted keeps its leading blanks
      t[!lit] <- s[!lit]
      t
    },
    {
      t <- if (keep_lead) s else sub("^ +", "", s)
      dot <- strip_both(t) == "."
      cond[is.na(dot)] <- list(simpleError("missing value where TRUE/FALSE needed"))
      t[dot %in% TRUE] <- ""
      t
    }
  )
  list(v = out, ok = rep(TRUE, n), cond = cond)
}

# $HEXw.: two hex digits per byte (hex_field()), for all fields at once.
hex_field_vec <- function(s, fmt) {
  n <- length(s)
  cond <- vector("list", n)
  w <- fmt$w
  w <- if (is.na(w)) nchar(strip_both(s)) else rep(w, n)
  t <- substr(sub("^ +", "", s), 1L, w)
  odd <- nchar(t) %% 2L == 1L
  cond[is.na(odd)] <- list(simpleError("missing value where TRUE/FALSE needed"))
  odd <- odd %in% TRUE
  t[odd] <- paste0(t[odd], "0")
  v <- character(n)
  ok <- grepl("^[0-9A-Fa-f]*$", t) & !is.na(t)
  i <- which(ok & nzchar(t))
  if (length(i)) {
    np <- nchar(t[i]) %/% 2L
    st <- sequence(np, from = 1L, by = 2L)
    row <- rep.int(seq_along(i), np)
    b <- as.raw(strtoi(substring(t[i][row], st, st + 1L), 16L))
    nul <- unique(row[b == as.raw(0L)])
    # an R string cannot hold the byte 00
    if (length(nul)) {
      cond[i[nul]] <- list(unsupported_cond("$HEX informat of the byte 00"))
    }
    keep <- !seq_along(i) %in% nul
    if (any(keep)) {
      all <- rawToChar(b[!row %in% nul])
      Encoding(all) <- "bytes"
      ends <- cumsum(np[keep])
      txt <- substring(all, ends - np[keep] + 1L, ends)
      Encoding(txt) <- "unknown"
      v[i[keep]] <- txt
    }
  }
  list(v = v, ok = ok, cond = cond)
}

# A user informat (apply_user_invalue()) for all fields: the entries in
# order, each matching the fields that no earlier entry matched.
apply_user_invalue_vec <- function(s, uf) {
  t <- strip_both(s)
  if (isTRUE(uf$upcase)) {
    t <- toupper(t)
  }
  n <- length(t)
  cond <- vector("list", n)
  hit <- rep(NA_integer_, n)
  open <- rep(TRUE, n)
  for (k in seq_along(uf$entries)) {
    en <- uf$entries[[k]]
    if (isTRUE(en$other) || !any(open)) {
      next
    }
    i <- which(open)
    if (en$num_key) {
      bad <- is.na(t[i])
      cond[i[bad]] <- list(simpleError("missing value where TRUE/FALSE needed"))
      open[i[bad]] <- FALSE
      i <- i[!bad]
      r <- read_std_num_vec(t[i], NA_integer_)
      v <- r$v
      use <- r$ok & !is.na(v)
      lo_ok <- if (isTRUE(en$lo_low)) {
        TRUE
      } else if (en$lo_excl) {
        v > en[["lo"]]
      } else {
        v >= en[["lo"]]
      }
      hi_ok <- if (isTRUE(en$hi_high)) {
        TRUE
      } else if (en$hi_excl) {
        v < en[["hi"]]
      } else {
        v <= en[["hi"]]
      }
      m <- use & (lo_ok %in% TRUE) & (hi_ok %in% TRUE)
    } else if (is.null(en[["hi"]])) {
      m <- chr_rtrim(en[["lo"]]) == t[i]
      m <- m %in% TRUE
    } else {
      m <- chr_cmp(t[i], chr_rtrim(en[["lo"]])) >= 0 &
        chr_cmp(t[i], chr_rtrim(en[["hi"]])) <= 0
    }
    hit[i[m]] <- k
    open[i[m]] <- FALSE
  }
  other <- NULL
  for (en in uf$entries) {
    if (isTRUE(en$other)) other <- en
  }
  n_other <- which(is.na(hit))
  v <- if (uf$char) t else rep(NA_real_, n)
  ok <- rep(TRUE, n)
  apply_entry <- function(rows, e) {
    if (is.null(e) || identical(e$action, "_same_")) {
      if (!uf$char) {
        r <- read_std_num_vec(t[rows], NA_integer_)
        v[rows] <<- r$v
        ok[rows] <<- r$ok
        na <- rows[is.na(t[rows])]
        cond[na] <<- list(simpleError("missing value where TRUE/FALSE needed"))
      }
      return()
    }
    if (identical(e$action, "_error_")) {
      v[rows] <<- if (uf$char) "" else NA_real_
      ok[rows] <<- FALSE
      return()
    }
    v[rows] <<- if (!is.null(e$value_miss)) sas_na(e$value_miss) else e$value
  }
  for (k in unique(hit[!is.na(hit)])) {
    apply_entry(which(hit %in% k), uf$entries[[k]])
  }
  if (length(n_other)) {
    apply_entry(n_other, other)
  }
  list(v = v, ok = ok, cond = cond)
}

informat_read_vec <- function(s, fmt, keep_lead = FALSE) {
  uf <- user_fmt(fmt$name, fmt$char, "invalue")
  if (!is.null(uf)) {
    return(apply_user_invalue_vec(s, uf))
  }
  if (fmt$char && fmt$name == "hex") {
    return(hex_field_vec(s, fmt))
  }
  if (fmt$char) {
    return(read_char_field_vec(s, fmt, keep_lead))
  }
  read_num_field_vec(s, fmt)
}

infmt_default_w <- function(fmt) {
  if (!is.na(fmt$w)) {
    return(fmt$w)
  }
  uf <- user_fmt(fmt$name, fmt$char, "invalue")
  if (!is.null(uf)) {
    return(uf$default_w)
  }
  nm <- if (fmt$name %in% c("", "f")) "w" else fmt$name
  if (fmt$char) {
    return(NA_integer_)
  }
  switch(
    nm,
    date = 7L,
    yymmdd = 6L,
    mmddyy = 6L,
    ddmmyy = 6L,
    datetime = 18L,
    time = 8L,
    monyy = 5L,
    e8601da = 10L,
    is8601da = 10L,
    e8601dt = 19L,
    is8601dt = 19L,
    anydtdte = 9L,
    anydtdtm = 19L,
    julian = 5L,
    comma = 1L,
    dollar = 1L,
    percent = 6L,
    12L
  )
}

#' SAS `INPUT(source, <? | ??> informat.)`
#'
#' Reads a value with an informat. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param s Source value to read; a numeric source is first converted with BEST12.
#' @param fmt Parsed informat specification: a list with elements `name`, `w`, `d`, `char` and `text`, as produced by the translator from a informat written as `name w.d` (e.g. `8.3`, `z5.`, `$5.`). In SAS code this is the informat name itself, not a string.
#' @param qq Error-control modifier written before the informat: '' (default) writes a note and sets the error flag for invalid data; '?' suppresses the note; '??' suppresses the note and the error flag.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_input.R
#' @family special functions
#' @name sas_fn_input
NULL

#' @export
sas_fn_input <- function(s, fmt, qq = "", .at = NULL) {
  r <- input_read(s, fmt, .at)
  if (r$nbad > 0L && qq != "??") {
    if (qq == "?") {
      .fn_sink$error()
    } else {
      .fn_sink$event("fmt.input_invalid", at = .at)
    }
    # the call is also listed in the "Mathematical operations could not be performed" NOTE
    # (not for a character informat such as $HEX)
    if (qq == "" && !is.null(.at) && !r$is_char) .fn_sink$place("math.failed", at = .at)
  }
  input_pad(r)
}
# The values of INPUT without its NOTEs: list(v = the values, nbad = the
# number of invalid fields, is_char).
input_read <- function(s, fmt, .at = NULL) {
  # the informat as text ("date9."): its spec, as the translation writes it
  if (rlang::is_string(fmt)) {
    fmt <- sas_fmt(fmt)
  }
  # a numeric source is converted with BEST12. (right-aligned, leading blanks kept)
  if (is.numeric(s)) {
    s <- fmt_best(s, 12L)
  }
  # the width of an informat counts bytes: values with bytes outside ASCII are not supported
  if (any(chr_wide(s), na.rm = TRUE)) {
    chr_wide_gate("input", .at[1] %||% NULL)
  }
  w <- fmt$w
  is_char <- fmt$char || isTRUE(user_fmt(fmt$name, TRUE, "invalue")$char)
  # an informat without a width reads its default width (YYMMDD. reads 6 columns)
  if (is.na(w) && is.null(user_fmt(fmt$name, fmt$char, "invalue"))) {
    w <- registry_defw("informat", fmt)
  }
  vals <- vector(if (is_char) "character" else "numeric", length(s))
  nbad <- 0L
  # one field that is not missing, no user informat (row-wise code): the
  # steps below for it
  if (
    length(s) == 1L &&
      is.character(s) &&
      !is.na(s) &&
      is.null(user_fmt(fmt$name, fmt$char, "invalue"))
  ) {
    t <- s
    if (!is.na(w) && nchar(t) > w) {
      t <- substr(t, 1L, w)
    }
    # the standard numeric informats: read_num_field_vec() reads the field
    # with read_std_num_vec() (a blank field or a period is missing)
    r <- if (!fmt$char && fmt$name %in% c("", "f", "best", "bestd", "e")) {
      read_std_num_vec(t, fmt$d)
    } else {
      informat_read_vec(t, fmt)
    }
    if (length(r$cond[[1L]])) {
      stop(r$cond[[1L]])
    }
    vals <- if (is_char) as.character(r$v) else as.numeric(r$v)
    return(list(v = vals, nbad = sum(!r$ok), is_char = is_char, w = w))
  }
  if (length(s)) {
    # every field cut to the informat width, then every distinct field read
    # once (reading has no side effects), all at once (informat_read_vec())
    t <- s
    cut_err <- logical(length(t))
    if (!is.na(w)) {
      nc <- nchar(t)
      cut_err <- is.na(nc)
      long <- which(nc > w)
      t[long] <- substr(t[long], 1L, w)
    }
    t <- as.character(t)
    uf <- user_fmt(fmt$name, fmt$char, "invalue")
    u <- if (is.null(uf)) unique(t) else t
    r <- informat_read_vec(u, fmt)
    idx <- match(t, u)
    # the first field that failed loud (or, given in R, was missing) stops
    # the call, as the field-by-field loop did
    stop_at <- which(cut_err | lengths(r$cond)[idx] > 0L)
    if (length(stop_at)) {
      i <- stop_at[1L]
      if (cut_err[i]) {
        stop("missing value where TRUE/FALSE needed", call. = FALSE)
      }
      stop(r$cond[[idx[i]]])
    }
    vals <- if (is_char) as.character(r$v[idx]) else as.numeric(r$v[idx])
    nbad <- sum(!r$ok[idx])
  }
  list(v = vals, nbad = nbad, is_char = is_char, w = w)
}
# The values of input_read() at the width of a character informat.
input_pad <- function(r) {
  if (r$is_char && !is.na(r$w)) sas_as_char(r$v, r$w) else r$v
}
#' SAS `INPUTN(source, informat <, w <, d>>)`
#'
#' Reads a numeric value with an informat given at run time. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param s Character source value to read.
#' @param fmt Numeric informat name given as a string, e.g. 'comma8.'.
#' @param w Optional numeric width that overrides the informat width.
#' @param d Optional number of decimal places that overrides the informat's.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_inputn.R
#' @family special functions
#' @name sas_fn_inputn
NULL

#' @export
sas_fn_inputn <- function(s, fmt, w = NULL, d = NULL, .at = NULL) {
  fmt_arg_check(w, d)
  for (sp in Filter(function(t) !is.na(t) && nzchar(trimws(t)), unique(fmt))) {
    putn_check(putn_spec(sp, NULL, NULL), "informat")
  }
  # invalid data: missing result, only the mathematical-operations NOTE and
  # _ERROR_ (once per invalid value); the values of each distinct informat,
  # width and decimals are read together
  n <- length(s)
  loc <- fmt_arg_groups(n, fmt, w, d)
  fmt <- rep_len(fmt, n)
  w <- fmt_arg_rep(w, n)
  d <- fmt_arg_rep(d, n)
  out <- numeric(n)
  nbad <- 0L
  rows_group_apply(loc, function(i) {
    f <- putn_spec(fmt[i[1L]], w[i[1L]], d[i[1L]])
    out[i] <<- as.numeric(sas_fn_input(s[i], f, qq = "??"))
    t <- if (is.numeric(s)) fmt_best(s[i], 12L) else s[i]
    if (!is.na(f$w)) {
      long <- which(nchar(t) > f$w)
      t[long] <- substr(t[long], 1L, f$w)
    }
    u <- unique(t)
    nbad <<- nbad + sum(!informat_read_vec(u, f)$ok[match(t, u)])
  })
  if (nbad > 0L) {
    note_math(.at, nbad)
  }
  out
}
#' SAS `INPUTC(source, informat <, w>)`
#'
#' Reads a character value with an informat given at run time. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param s Character source value to read.
#' @param fmt Character informat name given as a string, e.g. '$upcase3.'.
#' @param w Optional numeric width that overrides the informat width.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_inputc.R
#' @family special functions
#' @name sas_fn_inputc
NULL

#' @export
sas_fn_inputc <- function(s, fmt, w = NULL, .at = NULL) {
  fmt_arg_check(w, NULL)
  for (sp in Filter(function(t) !is.na(t) && nzchar(trimws(t)), unique(fmt))) {
    f <- putn_spec(sp, NULL, NULL)
    f$char <- TRUE
    putn_check(f, "informat")
  }
  # the values of each distinct informat and width read together; the
  # invalid-argument NOTE once per invalid value
  n <- length(s)
  loc <- fmt_arg_groups(n, fmt, w)
  fmt <- rep_len(fmt, n)
  w <- fmt_arg_rep(w, n)
  out <- character(n)
  rows_group_apply(loc, function(i) {
    f <- putn_spec(fmt[i[1L]], w[i[1L]], NULL)
    f$char <- TRUE
    r <- input_read(s[i], f)
    input_notes(r$nbad)
    out[i] <<- input_pad(r)
  })
  out
}
# The invalid-argument NOTE of INPUTC once per invalid value.
input_notes <- function(nbad) {
  if (nbad < 1L) {
    return(invisible())
  }
  for (k in seq_len(nbad)) {
    if (!.fn_sink$event("fmt.input_invalid")) {
      break
    }
  }
  invisible()
}
