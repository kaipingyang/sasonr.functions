# Format text --------------------------------------------------------------

fmt_spec <- function(name = "", w = NA_integer_, d = NA_integer_, char = FALSE) {
  text <- paste0(if (char) "$", name, if (!is.na(w)) w, ".", if (!is.na(d)) d)
  list(
    name = name,
    w = vctrs::vec_cast(w, integer()),
    d = vctrs::vec_cast(d, integer()),
    char = char,
    text = text
  )
}

#' Format object for a format or informat name
#'
#' `sas_fmt()` turns a SAS format or informat name into the format object used
#' by [sas_fn_put()] and the format arguments of the function-layer API. The
#' name is also accepted by the step verbs and `sas_attrs()`.
#'
#' @param text A SAS format or informat name such as `"date9."` or `"$char10."`;
#'   the dot may be omitted.
#' @return A format object.
#' @seealso [sas_fn_put()]
#' @examples
#' sas_fmt("date9.")
#' sas_fmt("$char10.")
#' @export
sas_fmt <- function(text) {
  s <- tolower(strip_both(text))
  char <- startsWith(s, "$")
  if (char) {
    s <- substring(s, 2L)
  }
  if (!grepl(".", s, fixed = TRUE)) {
    s <- paste(s, ".", sep = "")
  }
  k <- regexpr(".", s, fixed = TRUE)
  head <- substr(s, 1L, k - 1L)
  tail <- substring(s, k + 1L)
  sp <- split_trailing_digits(head)
  d <- if (nzchar(tail)) suppressWarnings(as.integer(tail)) else NA_integer_
  fmt_spec(sp$base, sp$width, d, char)
}

# Catalogue of built-in formats ---------------------------------------------

num_fmt_defaults <- c(
  best = 12,
  "f" = 12,
  "w" = 12,
  z = 1,
  d = 12,
  comma = 6,
  commax = 6,
  dollar = 6,
  dollarx = 6,
  percent = 6,
  negparen = 6,
  e = 12,
  pvalue = 6,
  date = 7,
  yymmdd = 8,
  mmddyy = 8,
  ddmmyy = 8,
  e8601da = 10,
  is8601da = 10,
  b8601da = 8,
  e8601dt = 19,
  is8601dt = 19,
  e8601tm = 8,
  is8601tm = 8,
  e8601dn = 10,
  datetime = 16,
  dtdate = 7,
  dtmonyy = 5,
  dtyear = 4,
  time = 8,
  tod = 8,
  hhmm = 5,
  hour = 2,
  mmss = 5,
  monyy = 5,
  monname = 9,
  downame = 9,
  worddate = 18,
  worddatx = 18,
  weekdate = 29,
  weekdatx = 29,
  year = 4,
  qtr = 1,
  month = 2,
  day = 2,
  weekday = 1,
  yymm = 7,
  mmyy = 7,
  yyq = 6,
  julian = 5,
  yymmn = 6,
  timeampm = 11,
  hex = 8
)
# date formats with separator variants: yymmddb/c/d/n/p/s, mmddyy..., ddmmyy..., yymm..., mmyy...
sep_variants <- c(b = " ", c = ":", d = "-", n = "", p = ".", s = "/")
sep_fmt_bases <- c("yymmdd", "mmddyy", "ddmmyy", "yymm", "mmyy")

fmt_base_name <- function(name) {
  if (name %in% names(num_fmt_defaults)) {
    return(list(base = name, sep = NULL))
  }
  n <- nchar(name)
  if (n > 1) {
    base <- substr(name, 1L, n - 1L)
    suf <- substr(name, n, n)
    if (base %in% sep_fmt_bases && suf %in% names(sep_variants)) {
      return(list(base = base, sep = sep_variants[[suf]]))
    }
  }
  NULL
}

char_fmt_names <- c("", "char", "upcase", "quote", "hex")

num_fmt_width_range <- list(
  best = c(1, 32),
  w = c(1, 32),
  f = c(1, 32),
  z = c(1, 32),
  d = c(1, 32),
  comma = c(1, 32),
  commax = c(1, 32),
  dollar = c(2, 32),
  dollarx = c(2, 32),
  percent = c(4, 32),
  negparen = c(1, 32),
  e = c(7, 32),
  date = c(5, 11),
  yymmdd = c(2, 10),
  mmddyy = c(2, 10),
  ddmmyy = c(2, 10),
  e8601da = c(10, 10),
  is8601da = c(10, 10),
  e8601dt = c(16, 26),
  is8601dt = c(16, 26),
  time = c(2, 20),
  datetime = c(7, 40),
  monyy = c(5, 7),
  worddate = c(3, 32),
  weekdate = c(3, 37),
  year = c(2, 32),
  tod = c(2, 20),
  hex = c(1, 16)
)

#' Is a (numeric or character) format known (built-in or user-defined)?
#' @noRd
fmt_known <- function(fmt) {
  if (!is.null(user_fmt(fmt$name, fmt$char))) {
    return(TRUE)
  }
  if (fmt$char) {
    return(fmt$name %in% char_fmt_names)
  }
  !is.null(fmt_base_name(if (fmt$name == "") "w" else fmt$name))
}

# Small helpers --------------------------------------------------------------

just_right <- function(s, w) if (is.na(w)) s else formatC(s, width = w)
# just_right() of each value on its own (formatC() of a vector pads every
# value to the longest one when that is wider than w)
just_right_each <- function(s, w) {
  if (is.na(w)) {
    return(s)
  }
  k <- w - nchar(s)
  k[is.na(s)] <- w - 2L
  paste0(strrep(" ", pmax(0L, k)), s)
}
stars <- function(w) strrep("*", w)

# Round |x| half away from zero to d decimals (display fuzz) and write it.
fixed_body <- function(v, d, commas = FALSE, edge = "abort", down_rel = 0) {
  s <- display_round_text(v, d, edge, down_rel = down_rel)
  if (is.na(s)) {
    return(NA_character_)
  }
  if (commas) {
    s <- add_commas(s)
  }
  # a negative value that rounds to zero keeps its minus sign ("-0.00")
  list(s = s, neg = v < 0)
}

# Thousands separators in the integer part of unsigned decimal texts.
add_commas <- function(s) {
  ip <- sub("\\..*$", "", s)
  rest <- substring(s, nchar(ip) + 1L)
  paste0(gsub("([0-9])(?=([0-9]{3})+$)", "\\1,", ip, perl = TRUE), rest)
}

# ASCII texts right-aligned in w columns (longer texts unchanged).
pad_left <- function(s, w) {
  k <- w - nchar(s)
  k[k < 0L] <- 0L
  paste0(strrep(" ", k), s)
}

# Integers with decimal zeros beyond the supported domain whose text is
# supported (exact value, width, decimals, form): the points listed below (as
# many zeros as fit); elsewhere fail loud.
int_zeros_listed <- function(v, w, d, commas, dollar, zero, swap) {
  if (zero || swap || w != 32L) {
    return(rep(FALSE, length(v)))
  }
  v > 0 &
    ((v == 1e15 & d == 4L & commas) |
      (v %in%
        c(939586291501115008, 26745296926266265600) &
        d %in% c(15:18, 20L, 25L, 30L) &
        !commas &
        !dollar))
}

# Exact decimal digits of integer-valued finite doubles a >= 1 (m * 2^p with
# an integer m below 2^53): base-1e7 limbs multiplied by 2^p in steps of at
# most 2^20, every step exact in double precision (sprintf beyond 17
# significant digits is exact only with glibc).
exact_int_text_v <- function(a) {
  n <- length(a)
  if (n == 0L) {
    return(character())
  }
  p <- pmax(0, floor(log2(a)) - 52)
  m <- a / 2^p
  off <- m != floor(m)
  p[off] <- p[off] - 1
  m[off] <- a[off] / 2^p[off]
  nl <- max(3L, as.integer(ceiling((max(log10(a)) + 2) / 7)) + 1L)
  limbs <- c(limbs7(m, 3L), rep(list(numeric(n)), nl - 3L))
  rem <- p
  while (any(rem > 0)) {
    f <- 2^pmin(rem, 20)
    carry <- numeric(n)
    for (j in seq_len(nl)) {
      t <- limbs[[j]] * f + carry
      carry <- floor(t / 1e7)
      limbs[[j]] <- t - carry * 1e7
    }
    rem <- pmax(rem - 20, 0)
  }
  txt <- character(n)
  for (j in seq_len(nl)) {
    txt <- paste0(sprintf("%07.0f", limbs[[j]]), txt)
  }
  sub("^0+", "", txt)
}

# Fit ladder shared by w.d / Z / COMMA / DOLLAR, for a whole vector of values
# that are not missing (w and d are single numbers): for each number of
# decimals from d down to 0 try the full form, then without the leading zero,
# then without thousands separators, then without the dollar sign; then the E
# form (sci_fit_v); then asterisks.  Each step works on the values without a
# text so far; list(text, err), err the first unsupported case of each value
# (the caller fails loud with the first one in order).
fit_number_v <- function(
  v,
  w,
  d,
  commas = FALSE,
  dollar = FALSE,
  zero = FALSE,
  swap = FALSE,
  wd = FALSE
) {
  n <- length(v)
  text <- rep(NA_character_, n)
  err <- rep(NA_character_, n)
  open <- rep(TRUE, n)
  done <- function(i, s) {
    text[i] <<- s
    open[i] <<- FALSE
  }
  fail <- function(i, msg) {
    err[i] <<- msg
    open[i] <<- FALSE
  }
  pad <- function(s) {
    if (!zero) {
      return(pad_left(s, w))
    }
    neg <- startsWith(s, "-")
    body <- s
    body[neg] <- substring(s[neg], 2L)
    k <- w - nchar(s)
    k[k < 0L] <- 0L
    paste0(c("", "-")[neg + 1L], strrep("0", k), body)
  }
  fin <- is.finite(v)
  sub_ <- which(fin & v != 0 & abs(v) < sas_tiny)
  if (length(sub_)) {
    # w.d: a subnormal value is written as an unsigned zero; the other
    # formats sharing this ladder are not supported for a negative one
    if (wd) {
      v[sub_] <- 0
    } else {
      fail(
        sub_[v[sub_] < 0],
        paste0("format ", w, ".", d, " of a negative subnormal value is not supported")
      )
    }
  }
  av <- abs(v)
  neg <- v < 0
  sgn <- c("", "-")[neg + 1L]
  int <- fin & v == trunc(v)
  if (wd) {
    # w.d of an integer from 1E18 with at most 23 digits: the exact digits of
    # the double, with min(d, w - length - 1) decimal zeros; the E form when
    # the sign and the digits do not fit in w
    i <- which(open & int & av >= 1e18)
    if (length(i)) {
      ip <- exact_int_text_v(av[i])
      len <- nchar(ip) + neg[i]
      big <- nchar(ip) > 23L
      fail(
        i[big & len <= w],
        paste0("format ", w, ".", d, " of an integer of more than 23 digits is not supported")
      )
      j <- which(!big & len <= w)
      if (length(j)) {
        dd <- pmin(d, w - len[j] - 1L)
        zz <- ifelse(dd > 0L, paste0(".", strrep("0", pmax(dd, 0L))), "")
        done(i[j], pad_left(paste0(sgn[i[j]], ip[j], zz), w))
      }
      j <- which(!big & len > w)
      if (length(j)) {
        # the double nearest a power of ten is written 1E<p> (1E23 is
        # 99999999999999991611392); other values take the general E form
        ij <- i[j]
        pw <- nchar(ip[j]) - 1L + (substr(ip[j], 1L, 1L) == "9")
        one <- av[ij] == as.numeric(paste0("1e", pw))
        s <- rep(NA_character_, length(j))
        s[one] <- paste0(sgn[ij[one]], "1E", pw[one])
        k <- which(!one)
        if (length(k)) {
          r <- sci_fit_v(v[ij[k]], w)
          e <- !is.na(r$err)
          fail(ij[k[e]], r$err[e])
          s[k] <- r$text
        }
        ok <- open[ij]
        s <- s[ok]
        s[!is.na(s) & nchar(s) > w] <- NA_character_
        done(ij[ok], ifelse(is.na(s), stars(w), pad_left(s, w)))
      }
    }
  }
  # an integer beyond 2^53 / 10^d: the decimals are zeros (fewer zeros when
  # they do not fit)
  # Supported only where display_round_text is (below 1E15; 3 decimals below
  # 2^53) and at the points of int_zeros_listed(); elsewhere fail loud when a
  # fixed-point text could fit.
  if (d > 0L) {
    i <- which(open & int & av * 10^d >= 2^53 & av < 1e21)
    if (length(i)) {
      supp <- av[i] < 1e15 |
        (d <= 3L & av[i] < 2^53) |
        int_zeros_listed(v[i], w, d, commas, dollar, zero, swap)
      ip <- sprintf("%.0f", av[i])
      bad <- !supp & nchar(ip) + neg[i] <= w
      if (any(bad)) {
        fail(
          i[bad],
          paste0(
            "format ",
            w,
            ".",
            d,
            " of the integer ",
            sprintf("%.0f", v[i[bad]]),
            ": an integer of 16 or more digits with more than 3 decimals is not supported"
          )
        )
      }
      j <- which(supp)
      if (length(j)) {
        ij <- i[j]
        ip <- ip[j]
        for (dd in seq(d, 1L)) {
          for (f in c(if (commas && dd == d) "comma", "plain")) {
            s <- paste0(if (f == "comma") add_commas(ip) else ip, ".", strrep("0", dd))
            if (swap) {
              s <- chartr(",.", ".,", s)
            }
            s <- paste0(if (dollar && dd == d) "$", sgn[ij], s)
            ok <- which(open[ij] & nchar(s) <= w)
            done(ij[ok], pad_left(s[ok], w))
          }
        }
      }
    }
  }
  # the forms of one number of decimals: unsigned display texts `t` (NA: no
  # fixed-point text) of the values `i`
  form <- function(t, i, cm, dl, lead0) {
    s <- t
    ok <- !is.na(s)
    if (cm) {
      s[ok] <- add_commas(s[ok])
    }
    if (!lead0) {
      z <- ok & startsWith(s, "0.")
      s[z] <- substring(s[z], 2L)
    }
    if (swap) {
      s[ok] <- chartr(",.", ".,", s[ok])
    }
    s[ok] <- paste0(if (dl) "$", sgn[i[ok]], s[ok])
    s
  }
  forms <- c(
    list(c(commas, dollar)),
    if (commas) list(c(FALSE, dollar)),
    if (dollar) list(c(FALSE, FALSE))
  )
  for (dd in seq(d, 0L)) {
    i <- which(open)
    if (!length(i)) {
      break
    }
    # the display text of each value (its rounding error, if any, is raised
    # only when the text would fit)
    r <- display_round_v(v[i], dd)
    # with fewer decimals than d the separators and the dollar sign are dropped
    for (f in if (dd == d) forms else list(c(FALSE, FALSE))) {
      for (lead0 in c(TRUE, FALSE)) {
        s <- form(r$text, i, f[1L], f[2L], lead0)
        k <- which(open[i] & !is.na(s) & nchar(s) <= w)
        if (!length(k)) {
          next
        }
        e <- !is.na(r$err[k])
        fail(i[k[e]], r$err[k[e]])
        k <- k[!e]
        done(i[k], pad(s[k]))
      }
    }
  }
  i <- which(open & fin & v != 0)
  if (length(i)) {
    # a negative value that rounds to zero and has no room for its sign is "0"
    if (w >= 1L) {
      z <- i[neg[i]]
      if (length(z)) {
        t0 <- display_round_v(v[z], 0L, edge = "up")$text
        z <- z[!is.na(t0) & t0 == "0"]
        done(z, pad(rep("0", length(z))))
      }
    }
    i <- which(open & fin & v != 0)
    if (length(i)) {
      r <- sci_fit_v(v[i], w)
      e <- !is.na(r$err)
      fail(i[e], r$err[e])
      s <- r$text
      # COMMAX/DOLLARX write the E form with a decimal comma (1,23E6)
      if (swap) {
        s <- chartr(".", ",", s)
      }
      ok <- !e & !is.na(s)
      done(i[ok], pad(s[ok]))
    }
  }
  text[open] <- stars(w)
  list(text = text, err = err)
}

# One value (callers outside the format engine).
fit_number <- function(
  v,
  w,
  d,
  commas = FALSE,
  dollar = FALSE,
  zero = FALSE,
  swap = FALSE,
  wd = FALSE
) {
  r <- fit_number_v(v, w, d, commas, dollar, zero, swap, wd)
  raise_first(r$err)
  r$text
}

# Ew.d: [-]m.ddddE+nn.  Without d the mantissa gets w - 7 decimals (sign,
# digit, point and a two-digit exponent take 7 columns); a positive value
# with no room for decimals uses the sign column for one ("5.0E-01" in E7.,
# "-5.E-01" for the negative).  More than 14 decimals are padded with zeros.
# Values that are not missing, all at once: list(text, err); one round per
# number of mantissa decimals, over the values not yet written.
fmt_e_v <- function(v, w, d) {
  n <- length(v)
  text <- rep(NA_character_, n)
  err <- rep(NA_character_, n)
  inf <- is.infinite(v)
  err[inf] <- paste0("format E", w, ". of an infinite value (not supported)")
  neg <- v < 0
  k <- rep(if (is.na(d)) w - 7L else d, n)
  if (is.na(d) && w - 7L == 0L) {
    k[!neg] <- 1L
  }
  open <- !inf
  while (any(open)) {
    for (kv in unique(k[open])) {
      i <- which(open & k == kv)
      vi <- v[i]
      # the mantissa comes from 15 significant digits (sig15); at 14 or more
      # decimals 14 significant digits are shown, padded with zeros
      kk <- max(min(kv, 13L), 0L)
      m <- rep(if (kk > 0) paste0("0.", strrep("0", kk)) else "0", length(i))
      ex <- integer(length(i))
      e <- rep(NA_character_, length(i))
      nz <- which(vi != 0)
      if (length(nz)) {
        if (kv >= 13L) {
          g <- e14_digits_v(vi[nz], kv)
          keep <- g$keep
        } else {
          g <- sci_dec_v(vi[nz], kk)
          keep <- gsub(".", "", g$mant, fixed = TRUE)
        }
        e[nz] <- g$err
        ex[nz] <- g$ex
        m[nz] <- ifelse(
          nchar(keep) > 1L,
          paste0(substr(keep, 1L, 1L), ".", substring(keep, 2L)),
          keep
        )
      }
      if (kv > 13L) {
        m <- paste(m, strrep("0", kv - 13L), sep = "")
      }
      if (kv == 0L) {
        m <- paste(m, ".", sep = "")
      }
      body <- paste0(
        c("", "-")[neg[i] + 1L],
        m,
        "E",
        c("+", "-")[(ex < 0) + 1L],
        sprintf("%02d", abs(ex))
      )
      bad <- !is.na(e)
      err[i[bad]] <- e[bad]
      fit <- !bad & nchar(body) <= w
      text[i[fit]] <- pad_left(body[fit], w)
      last <- !bad & !fit & kv <= 0L
      # a negative value with a three-digit exponent in E7.: "-1E308"
      # without the point and the exponent sign (E7. of -1E308); other
      # values fail loud
      e3 <- last & vi == -1e308
      text[i[e3]] <- pad_left(paste0("-1E", ex[e3]), w)
      e4 <- last & !e3
      err[i[e4]] <- sprintf(
        "format E%d. of %s (not supported)",
        w,
        format(vi[e4], digits = 17L)
      )
      open[i[bad | fit | last]] <- FALSE
      k[i] <- kv - 1L
    }
  }
  list(text = text, err = err)
}

fmt_e <- function(v, w, d) {
  r <- fmt_e_v(v, w, d)
  raise_first(r$err)
  r$text
}

# 14 significant digits of an E form with 13 or more mantissa decimals
# (Ew. from E20., BESTw. above 16 columns, w.d written in E notation), from
# the exact binary value: list(keep = 14 digits, ex = decimal exponent).
# In E20.-E32. (values from 2^-61 to 2^60) sasonr decides the 14th digit from
# the rest r (the digits after the 14th, as a fraction of it): with 13
# mantissa decimals (E20.) r < 0.30 is truncated and r >= 0.55 rounded up;
# with 14 or more, r below the per-digit limit in `lim` is truncated; the
# bands in between fail loud.
e14_digits <- function(g, v, k = 14L) {
  r <- e14_digits_v(v, k)
  raise_first(r$err)
  r[c("keep", "ex")]
}

# e14_digits() of a whole vector: list(keep, ex, err)
e14_digits_v <- function(v, k = 14L) {
  n <- length(v)
  if (n == 0L) {
    return(list(keep = character(), ex = integer(), err = character()))
  }
  a <- abs(v)
  s <- sprintf("%.*e", 40L, a)
  ex <- as.integer(sub("^.*e", "", s))
  dg <- gsub(".", "", sub("e.*$", "", s), fixed = TRUE)
  keep <- substr(dg, 1L, 14L)
  r <- as.numeric(paste0("0.", substring(dg, 15L)))
  k <- rep_len(k, n)
  # the smallest rest that carries, per leading digit (less 0.001): every
  # rest below it is truncated
  lim <- c(0.965, 0.954, 0.927, 0.920, 0.895, 0.880, 0.849, 0.846, 0.838)
  d1 <- as.integer(substr(dg, 1L, 1L))
  lim <- lim[ifelse(d1 >= 1L, d1, NA_integer_)]
  up <- ifelse(
    k == 13L,
    ifelse(r < 0.30, FALSE, ifelse(r >= 0.55, TRUE, NA)),
    ifelse(r < lim, FALSE, NA)
  )
  err <- rep(NA_character_, n)
  bad <- which(is.na(up))
  err[bad] <- paste0(
    "E notation of ",
    fmt17(v[bad]),
    " with 14 significant digits: the carry ",
    "into the 14th digit (rest ",
    vapply(r[bad], format, "", digits = 3),
    ") is not supported"
  )
  u <- which(up %in% TRUE)
  keep[u] <- incr_decimal(keep[u])
  ov <- u[nchar(keep[u]) > 14L]
  keep[ov] <- substr(keep[ov], 1L, 14L)
  ex[ov] <- ex[ov] + 1L
  list(keep = keep, ex = ex, err = err)
}

# PERCENTw.d: the number (x * 100, written as w.d would write it in w - 3
# columns, E notation included) followed by "% ", or "(" number "%)" for a
# negative value.  Values that are not missing: list(text, err).
fmt_percent_v <- function(v, w, d) {
  if (w < 4L) {
    return(list(text = rep(stars(w), length(v)), err = rep(NA_character_, length(v))))
  }
  # the w.d rule on fl(100 |x|) (PERCENTw.d with d = 0..4, values from 2^-31
  # to 2^29)
  r <- fit_number_v(abs(v) * 100, w - 3L, d)
  num <- pad_left(trimws(r$text), w - 3L)
  text <- ifelse(v < 0, paste0("(", num, "%)"), paste0(" ", num, "% "))
  text[!is.na(r$err)] <- NA_character_
  list(text = text, err = r$err)
}

# NEGPARENw.d: a negative value in parentheses, a positive one followed by a
# blank column; with thousands separators when they fit.
fmt_negparen_v <- function(v, w, d) {
  n <- length(v)
  text <- rep(NA_character_, n)
  err <- rep(NA_character_, n)
  open <- rep(TRUE, n)
  best <- rep(FALSE, n)
  neg <- v < 0
  # all the decimals of the format or BESTw. (NEGPAREN6.2 of 1234.5 is
  # 1234.5): the decimals are never reduced
  i <- seq_len(n)
  r <- display_round_v(v, d)
  e <- !is.na(r$err)
  err[i[e]] <- r$err[e]
  na <- !e & is.na(r$text)
  # no fixed text (huge values): BESTw. below
  best[i[na]] <- TRUE
  open[i[e | na]] <- FALSE
  for (cm in c(TRUE, FALSE)) {
    k <- which(open[i])
    if (!length(k)) {
      break
    }
    b <- if (cm) add_commas(r$text[k]) else r$text[k]
    ng <- neg[i[k]]
    # a positive value keeps a column for ")" only when the negative form would fit
    s <- ifelse(ng, paste0("(", b, ")"), paste0(b, " "))
    ok <- nchar(b) + 2L <= w
    text[i[k[ok]]] <- pad_left(s[ok], w)
    # no room for the parentheses (or the trailing column): a minus sign
    # (NEGPAREN6. of -1234 is -1,234); a negative value that rounds to 0
    # has no sign in one column (NEGPAREN1. of -0.004 is 0); wider columns
    # without room for the parentheses fail loud
    z <- ng & !grepl("[1-9]", b)
    s2 <- ifelse(ng & !z, paste0("-", b), b)
    ok2 <- !ok & nchar(s2) <= w
    zl <- ok2 & z & w > 1L
    err[i[k[zl]]] <- sprintf(
      "format NEGPAREN%d.%d of a negative value that rounds to 0 (not supported)",
      w,
      d
    )
    ok2 <- ok2 & !zl
    open[i[k[zl]]] <- FALSE
    text[i[k[ok2]]] <- pad_left(s2[ok2], w)
    open[i[k[ok | ok2]]] <- FALSE
  }
  # a value that does not fit: BESTw. (a minus sign, no parentheses)
  i <- which(open | best)
  if (length(i)) {
    text[i] <- fmt_best(v[i], w)
  }
  list(text = text, err = err)
}

# PVALUEw.d: "<" and the smallest value shown below 10^-d, else w.d.
fmt_pvalue_v <- function(v, w, d) {
  text <- rep(NA_character_, length(v))
  err <- rep(NA_character_, length(v))
  lt <- v < 10^-d
  if (any(lt)) {
    text[lt] <- pad_left(paste0("<", substring(display_fixed(10^-d, d), 2L)), w)
  }
  i <- which(!lt)
  if (length(i)) {
    r <- fit_number_v(v[i], w, d)
    text[i] <- r$text
    err[i] <- r$err
  }
  list(text = text, err = err)
}

fmt_pvalue <- function(v, w, d) {
  r <- fmt_pvalue_v(v, w, d)
  raise_first(r$err)
  r$text
}

# Numeric formats of values that are not missing, all at once: list(text,
# err).  `d` is the number of decimals (0 when not given), `fd` the decimals
# as given (NA when not given).
fmt_num_v <- function(v, bn, w, d, fd) {
  switch(
    bn$base,
    w = fit_number_v(v, w, d, wd = TRUE),
    z = fit_number_v(v, w, d, zero = TRUE),
    d = fmt_d_v(v, w, fd),
    comma = fit_number_v(v, w, d, commas = TRUE),
    commax = fit_number_v(v, w, d, commas = TRUE, swap = TRUE),
    dollar = fit_number_v(v, w, d, commas = TRUE, dollar = TRUE),
    dollarx = fit_number_v(v, w, d, commas = TRUE, dollar = TRUE, swap = TRUE),
    percent = fmt_percent_v(v, w, d),
    negparen = fmt_negparen_v(v, w, d),
    # Ew.d ignores d: E12.0 and E24.15 write w - 7 decimals as E12. and E24.
    e = fmt_e_v(v, w, NA_integer_),
    pvalue = fmt_pvalue_v(v, w, d),
    hex = fmt_hex_num_v(v, w),
    fmt_date_v(v, bn$base, w, bn$sep, fd)
  )
}

# Values of the numeric formats whose text is not supported: their error (the
# value fails loud) is added to `r$err`.
fmt_num_domain <- function(v, base, w, d, r) {
  err <- r$err
  bad <- function(cond, msg) {
    k <- which(is.na(err) & cond)
    err[k] <<- sprintf("format %s%d. %s (not supported)", toupper(base), w, msg)
  }
  # whole numbers of 20 or more digits whose digits (and decimals) fit the
  # width (COMMA32.4 of 1E21) are not supported; E notation where the
  # digits do not fit (COMMA10. of 1E308 is 1E308)
  if (base %in% c("comma", "commax", "dollar", "dollarx", "z", "percent")) {
    a <- abs(v) * (if (base == "percent") 100 else 1)
    big <- is.finite(a) & a >= 1e19
    nd <- rep(NA_integer_, length(v))
    nd[big] <- floor(log10(a[big])) + 1L
    need <- nd + (v < 0) + (if (d > 0) d + 1L else 0L)
    bad(
      big & need <= w & grepl("E", r$text, fixed = TRUE),
      "of a number of 20 or more digits"
    )
  }
  if (base == "percent") {
    bad(abs(v) > 1e306, "of a value whose percentage overflows")
  }
  # a negative value that rounds to 0: $-0 where it fits, $0 in DOLLAR2.
  # (DOLLAR2. of -0.004); other widths without room for $-0 are not supported
  if (base %in% c("dollar", "dollarx")) {
    z <- v < 0 & is.na(err) & !is.na(r$text) & !grepl("[1-9*]", r$text)
    neg0 <- nchar(paste0("$-0", if (d > 0) paste0(".", strrep("0", d)) else "")) > w
    if (neg0 && any(z)) {
      if (w == 2L && d == 0L) {
        r$text[z] <- "$0"
      } else {
        bad(z, "of a negative value that rounds to 0")
      }
    }
  }
  list(text = r$text, err = err)
}

# The text of missing values (labels "." "A" ... "_") in a numeric format.
fmt_missing_v <- function(lab, base, w, d) {
  if (base %in% c("w", "z", "comma", "commax", "dollar", "dollarx") && d > 0 && d < w) {
    return(paste0(pad_left(lab, w - d), strrep(" ", d)))
  }
  # NEGPAREN keeps the column of the closing parenthesis; PVALUE puts the missing value in its units column
  if (base == "negparen" && w > d + 1L) {
    return(paste0(pad_left(lab, w - d - 1L), strrep(" ", d + 1L)))
  }
  if (base == "pvalue" && d < w) {
    return(paste0(pad_left(lab, w - d), strrep(" ", d)))
  }
  if (base == "percent" && w - d - 2L > 0) {
    return(paste0(pad_left(lab, w - d - 2L), strrep(" ", d + 2L)))
  }
  pad_left(lab, w)
}

# Main entry -----------------------------------------------------------------

#' Apply a SAS format to values
#'
#' Numeric formats return right-justified fields of width `w`; character
#' formats return left-justified fields (no width: the value unchanged).
#' @param fmt Format spec (see [sas_fmt()]); `NULL` means BEST12. for numbers
#'   and the value unchanged for text. A number is a BEST width.
#' @keywords internal
sas_fmt_apply <- function(x, fmt = NULL) {
  if (is.numeric(fmt)) {
    return(fmt_best(x, fmt))
  }
  if (is.null(fmt)) {
    if (is.character(x)) {
      return(x)
    }
    return(fmt_best(x, 12L))
  }
  fmt$char <- isTRUE(fmt$char)
  if (is.null(fmt$name)) {
    fmt$name <- ""
  }
  if (is.null(fmt$w)) {
    fmt$w <- NA_integer_
  }
  if (is.null(fmt$d)) {
    fmt$d <- NA_integer_
  }
  uf <- user_fmt(fmt$name, if (is.character(x)) TRUE else fmt$char)
  if (is.null(uf) && is.character(x) && !fmt$char) {
    uf <- user_fmt(fmt$name, TRUE)
  }
  if (!is.null(uf)) {
    return(apply_user_fmt(x, uf, fmt))
  }
  if (is.character(x)) {
    # the width of a format counts bytes: $w., $CHARw. and $QUOTEw. work on
    # byte text (a cut inside a multi-byte character fails loud), $HEXw. writes
    # the bytes; other formats with bytes outside ASCII are not supported
    if (fmt$name != "hex" && chr_any_wide(x)) {
      if (!fmt$name %in% c("", "char", "quote")) {
        chr_wide_gate("put")
      }
      return(chr_bytes_call("put", sas_fmt_apply, list(x, fmt), chr = TRUE))
    }
    w <- fmt$w
    if (fmt$name == "quote" && is.na(w)) {
      w <- max(nchar(x), 0L) + 2L
    }
    if (!fmt$name %in% char_fmt_names) {
      abort_unsupported(paste0("format ", fmt$text))
    }
    # PUT(x, $HEX.) without a width writes all bytes (result length 2 * length
    # of the argument), not the default width of the inventory; not implemented
    if (fmt$name == "hex" && is.na(w)) {
      abort_unsupported("format $HEX. without a width")
    }
    out <- switch(
      fmt$name,
      upcase = toupper(x),
      quote = {
        inner <- gsub("\"", "\"\"", chr_rtrim(x), fixed = TRUE)
        # too long for the width: the text is cut so that the closing quote
        # fits; a cut through a doubled quote drops its first half; $QUOTE1.
        # writes a blank
        if (!is.na(w)) {
          long <- which((nchar(inner) > w - 2L) %in% TRUE)
          if (length(long)) {
            r <- substr(inner[long], 1L, max(w - 2L, 0L))
            m <- regexpr("\"+$", r)
            odd <- m > 0L & attr(m, "match.length") %% 2L == 1L
            r[odd] <- substr(r[odd], 1L, nchar(r[odd]) - 1L)
            inner[long] <- r
          }
        }
        out_q <- paste0("\"", inner, "\"")
        if (!is.na(w) && w < 2L) {
          out_q <- rep(strrep(" ", w), length(out_q))
        }
        out_q
      },
      hex = fmt_hex_char(x, w),
      x
    )
    if (!is.na(w)) {
      out <- just_left(out, w)
    }
    return(out)
  }
  out <- fmt_date_fast(x, fmt)
  if (!is.null(out)) {
    return(out)
  }
  name <- if (fmt$name %in% c("", "f")) "w" else fmt$name
  bn <- fmt_base_name(name)
  if (is.null(bn)) {
    abort_unsupported(paste0("format ", fmt$text))
  }
  w <- fmt$w
  if (is.na(w)) {
    w <- registry_defw("format", fmt)
  }
  if (is.na(w)) {
    w <- vctrs::vec_cast(num_fmt_defaults[[bn$base]], integer())
  }
  # PVALUEw. has 4 decimals, 3 in PVALUE5. (<.001 and 0.500); below 5
  # columns the format is rejected (ERROR 156-185) in every call;
  # more decimals than w - 2 given explicitly fail loud
  if (bn$base == "pvalue") {
    if (is.na(fmt$d) && w < 5L) {
      abort_unsupported(sprintf(
        "format PVALUE%d.: the decimal specification of 4 must be less than the width specification of %d (ERROR 156-185)",
        w,
        w
      ))
    }
    if (is.na(fmt$d)) {
      fmt$d <- as.integer(min(4L, w - 2L))
    } else if (fmt$d > w - 2L) {
      abort_unsupported(sprintf(
        "format PVALUE%d.%d with more than %d decimals (not supported)",
        w,
        fmt$d,
        w - 2L
      ))
    }
  }
  d <- if (is.na(fmt$d)) 0L else fmt$d
  # a number below the smallest normal number (only an informat such as
  # HEX16. stores one): BESTw. and w.d write 0, HEX16. its bits; the other
  # formats are not known
  if (
    !(bn$base %in% c("best", "w") || (bn$base == "hex" && w == 16L)) &&
      has_subnormal(x)
  ) {
    abort_unsupported(paste0("format ", fmt$text, " of a number below the smallest normal number"))
  }
  if (bn$base == "best") {
    # BESTw. writes the whole vector at once (missing values included)
    return(fmt_best(x, w))
  }
  # all values at once; the first value (in order) whose text is not supported
  # fails loud
  code <- sas_miss_code(x)
  out <- character(length(x))
  miss <- which(!is.na(code))
  if (length(miss)) {
    # E8601DN writes a special missing value as an ordinary one
    if (bn$base == "e8601dn") {
      code[miss] <- 1L
    }
    out[miss] <- fmt_missing_v(miss_text(code[miss]), bn$base, w, d)
  }
  i <- which(is.na(code))
  if (length(i)) {
    r <- fmt_num_v(x[i], bn, w, d, fmt$d)
    r[c("text", "err")] <- fmt_num_domain(x[i], bn$base, w, d, r)
    raise_first(r$err)
    out[i] <- r$text
  }
  out
}

# Dw.p: the value rounded half away from zero to a number of decimals that
# depends on the width, p (3 when omitted), the sign and the magnitude
# 10^k <= |value| < 10^(k+1), right-aligned; values of one magnitude line up
# on the decimal point.  The decimals come from a table over w = 6..14,
# p = 1, 2, 3, 4, 6 and k = -9..12 (inst/formats/d_decimals.csv); where the
# table marks the E form the text is BESTw.  Other widths, p values and
# magnitudes, and a rounding that reaches the next magnitude fail loud.
# `best` gives the E form (a caller may narrow BESTw. where the kernel has no
# rule of its own).
d_decimals <- local({
  tab <- NULL
  function() {
    if (is.null(tab)) {
      f <- system.file("formats", "d_decimals.csv", package = "sasonr.functions")
      tab <<- utils::read.csv(
        f,
        colClasses = c("integer", "integer", "character", "integer", "integer")
      )
    }
    tab
  }
})

fmt_d <- function(v, w, p, best = fmt_best) {
  r <- fmt_d_v(v, w, p, if (identical(best, fmt_best)) NULL else best)
  raise_first(r$err)
  r$text
}

# Dw.p of values that are not missing, all at once: list(text, err).  `best`:
# NULL for BESTw., or a function(v, w) that writes a vector of values.
fmt_d_v <- function(v, w, p, best = NULL) {
  if (is.na(p)) {
    p <- 3L
  }
  n <- length(v)
  text <- rep(NA_character_, n)
  err <- rep(NA_character_, n)
  what <- function(j) paste0("format D", w, ".", p, " of ", fmt17(v[j]))
  z <- v == 0
  nzero <- z & 1 / v < 0
  err[nzero] <- paste0(what(nzero), " (negative zero)")
  text[z & !nzero] <- pad_left("0", w)
  i <- which(!z)
  if (!length(i)) {
    return(list(text = text, err = err))
  }
  vi <- v[i]
  a <- abs(vi)
  k <- floor(log10(a))
  lo <- a < 10^k
  k[lo] <- k[lo] - 1
  hi <- a >= 10^(k + 1)
  k[hi] <- k[hi] + 1
  tab <- d_decimals()
  tab <- tab[tab$w == w & tab$p == p, , drop = FALSE]
  # beyond the table the E form goes on when the table ends in it
  kk <- ifelse(k > 12, 12, ifelse(k < -9, -9, k))
  key <- paste(tab$sign, tab$k)
  dup <- key[duplicated(key)]
  want <- paste(c("+", "-")[(vi < 0) + 1L], kk)
  at <- match(want, key)
  at[want %in% dup] <- NA_integer_
  hit <- tab$d[at]
  none <- is.na(at) | (kk != k & !is.na(hit))
  err[i[none]] <- what(i[none])
  # the E form is the BESTw. text
  ef <- which(!none & is.na(hit))
  if (length(ef)) {
    if (is.null(best)) {
      r <- best_values(vi[ef], as.integer(w))
      e <- r$text
      bad <- !is.na(r$err)
      err[i[ef[bad]]] <- r$err[bad]
      e[!bad] <- pad_left(e[!bad], w)
    } else {
      e <- best(vi[ef], w)
      bad <- rep(FALSE, length(ef))
    }
    noe <- !bad & !grepl("E", e, fixed = TRUE)
    err[i[ef[noe]]] <- paste0(what(i[ef[noe]]), " (E form)")
    ok <- !bad & !noe
    text[i[ef[ok]]] <- e[ok]
  }
  for (hd in unique(hit[!none & !is.na(hit)])) {
    g <- which(!none & !is.na(hit) & hit == hd)
    r <- display_round_v(vi[g], hd)
    bad <- !is.na(r$err)
    err[i[g[bad]]] <- r$err[bad]
    nx <- !bad & (is.na(r$text) | suppressWarnings(as.numeric(r$text)) >= 10^(k[g] + 1))
    err[i[g[nx]]] <- paste0(what(i[g[nx]]), " (rounding to the next magnitude)")
    s <- paste0(c("", "-")[(vi[g] < 0) + 1L], r$text)
    wide <- !bad & !nx & nchar(s) > w
    err[i[g[wide]]] <- what(i[g[wide]])
    ok <- !bad & !nx & !wide
    text[i[g[ok]]] <- pad_left(s[ok], w)
  }
  list(text = text, err = err)
}

# HEX16.: the IEEE 754 bytes of the value (big-endian); other widths write the
# integer part in two's complement, which is not implemented
fmt_hex_num_v <- function(v, w) {
  n <- length(v)
  if (w != 16L) {
    msg <- paste0("format HEX", w, ". for numeric values (only HEX16.)")
    return(list(text = rep(NA_character_, n), err = rep(msg, n)))
  }
  b <- matrix(
    toupper(as.character(writeBin(as.double(v), raw(), size = 8L, endian = "big"))),
    nrow = 8L
  )
  list(text = do.call(paste0, lapply(1:8, function(r) b[r, ])), err = rep(NA_character_, n))
}

fmt_hex_num <- function(v, w) {
  r <- fmt_hex_num_v(v, w)
  raise_first(r$err)
  r$text
}

#' Format width actually used (explicit or default) for a spec
#' @noRd
fmt_width <- function(fmt, x_char = fmt$char) {
  if (!is.na(fmt$w)) {
    return(fmt$w)
  }
  uf <- user_fmt(fmt$name, x_char)
  if (!is.null(uf)) {
    return(uf$default_w)
  }
  if (fmt$char || x_char) {
    return(NA_integer_)
  }
  bn <- fmt_base_name(if (fmt$name %in% c("", "f")) "w" else fmt$name)
  if (is.null(bn)) {
    return(12L)
  }
  w <- registry_defw("format", fmt)
  if (!is.na(w)) {
    return(w)
  }
  vctrs::vec_cast(num_fmt_defaults[[bn$base]], integer())
}
# PUT() / INPUT() functions ----------------------------------------------------

#' SAS `PUT(source, format.)`
#'
#' Writes a value with a format. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Value to format; numeric for numeric formats, character for character ($) formats.
#' @param fmt Parsed format specification: a list with elements `name`, `w`, `d`, `char` and `text`, as produced by the translator from a format written as `name w.d` (e.g. `8.3`, `z5.`, `$5.`). In SAS code this is the format name itself, not a string.
#' @param align Optional alignment written after the format: 'l' left-aligns (-L), 'r' right-aligns (-R), 'c' centers (-C) the formatted value within the width. Default none.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_put.R
#' @family special functions
#' @name sas_fn_put
NULL

#' @export
sas_fn_put <- function(x, fmt, align = NULL, .at = NULL) {
  # one value (row-wise code): put_value1() where it applies
  if (is.null(align)) {
    one <- put_value1(x, fmt)
    if (!is.null(one)) {
      return(one)
    }
  }
  out <- sas_fmt_apply(x, fmt)
  if (is.character(x) && !fmt$char && is.null(user_fmt(fmt$name, TRUE))) {
    abort_runtime(paste0("numeric format ", fmt$text, " applied to a character value in PUT()"))
  }
  if (!is.null(align)) {
    w <- nchar(out)
    s <- strip_both(out)
    out <- switch(
      align,
      l = just_left(s, w[1]),
      r = formatC(s, width = w[1]),
      c = {
        lp <- (w - nchar(s)) %/% 2
        just_left_each(paste0(strrep(" ", lp), s), w)
      }
    )
  }
  out
}

# PUT() of one value with a parsed format of a given width: the text
# sas_fmt_apply() writes, by the same steps without the vector bookkeeping, for
#   - a character value of ASCII bytes with $w. or $CHARw.;
#   - a number (not missing, finite, 0 or normal) with
#       BESTw. (fmt_best()),
#       w.d, Fw.d, Zw.d and COMMAw.d when the full text with d decimals
#       (at most 14) of a value below 1E15 fits (the first step of the fit
#       ladder, fit_number_v()),
#       the date formats DATE, YYMMDD, MMDDYY, DDMMYY (with separator
#       variants), E8601DA, IS8601DA and the datetime formats DATETIME,
#       E8601DT, IS8601DT for dates from 1582 to 9999 (fmt_date_v()).
# NULL for every other call (sas_fmt_apply() then gives the text or the error);
# user formats of the session are left to sas_fmt_apply().
put_value1 <- function(x, fmt) {
  if (length(x) != 1L || !is.list(fmt) || !(is.character(x) || is.double(x)) || is.na(x)) {
    return(NULL)
  }
  name <- fmt$name
  w <- fmt$w
  if (!is.character(name) || length(name) != 1L || is.na(name) || length(w) != 1L || is.na(w)) {
    return(NULL)
  }
  if (!is.numeric(w) || w < 1 || w > 32767 || w != trunc(w)) {
    return(NULL)
  }
  w <- as.integer(w)
  char <- isTRUE(fmt$char)
  if (is.character(x)) {
    if (!char || !name %in% c("", "char") || !is.null(user_fmt(name, TRUE)) || chr_any_wide(x)) {
      return(NULL)
    }
    n <- nchar(x)
    return(if (n >= w) substr(x, 1L, w) else paste0(x, strrep(" ", w - n)))
  }
  if (
    char || !is.finite(x) || (x != 0 && abs(x) < sas_double_min) || !is.null(user_fmt(name, FALSE))
  ) {
    return(NULL)
  }
  if (name == "best") {
    return(fmt_best(x, w))
  }
  fd <- fmt$d
  if (length(fd) != 1L) {
    return(NULL)
  }
  if (!is.na(fd) && (!is.numeric(fd) || fd != trunc(fd))) {
    return(NULL)
  }
  d <- if (is.na(fd)) 0L else as.integer(fd)
  if (name %in% c("", "f", "z", "comma")) {
    a <- abs(x)
    if (d < 0L || d > 14L || a >= 1e15 || (d > 0L && x == trunc(x) && a * 10^d >= 2^53)) {
      return(NULL)
    }
    t <- display_round_1(x, d)
    if (is.null(t)) {
      return(NULL)
    }
    if (name == "comma") {
      t <- add_commas(t)
    }
    neg <- x < 0
    k <- w - nchar(t) - neg
    if (k < 0L) {
      return(NULL)
    }
    if (name == "z") {
      return(paste0(if (neg) "-", strrep("0", k), t))
    }
    return(paste0(strrep(" ", k), if (neg) "-", t))
  }
  bn <- fmt_base_name(name)
  if (is.null(bn) || !bn$base %in% put1_date_bases) {
    return(NULL)
  }
  put_date1(x, bn$base, w, bn$sep, fd)
}

put1_date_bases <- c(
  "date",
  "yymmdd",
  "mmddyy",
  "ddmmyy",
  "e8601da",
  "is8601da",
  "datetime",
  "e8601dt",
  "is8601dt"
)

# fmt_date_v() of one value `v` (finite) for the bases of put1_date_bases:
# the text, or NULL where fmt_date_v() writes asterisks for the range or
# fails loud.
put_date1 <- function(v, base, w, sep, d) {
  if (base %in% c("datetime", "e8601dt", "is8601dt")) {
    nd <- if (is.na(d)) 0L else d
    r <- round_half_away_v(v, nd)
    m <- 10^nd
    if (v < 0 && abs(v) * m - floor(abs(v) * m) == 0.5) {
      r$r <- -floor(abs(v) * m) / m
    }
    if (!is.na(r$err) || near_half_below(v, nd)) {
      return(NULL)
    }
    v <- r$r
  }
  dd <- if (base %in% dt_fmt_bases) floor(v / 86400) else floor(v)
  if (dd < -138061 || dd > 2936548) {
    return(NULL)
  }
  p <- civil(dd)
  if (base %in% y9999_fmt_bases && p$y > 9999) {
    return(NULL)
  }
  b <- date_body_v(base, p, v, w, sep, d)
  if (!is.na(b$err)) {
    return(NULL)
  }
  s <- b$text
  if (nchar(s) > w) stars(w) else pad_left(s, w)
}

# PUTN/PUTC/INPUTN/INPUTC name their format at run time: the analyzer cannot
# check it, so every distinct format is checked against the feature registry
# here (strict mode: an unsupported format fails loud; registry.R).
putn_check <- function(f, kind) {
  if (is.null(user_fmt(f$name, f$char, if (kind == "informat") "invalue" else "value"))) {
    feature_check(kind, fmt_registry_name(f), context = "runtime")
  }
  invisible(f)
}

#' SAS `PUTN(source, format <, w <, d>>)`
#'
#' Writes a numeric value with a format given at run time. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value to format.
#' @param fmt Numeric format name given as a string, e.g. 'comma10.'.
#' @param w Optional numeric width that overrides the format width.
#' @param d Optional number of decimal places that overrides the format's.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: w.d rounds the exact binary value half away from zero with a 1-ulp fuzz, writes -0.00 for negatives that round to zero and falls back to E notation when the value does not fit the width; `sprintf()` rounds half to even.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_putn.R
#' @family special functions
#' @name sas_fn_putn
NULL

#' @export
sas_fn_putn <- function(x, fmt, w = NULL, d = NULL, .at = NULL) {
  fmt_arg_check(w, d)
  for (sp in Filter(function(t) !is.na(t) && nzchar(trimws(t)), unique(fmt))) {
    putn_check(putn_spec(sp, NULL, NULL), "format")
  }
  n <- length(x)
  loc <- fmt_arg_groups(n, fmt, w, d)
  # one format, width and decimals for all values (the usual call)
  if (length(loc) == 1L) {
    return(sas_fmt_apply(x, putn_spec(fmt[1L], w[1L], d[1L])))
  }
  # a format, width or decimals per row: the values of each distinct
  # combination written together
  fmt <- rep_len(fmt, n)
  w <- fmt_arg_rep(w, n)
  d <- fmt_arg_rep(d, n)
  out <- character(n)
  rows_group_apply(loc, function(i) {
    out[i] <<- sas_fmt_apply(x[i], putn_spec(fmt[i[1L]], w[i[1L]], d[i[1L]]))
  })
  out
}
#' SAS `PUTC(source, format <, w>)`
#'
#' Writes a character value with a format given at run time. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character value to format.
#' @param fmt Character format name given as a string, e.g. '$upcase3.'.
#' @param w Optional numeric width that overrides the format width.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_putc.R
#' @family special functions
#' @name sas_fn_putc
NULL

#' @export
sas_fn_putc <- function(x, fmt, w = NULL, .at = NULL) sas_fn_putn(x, fmt, w)

putn_spec <- function(text, w, d) {
  f <- sas_fmt(text)
  # the optional width/decimals override the format's only when valid (else
  # see fn_policy: a width that is not a whole number is invalid, the row's
  # result is replaced there)
  if (!is.null(w) && !is.na(w) && w >= 1 && w < 1e300 && w == trunc(w)) {
    f$w <- as.integer(w)
  }
  if (!is.null(d) && !is.na(d) && d >= 0 && d < 1e300) {
    f$d <- as.integer(d)
  }
  # $ without a width is $1.
  if (f$char && !nzchar(f$name) && is.na(f$w)) {
    f$w <- 1L
  }
  f
}

# The width and decimals arguments of PUTN, PUTC, INPUTN and INPUTC: numbers
# (one per row or one for all rows), or omitted.
fmt_arg_check <- function(w, d) {
  for (a in list(w, d)) {
    if (!is.null(a) && !is.numeric(a) && !all(is.na(a))) {
      abort_unsupported(
        "PUTN, PUTC, INPUTN or INPUTC with a width or decimals that is not a number"
      )
    }
  }
  invisible()
}

fmt_arg_rep <- function(a, n) if (is.null(a)) NULL else rep_len(as.numeric(a), n)

# The rows of each distinct combination of the per-row arguments (format,
# width, decimals; NULL ones left out) of PUTN, PUTC, INPUTN and INPUTC, in
# the order of their first rows: one group when every argument is a single
# value.
fmt_arg_groups <- function(n, ...) {
  if (n == 0L) {
    return(list())
  }
  a <- Filter(Negate(is.null), list(...))
  if (all(lengths(a) == 1L)) {
    return(list(seq_len(n)))
  }
  a <- lapply(a, rep_len, n)
  names(a) <- paste0("a", seq_along(a))
  vctrs::vec_group_loc(vctrs::new_data_frame(a, n = n))$loc
}

# Calls f(i) for each group of rows i (groups in the order of their first
# rows).  When groups fail, the error of the earliest failing row is
# signalled, as a loop over the rows would: a failing group is run again on
# its leading rows to find its first failing row, and groups that start after
# the earliest failure found so far are not run.
rows_group_apply <- function(loc, f) {
  fail <- NULL
  fail_row <- Inf
  for (i in loc) {
    if (i[1L] >= fail_row) {
      break
    }
    e <- rows_group_try(f, i)
    if (is.null(e)) {
      next
    }
    lo <- 1L
    hi <- length(i)
    while (lo < hi) {
      mid <- (lo + hi) %/% 2L
      e2 <- rows_group_try(f, i[seq_len(mid)])
      if (is.null(e2)) {
        lo <- mid + 1L
      } else {
        hi <- mid
        e <- e2
      }
    }
    if (i[hi] < fail_row) {
      fail_row <- i[hi]
      fail <- e
    }
  }
  if (!is.null(fail)) {
    stop(fail)
  }
  invisible()
}
rows_group_try <- function(f, i) {
  tryCatch(
    {
      f(i)
      NULL
    },
    error = function(e) e
  )
}

# Dw.p over a table column: the values that are not written in the E form
# share the fewest decimals any of them takes on its own (per value: fmt_d);
# zero takes those decimals ("0" in a column of zeros); a missing value is
# "." in the column of the decimal point (PROC UNIVARIATE Basic Statistical
# Measures).
fmt_d_column <- function(v, w, p) {
  out <- rep(just_right(".", w), length(v))
  ok <- !is.na(v)
  if (!any(ok)) {
    return(out)
  }
  vo <- v[ok]
  each <- fmt_d(vo, w, p)
  e_form <- grepl("E", each, fixed = TRUE)
  nz <- vo != 0 & !e_form
  d <- 0L
  if (any(nz)) {
    s <- trimws(each[nz])
    dot <- grepl(".", s, fixed = TRUE)
    d <- min(ifelse(dot, nchar(sub("^[^.]*\\.", "", s)), 0L))
  }
  txt <- each
  fix <- which(!e_form & (vo != 0 | any(nz)))
  if (length(fix)) {
    x <- vo[fix]
    r <- display_round_v(x, d)
    # the first value in order that cannot be written fails loud
    bad <- which(!is.na(r$err) | is.na(r$text))
    if (length(bad)) {
      b <- bad[1L]
      if (!is.na(r$err[b])) {
        abort_unsupported(r$err[b])
      }
      abort_unsupported(paste0(
        "format D",
        w,
        ".",
        p,
        " of ",
        format(x[b], digits = 17),
        " in a column"
      ))
    }
    txt[fix] <- just_right_each(paste0(ifelse(x < 0, "-", ""), r$text), w)
  }
  out[ok] <- txt
  if (d > 0L) {
    out[!ok] <- just_right(paste0(".", strrep(" ", d)), w)
  }
  out
}
# Formats -----------------------------------------------------------------

strip_zeros <- function(s) ifelse(grepl(".", s, fixed = TRUE), sub("\\.?0+$", "", s), s)

# 15 digits of v (a leading "0" counts as a digit): the first 15 digits of
# the display value fl(|v| * (1 + 2^-52)), truncated (just below the next
# 15-digit decimal, the digits round up exactly when the display value reaches
# it).
best_digits15 <- function(v, w) {
  if (!length(v)) {
    return(numeric())
  }
  a <- abs(v)
  intd <- ifelse(a < 1, 1L, nchar(sprintf("%.0f", floor(a))))
  dd <- pmax(15L - intd, 0L)
  s <- sprintf("%.*f", dd + 25L, display_value(a))
  dot <- regexpr(".", s, fixed = TRUE)
  keep <- paste0(substr(s, 1L, dot - 1L), substr(s, dot + 1L, dot + dd))
  nk <- nchar(keep)
  r <- as.numeric(paste0(substr(keep, 1L, nk - dd), ".", substring(keep, nk - dd + 1L)))
  ifelse(v < 0, -r, r)
}

# Significant digits shown by a BESTw. text (leading and trailing zeros and
# the exponent not counted)
best_sig <- function(s) {
  d <- gsub("[^0-9]", "", sub("E.*$", "", s))
  nchar(sub("0+$", "", sub("^0+", "", d)))
}

# BESTw. text (right-aligned to width w); the private fast path behind
# sas_fmt_apply().
fmt_best <- function(x, w = 12L) {
  w <- vctrs::vec_cast(w %||% 12L, integer())
  # one whole number whose digits fit (row-wise code): the steps below for it
  # (best_values() writes its digits, 0 for zero)
  if (
    is.double(x) && length(x) == 1L && length(w) == 1L && !is.na(w) && is.finite(x) && x == trunc(x)
  ) {
    s <- if (x == 0) "0" else sprintf("%.0f", x)
    k <- w - nchar(s)
    if (k >= 0L) {
      return(paste0(strrep(" ", k), s))
    }
  }
  code <- sas_miss_code(x)
  out <- character(length(x))
  err <- rep(NA_character_, length(x))
  miss <- which(!is.na(code))
  out[miss] <- miss_text(code[miss])
  # -0 is written as 0, and so is a number below the smallest normal number
  # (only an informat such as HEX16. stores one)
  zero <- which(is.na(code) & (x == 0 | abs(x) < sas_double_min))
  out[zero] <- "0"
  i <- which(is.na(code) & abs(x) >= sas_double_min)
  if (length(i)) {
    r <- best_values(x[i], w)
    out[i] <- r$text
    err[i] <- r$err
  }
  # the first value (in order) whose text is not supported fails loud
  raise_first(err)
  # right-aligned in w columns (the texts are ASCII)
  pad <- w - nchar(out)
  pad[pad < 0L] <- 0L
  paste0(strrep(" ", pad), out)
}

# BESTw. text of non-missing, non-zero values, all at once: list(text, err).
# Each step works on the values without an error so far; err keeps the first
# message of each value.
best_values <- function(v, w) {
  n <- length(v)
  neg <- v < 0
  err <- rep(NA_character_, n)
  put_err <- function(i, msg) {
    k <- is.na(err[i])
    err[i[k]] <<- msg[k]
  }
  a <- abs(v)
  nb <- which((w <= 5L & a < 1) | (w <= 7L & a < 1e-3))
  if (length(nb)) {
    put_err(
      nb,
      paste0(
        "BEST",
        w,
        ". for a value below 1 in magnitude (",
        fmt17(v[nb]),
        "): the narrow-width rules are not supported"
      )
    )
  }
  inf <- which(is.infinite(v))
  if (length(inf)) {
    put_err(inf, rep(paste0("BEST", w, ". of an infinite value: not supported"), length(inf)))
  }
  live <- function() is.na(err)
  # above 16 columns at most 15 digits are written (a leading 0 counts),
  # truncating unless the value lies within the display fuzz below the next
  # digit
  if (w > 16L) {
    b <- which(live() & v != trunc(v) & a >= 1e-5)
    v[b] <- best_digits15(v[b], w)
    a <- abs(v)
  }
  s <- rep(NA_character_, n)
  wh <- which(live() & v == trunc(v) & a < 10^w)
  s[wh] <- sprintf("%.0f", v[wh])
  s[wh[nchar(s[wh]) > w]] <- NA_character_
  # fixed notation: the largest number of decimals d (at most 15 significant
  # digits) whose text fits in w columns, one d at a time over all values;
  # above 15 columns a value below 1E-5 is written in E notation (below)
  f <- which(live() & is.na(s) & !(w > 15L & a < 1e-5))
  if (length(f)) {
    vf <- v[f]
    af <- a[f]
    ub <- 14L - as.integer(floor(log10(af)))
    ub[ub < 0L] <- 0L
    ub[ub > w - 1L] <- w - 1L
    # widths that cannot fit before rounding are skipped (rounding adds at
    # most one digit): a value takes part from its largest d that may fit
    intlen <- nchar(sprintf("%.0f", trunc(af))) + neg[f]
    top <- w - intlen - 1L
    k <- top > ub
    top[k] <- ub[k]
    fopen <- rep(TRUE, length(f))
    for (d in seq(max(top, 0L), 0L)) {
      j <- which(fopen & (if (d > 0L) d <= top else intlen <= w))
      if (!length(j)) {
        next
      }
      if (w > 16L) {
        # above 16 columns v already holds the 15 digits (best_digits15):
        # written as they are; dropping some of them is not supported
        r <- display_fixed_v(vf[j], d, exact = TRUE)
        ne <- which(is.na(r$err))
        drop <- ne[as.numeric(r$text[ne]) != vf[j[ne]]]
        if (length(drop)) {
          r$err[drop] <- paste0(
            "BEST",
            w,
            ". of ",
            fmt17(vf[j[drop]]),
            ": fewer than its 15 digits in fixed ",
            "notation is not supported"
          )
        }
      } else {
        # the one display engine (half away from zero on the display value)
        r <- display_fixed_v(vf[j], d)
      }
      e <- !is.na(r$err)
      put_err(f[j[e]], r$err[e])
      fopen[j[e]] <- FALSE
      cand <- strip_zeros(r$text)
      fit <- !e & nchar(cand) <= w
      keep <- fit & !(cand %in% c("0", "-0"))
      s[f[j[keep]]] <- cand[keep]
      fopen[j[fit]] <- FALSE
    }
  }
  sci <- rep(NA_character_, n)
  tiny <- a < 1e-5
  if (w <= 15L) {
    # too large for fixed notation: the E form of w.d (integer mantissa
    # allowed); else (values below 1 or below 1E-5) the E form of w.d too
    g <- which(live() & (is.na(s) | tiny))
    if (length(g)) {
      r <- sci_fit_v(v[g], w)
      put_err(g, r$err)
      sci[g] <- r$text
      big <- g[a[g] >= 1 & is.na(s[g])]
      # w.d writes an integer mantissa ("25E5"); for BEST6. of 2500000 the
      # choice between that and "2.5E6" is not supported
      im <- big[!is.na(sci[big]) & grepl("^-?[0-9]{2,}E", sci[big])]
      put_err(
        im,
        paste0(
          "BEST",
          w,
          ". of ",
          fmt17(v[im]),
          " in E notation with an integer mantissa (",
          sci[im],
          "): not supported"
        )
      )
      below1 <- setdiff(g, big)
      below1 <- below1[live()[below1] & !is.na(sci[below1]) & a[below1] < 1]
      if (length(below1)) {
        sci[below1] <- best_below1(v[below1], w, sci[below1], put_err, below1)
      }
    }
  } else {
    g <- which(live() & (is.na(s) | tiny))
    if (length(g)) {
      sci[g] <- best_wide_e(v[g], w, put_err, g)
    }
  }
  # tiny values: E notation when it shows at least as many significant digits
  # (BEST12. of 1E-6 is 1E-6; below 1E-5 the E form wins a tie at every
  # width; at widths above 15 a value below 1E-5 is written in E notation)
  ch <- which(live() & !is.na(sci))
  if (length(ch)) {
    ss <- s[ch]
    sg_sci <- best_sig(sci[ch])
    sg_s <- best_sig(ifelse(is.na(ss), "", ss))
    use <- is.na(ss) | sg_sci > sg_s | (tiny[ch] & sg_sci >= sg_s) | (w > 15L & tiny[ch])
    s[ch[use]] <- sci[ch[use]]
  }
  text <- s
  text[is.na(s)] <- strrep("*", w)
  text[!live()] <- NA_character_
  list(text = text, err = err)
}

# Below 1 (BESTw., w <= 15): when the decimal mantissa has room for fewer
# than three digits (trailing zeros counted), an integer mantissa with a
# negative exponent that shows more digits, or as many in fewer columns, is
# written instead (-102E-14, -16E-13); the rule holds for BEST8.-BEST12. and
# is applied at every width that reaches here.  `idx` are the positions of v
# for put_err().
best_below1 <- function(v, w, sci, put_err, idx) {
  n <- length(v)
  ok <- rep(TRUE, n)
  neg <- v < 0
  pre <- sci_digits_v(v)
  fail <- function(j, e) {
    if (!length(j)) {
      return()
    }
    b <- which(!is.na(e))
    put_err(idx[j[b]], e[b])
    ok[j[b]] <<- FALSE
  }
  # the largest k (mantissa decimals) whose E form fits
  kfit <- rep(-1L, n)
  open <- rep(TRUE, n)
  for (k in seq(min(w - 2L, 12L), 0L)) {
    j <- which(open & ok)
    if (!length(j)) {
      break
    }
    e <- sci_dec_v(v[j], k, pre = sci_digits_sub(pre, j))
    fail(j, e$err)
    fits <- is.na(e$err) & neg[j] + (k + 1L) + (k > 0L) + 1L + nchar(as.character(e$ex)) <= w
    kfit[j[fits]] <- k
    open[j[fits]] <- FALSE
  }
  alt <- rep(NA_character_, n)
  sg <- best_sig(sci)
  for (nd in 2:min(13L, w)) {
    j <- which(ok & kfit >= 0L & kfit + 1L < 3L)
    if (!length(j)) {
      break
    }
    e <- sci_dec_v(v[j], nd - 1L, pre = sci_digits_sub(pre, j))
    fail(j, e$err)
    digits <- gsub(".", "", e$mant, fixed = TRUE)
    d2 <- sub("0+$", "", digits)
    t <- paste0(ifelse(neg[j], "-", ""), d2, "E", e$ex - (nchar(d2) - 1L))
    better <- is.na(e$err) &
      nchar(t) <= w &
      nchar(d2) >= sg[j] &
      (nchar(d2) > sg[j] | nchar(t) < nchar(sci[j]))
    aj <- alt[j]
    st <- best_sig(t)
    sa <- best_sig(ifelse(is.na(aj), "", aj))
    take <- better & (is.na(aj) | st > sa | (st == sa & nchar(t) < nchar(aj)))
    alt[j[take]] <- t[take]
  }
  ifelse(is.na(alt), sci, alt)
}

# Wide widths (w > 15): as many mantissa decimals k as fit in w (at most 14
# significant digits): k >= 13 the 14-digit rule (e14_digits, k passed on),
# k <= 12 sci_dec_text; a text that still does not fit fails loud.  `idx`
# are the positions of v for put_err().
best_wide_e <- function(v, w, put_err, idx) {
  n <- length(v)
  a <- abs(v)
  neg <- v < 0
  sgn <- ifelse(neg, "-", "")
  out <- rep(NA_character_, n)
  ok <- rep(TRUE, n)
  fail <- function(j, e) {
    if (!length(j)) {
      return()
    }
    b <- which(!is.na(e))
    put_err(idx[j[b]], e[b])
    ok[j[b]] <<- FALSE
  }
  ex0 <- as.integer(sub("^.*e", "", sprintf("%.13e", a)))
  k <- w - neg - 3L - (ex0 < 0) - nchar(as.character(abs(ex0)))
  # BEST16.-BEST19. and k = 13: the choice of k and the 14th-digit carry
  # are not supported (fail loud), except for mantissas of at most 4
  # significant digits (BEST16. of -1E15, 1E20, 1.234E-7, 1E-10), where
  # every k >= 3 and every carry rule give the same text
  nsig <- nchar(sub("0+$", "", gsub("[^0-9]", "", sub("e.*$", "", sprintf("%.14e", a)))))
  j <- which((w <= 19L | k == 13L) & nsig > 4L)
  fail(
    j,
    paste0(
      "BEST",
      w,
      ". of ",
      fmt17(v[j]),
      " in E notation",
      if (w <= 19L) " at widths 16-19" else " with 13 mantissa decimals",
      ": not supported"
    )
  )
  j <- which(ok & k >= 13L)
  if (length(j)) {
    g <- e14_digits_v(v[j], k[j])
    fail(j, g$err)
    m <- sub("0+$", "", g$keep)
    m <- ifelse(nchar(m) > 1L, paste0(substr(m, 1L, 1L), ".", substring(m, 2L)), m)
    out[j] <- paste0(sgn[j], m, "E", ifelse(g$ex < 0, "-", ""), abs(g$ex))
  }
  for (kk in sort(unique(k[ok & k < 13L]))) {
    j <- which(ok & k == kk)
    e <- sci_dec_v(v[j], kk)
    fail(j, e$err)
    out[j] <- e$text
  }
  j <- which(ok & nchar(out) > w)
  fail(
    j,
    paste0(
      "BEST",
      w,
      ". of ",
      fmt17(v[j]),
      ": the E form ",
      out[j],
      " does not fit (not supported)"
    )
  )
  out
}

check_format_width <- function(fmt, line) {
  if (fmt$char || !is.null(user_fmt(fmt$name, fmt$char))) {
    return(invisible())
  }
  nm <- if (nzchar(fmt$name)) fmt$name else "w"
  # format widths outside the SAS range are an error ("Width specified for format X is invalid")
  rng <- num_fmt_width_range[[nm]]
  if (is.null(rng) && !is.null(fmt_base_name(nm)$sep)) {
    rng <- c(2, 10)
  }
  if (!is.null(rng) && !is.na(fmt$w) && (fmt$w < rng[1] || fmt$w > rng[2])) {
    abort_syntax(
      paste0(
        "Width specified for format ",
        toupper(if (nzchar(fmt$name)) fmt$name else "F"),
        " is invalid"
      ),
      line
    )
  }
  # PVALUE's default of 4 decimals needs a width of at least 5
  if (nm == "pvalue" && !is.na(fmt$w) && is.na(fmt$d) && fmt$w <= 4) {
    abort_syntax(
      sprintf(
        "The decimal specification of 4 must be less than the width specification of %d (ERROR 156-185)",
        fmt$w
      ),
      line
    )
  }
  if (
    !is.na(fmt$d) &&
      !is.na(fmt$w) &&
      fmt$d >= fmt$w &&
      nm %in% c("w", "f", "z", "comma", "dollar", "commax", "dollarx")
  ) {
    abort_syntax(paste0("Decimal specified for format ", fmt$text, " is invalid"), line)
  }
  invisible()
}

# Format name, width and registry check shared by the engine's format checks
# and the macro processor (%SYSFUNC formats and format arguments).
fmt_check <- function(fmt, line = NULL) {
  if (is.null(fmt)) {
    return(invisible())
  }
  if (!fmt_known(fmt) || (fmt$name == "" && is.na(fmt$w) && !fmt$char)) {
    abort_unsupported(paste0("format ", fmt$text), line)
  }
  check_format_width(fmt, line)
  if (is.null(user_fmt(fmt$name, fmt$char))) feature_check("format", fmt_registry_name(fmt), line)
}
