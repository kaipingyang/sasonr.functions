# Dates and times (SAS dates count days from 1960-01-01) ------------------

sas_epoch <- as.Date("1960-01-01")
month_abb <- c("JAN", "FEB", "MAR", "APR", "MAY", "JUN", "JUL", "AUG", "SEP", "OCT", "NOV", "DEC")

#' Convert a date/time/datetime literal body to its SAS numeric value
#' @keywords internal
sas_parse_dt_literal <- function(text, kind) {
  text <- trimws(text)
  parse_date <- function(s) {
    m <- regmatches(s, regexec("^([0-9]{1,2})([A-Za-z]{3})([0-9]{2}|[0-9]{4})$", s))[[1]]
    if (length(m) == 0) {
      return(NA_real_)
    }
    mon <- match(toupper(m[3]), month_abb)
    yr <- as.integer(m[4])
    if (nchar(m[4]) == 2) {
      yr <- if (yr < 40) 2000L + yr else 1900L + yr
    }
    d <- tryCatch(
      as.Date(sprintf("%04d-%02d-%02d", yr, mon, as.integer(m[2]))),
      error = function(e) NA
    )
    as.numeric(d - sas_epoch)
  }
  parse_time <- function(s) {
    parts <- as.numeric(strsplit(s, ":", fixed = TRUE)[[1]])
    if (length(parts) < 2 || length(parts) > 3 || anyNA(parts)) {
      return(NA_real_)
    }
    if (length(parts) == 2) {
      parts <- append(parts, 0)
    }
    sum(parts * c(3600, 60, 1))
  }
  switch(
    kind,
    date = parse_date(text),
    time = parse_time(text),
    datetime = {
      k <- regexpr(":", text, fixed = TRUE)
      if (k < 0) {
        return(NA_real_)
      }
      parse_date(substr(text, 1L, k - 1L)) * 86400 + parse_time(substring(text, k + 1L))
    },
    NA_real_
  )
}

# Numeric and hexadecimal literal conversions.  The same functions serve the
# DATA step parser and the PROC SQL parser; the messages and classes are the
# parser's syntax conditions.

sas_num_literal <- function(v, line = NULL) {
  val <- as.numeric(v)
  if (is.infinite(val)) {
    abort_syntax(paste0("Invalid number ", v), line)
  }
  if (val != 0 && abs(val) < .Machine$double.xmin) {
    abort_syntax(paste0("Invalid number ", v), line)
  }
  val
}

hex_to_str <- function(h, line = NULL, literal = NULL) {
  h <- gsub(" ", "", h, fixed = TRUE)
  if (nchar(h) %% 2 != 0 || grepl("[^0-9A-Fa-f]", h)) {
    if (is.null(literal)) {
      literal <- paste0("'", h, "'x")
    }
    abort_syntax(paste0("Invalid hexadecimal constant string ", literal, "."), line)
  }
  bytes <- strtoi(substring(h, seq(1, nchar(h), 2), seq(2, nchar(h), 2)), 16L)
  # an R string cannot hold the byte 00
  if (any(bytes == 0L)) {
    abort_unsupported("a hexadecimal constant with the byte 00", line)
  }
  rawToChar(as.raw(bytes))
}

# The expression node of a constant read by parse_sas_constant(), with its
# value: `dt_value`, when the caller has already validated and converted a
# date, time or datetime constant before the token is read.
constant_operand <- function(k, dt_value = NULL) {
  line <- k$line
  col <- k$col
  switch(
    k$kind,
    num = list(
      node = "num",
      value = sas_num_literal(k$text, line),
      text = k$text,
      kind = "num",
      line = line,
      col = col
    ),
    str = list(node = "str", value = k$text, line = line, col = col),
    missing = list(node = "missing", code = k$text, line = line, col = col),
    hexstr = list(
      node = "str",
      value = hex_to_str(k$text, line, paste0("'", k$text, "'x")),
      line = line
    ),
    {
      if (is.null(dt_value)) {
        dt_value <- sas_parse_dt_literal(k$text, k$kind)
        if (is.na(dt_value)) {
          abort_syntax(paste0("invalid ", k$kind, " constant '", k$text, "'"), line)
        }
      }
      list(
        node = "num",
        value = dt_value,
        text = k$text,
        kind = k$kind,
        line = line,
        col = col
      )
    }
  )
}

to_date <- function(x) sas_epoch + floor(x)

# SAS calendar ------------------------------------------------------------------
#
# Proleptic Gregorian calendar, except that the years divisible by 4000 have
# no 29 February (DAY('31DEC20000'd) is 31; R's Date would be 5 days
# off).  `g` counts Gregorian days from 1960-01-01; SAS day = g minus the
# skipped 29 Februaries before it.
# The civil-date conversion (`greg_days()`, `greg_civil()`) is adapted from
# Howard Hinnant's "chrono-Compatible Low-Level Date Algorithms" (public
# domain).
greg_days <- function(y, m, d) {
  y <- y - (m <= 2)
  era <- floor(y / 400)
  yoe <- y - era * 400
  mp <- (m + 9) %% 12
  doy <- floor((153 * mp + 2) / 5) + d - 1
  doe <- yoe * 365 + floor(yoe / 4) - floor(yoe / 100) + doy
  era * 146097 + doe - 719468 + 3653
}
greg_civil <- function(g) {
  z <- g - 3653 + 719468
  era <- floor(z / 146097)
  doe <- z - era * 146097
  yoe <- floor((doe - floor(doe / 1460) + floor(doe / 36524) - floor(doe / 146096)) / 365)
  doy <- doe - (365 * yoe + floor(yoe / 4) - floor(yoe / 100))
  mp <- floor((5 * doy + 2) / 153)
  d <- doy - floor((153 * mp + 2) / 5) + 1
  m <- ifelse(mp < 10, mp + 3, mp - 9)
  list(y = yoe + era * 400 + (m <= 2), m = m, d = d)
}
skip4000_g <- greg_days(c(4000, 8000, 12000, 16000, 20000), 3, 1)
skip4000_sas <- skip4000_g - seq_along(skip4000_g)
sas_day_to_greg <- function(d) {
  if (!any(d >= skip4000_sas[1L], na.rm = TRUE)) d else d + findInterval(d, skip4000_sas)
}
greg_to_sas_day <- function(g) {
  if (!any(g >= skip4000_g[1L], na.rm = TRUE)) g else g - findInterval(g, skip4000_g)
}

# One field of civil(); each computes only what it needs (the weekday needs
# no calendar).
date_part <- function(x, what) {
  if (what == "wday") {
    out <- as.numeric((floor(as.numeric(x)) + 5) %% 7 + 1) # 1 = Sunday
    out[is.na(x)] <- NA_real_
    return(out)
  }
  # the Gregorian day of the SAS calendar (sas_day_to_greg()) as a data.table
  # IDate (days from 1970-01-01, an integer); days beyond the integer range
  # and infinite days (where an IDate does not exist) take the calendar
  # arithmetic of greg_civil()
  g <- sas_day_to_greg(floor(as.numeric(x)))
  out <- rep(NA_real_, length(g))
  near <- !is.na(g) & abs(g) < 2e9
  ok <- which(near)
  if (length(ok)) {
    d <- structure(as.integer(g[ok] - 3653), class = c("IDate", "Date"))
    out[ok] <- switch(
      what,
      year = data.table::year(d),
      month = data.table::month(d),
      day = data.table::mday(d)
    )
  }
  far <- which(!is.na(g) & !near)
  if (length(far)) {
    out[far] <- greg_civil(g[far])[[switch(what, year = "y", month = "m", day = "d")]]
  }
  out
}
from_ymd <- function(y, m, d) {
  n <- max(length(y), length(m), length(d))
  if (length(y) != n || !is.double(y)) {
    y <- rep_len(as.numeric(y), n)
  }
  if (length(m) != n || !is.double(m)) {
    m <- rep_len(as.numeric(m), n)
  }
  if (length(d) != n || !is.double(d)) {
    d <- rep_len(as.numeric(d), n)
  }
  ok <- !is.na(y) & !is.na(m) & !is.na(d) & abs(y) < 1e6 & m >= 1 & m <= 12 & d >= 1
  if (!any(ok)) {
    return(rep(NA_real_, n))
  }
  if (all(ok)) {
    ok <- y == trunc(y) & m == trunc(m) & d == trunc(d)
    leap <- (y %% 4 == 0 & y %% 100 != 0) | (y %% 400 == 0 & y %% 4000 != 0)
    dim <- c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)[m] + (m == 2 & leap)
    ok <- ok & d <= dim
    if (all(ok)) {
      return(greg_to_sas_day(greg_days(y, m, d)))
    }
    out <- rep(NA_real_, n)
    if (any(ok)) {
      out[ok] <- greg_to_sas_day(greg_days(y[ok], m[ok], d[ok]))
    }
    return(out)
  }
  ok[ok] <- y[ok] == trunc(y[ok]) & m[ok] == trunc(m[ok]) & d[ok] == trunc(d[ok])
  out <- rep(NA_real_, n)
  if (!any(ok)) {
    return(out)
  }
  leap <- (y %% 4 == 0 & y %% 100 != 0) | (y %% 400 == 0 & y %% 4000 != 0)
  dim <- c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)[pmin(pmax(m, 1), 12)] + (m == 2 & leap)
  ok <- ok & d <= dim
  if (any(ok)) {
    out[ok] <- greg_to_sas_day(greg_days(y[ok], m[ok], d[ok]))
  }
  out
}
days_in_month <- function(y, m) {
  leap <- (y %% 4 == 0 & y %% 100 != 0) | (y %% 400 == 0 & y %% 4000 != 0)
  c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)[m] + (m == 2 & leap)
}

# MDY of years 1582-3999 (two-digit years through the window) with
# lubridate::make_date(), which gives a missing value for an invalid date as
# from_ymd() does; the other rows go to mdy_general().  NULL when the
# arguments are not double vectors of one length (or length 1), and for
# fewer than 8 values (where the fixed cost of make_date() is larger than the
# arithmetic of mdy_general()).
mdy_fast <- function(m, d, y) {
  n <- max(length(m), length(d), length(y))
  if (!is.double(m) || !is.double(d) || !is.double(y) || n < 8L) {
    return(NULL)
  }
  if (length(m) != n) {
    if (length(m) != 1L) {
      return(NULL)
    }
    m <- rep_len(m, n)
  }
  if (length(d) != n) {
    if (length(d) != 1L) {
      return(NULL)
    }
    d <- rep_len(d, n)
  }
  if (length(y) != n) {
    if (length(y) != 1L) {
      return(NULL)
    }
    y <- rep_len(y, n)
  }
  # one pass per argument; a missing value makes the range NA
  ry <- range(y)
  rm <- range(m)
  rd <- range(d)
  if (
    !anyNA(c(ry, rm, rd)) &&
      ry[1L] >= 0 &&
      ry[2L] < 4000 &&
      rm[1L] >= 1 &&
      rm[2L] < 13 &&
      rd[1L] >= 1 &&
      rd[2L] < 32
  ) {
    # all arguments positive: truncation is the floor
    yi <- as.integer(y)
    if (ry[1L] < 100) {
      yi <- yi + (yi < 100L) * (1900L + 100L * (yi < 40L))
    }
    if (ry[1L] >= 1582 || all(yi >= 1582L)) {
      return(as.numeric(lubridate::make_date(yi, as.integer(m), as.integer(d))) + 3653)
    }
  }
  miss <- is.na(y) | is.na(m) | is.na(d)
  yf <- floor(y)
  mf <- floor(m)
  df <- floor(d)
  yf <- yf + (yf >= 0 & yf < 100) * (1900 + 100 * (yf < 40))
  ok <- !miss & yf >= 1582 & yf < 4000 & mf >= 1 & mf <= 12 & df >= 1 & df <= 31
  out <- rep(NA_real_, n)
  i <- which(ok)
  if (length(i)) {
    out[i] <- as.numeric(lubridate::make_date(
      as.integer(yf[i]),
      as.integer(mf[i]),
      as.integer(df[i])
    )) +
      3653
  }
  bad <- which(!ok & !miss)
  if (length(bad)) {
    out[bad] <- mdy_general(m[bad], d[bad], y[bad])
  }
  out
}

mdy_general <- function(m, d, y) {
  # arguments are truncated to integers; years 0-99 use the YEARCUTOFF window
  # (1940-2039); valid years 1582-20000 (invalid arguments: fn_policy)
  y <- floor(y)
  i2 <- which(!is.na(y) & y >= 0 & y < 100)
  if (length(i2)) {
    yi <- y[i2]
    y[i2] <- ifelse(yi < 40, 2000 + yi, 1900 + yi)
  }
  out <- from_ymd(y, floor(m), floor(d))
  bad_y <- !is.na(y) & (y < 1582 | y > 20000)
  if (any(bad_y)) {
    out[bad_y] <- NA_real_
  }
  out
}
