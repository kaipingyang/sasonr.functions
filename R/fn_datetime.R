# Dates and times -----------------------------------------------------------------

#' SAS `DHMS(date, hour, minute, second)`
#'
#' Datetime from date, hour, minute and second. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param d Numeric SAS date value (days since 1 January 1960; negative values are dates before 1960). A missing value gives a missing result.
#' @param h Numeric hours; values above 23 carry over into later days. Missing gives missing.
#' @param m Numeric minutes; values above 59 carry over. Missing gives missing.
#' @param s Numeric seconds, fractions allowed. Missing gives missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_dhms.R
#' @family datetime functions
#' @name sas_fn_dhms
NULL

#' @export
sas_fn_dhms <- function(d, h, m, s, .at = NULL) d * 86400 + h * 3600 + m * 60 + s
#' SAS `DATETIME()`
#'
#' Current datetime. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_datetime.R
#' @family datetime functions
#' @name sas_fn_datetime
NULL

#' @export
sas_fn_datetime <- function(.at = NULL) {
  as.numeric(difftime(Sys.time(), as.POSIXct("1960-01-01", tz = "UTC"), units = "secs")) +
    as.numeric(format(Sys.time(), "%z")) / 100 * 3600
}
#' SAS `TIME()`
#'
#' Current time of day. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_time.R
#' @family datetime functions
#' @name sas_fn_time
NULL

#' @export
sas_fn_time <- function(.at = NULL) {
  lt <- as.POSIXlt(Sys.time())
  lt$hour * 3600 + lt$min * 60 + floor(lt$sec)
}

#' SAS `JULDATE(date)`
#'
#' Julian date (yyddd) of a SAS date. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS date value (days since 1 January 1960; negative values are dates before 1960). A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_juldate.R
#' @family datetime functions
#' @name sas_fn_juldate
NULL

#' @export
sas_fn_juldate <- function(x, .at = NULL) {
  p <- civil(x)
  # yyddd for years in the YEARCUTOFF window (1940-2039), else yyyyddd
  out <- ifelse(p$y >= 1940 & p$y < 2040, (p$y %% 100) * 1000 + p$yday, p$y * 1000 + p$yday)
  out[is.na(x)] <- NA_real_
  as.numeric(out)
}
#' SAS `JULDATE7(date)`
#'
#' Seven-digit Julian date (yyyyddd). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS date value (days since 1 January 1960; negative values are dates before 1960). A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_juldate7.R
#' @family datetime functions
#' @name sas_fn_juldate7
NULL

#' @export
sas_fn_juldate7 <- function(x, .at = NULL) {
  p <- civil(x)
  out <- p$y * 1000 + p$yday
  out[is.na(x)] <- NA_real_
  as.numeric(out)
}
#' SAS `DATEJUL(julian-date)`
#'
#' SAS date from a Julian date (yyddd or yyyyddd). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param j Julian date as a number yyddd or yyyyddd (year followed by the 3-digit day of the year); a 2-digit year is resolved with the YEARCUTOFF option. Missing gives missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_datejul.R
#' @family datetime functions
#' @name sas_fn_datejul
NULL

#' @export
sas_fn_datejul <- function(j, .at = NULL) {
  y <- floor(j / 1000)
  y <- ifelse(y < 100, ifelse(y < 40, 2000 + y, 1900 + y), y)
  from_ymd(y, 1, 1) + (j %% 1000) - 1
}

#' SAS `WEEK(<date <, descriptor>>)`
#'
#' Week number of the year. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Optional SAS date value; when omitted, today's date is used. Missing gives missing.
#' @param desc Optional descriptor (first letter used): 'U' (default) weeks start on Sunday, days before the first Sunday are week 0; 'V' ISO 8601 weeks starting on Monday, week 1 contains 4 January; 'W' weeks start on Monday, days before the first Monday are week 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_week.R
#' @family datetime functions
#' @name sas_fn_week
NULL

#' @export
sas_fn_week <- function(x, desc = "u", .at = NULL) {
  d <- tolower(substr(strip_both(desc), 1L, 1L))
  a <- recycle_n(x, d)
  v <- a[[1]]
  dd <- a[[2]]
  out <- rep(NA_real_, length(v))
  ok <- which(!is.na(v) & abs(v) <= 7e6)
  if (!length(ok)) {
    return(out)
  }
  v <- v[ok]
  # a missing descriptor gives a missing result (fn_policy)
  dd <- dd[ok]
  p <- civil(v)
  jan1 <- from_ymd(p$y, 1, 1)
  wd1 <- civil(jan1)$wday # 1 = Sunday
  # U: weeks starting on Sunday, W: on Monday (week 0 before the first one)
  first_sun <- jan1 + (8 - wd1) %% 7
  first_mon <- jan1 + (9 - wd1) %% 7
  wu <- ifelse(v < first_sun, 0, floor((v - first_sun) / 7) + 1)
  ww <- ifelse(v < first_mon, 0, floor((v - first_mon) / 7) + 1)
  # V: ISO 8601 week number
  wd <- (p$wday + 5) %% 7 + 1 # Monday = 1
  thu <- v - wd + 4
  y <- civil(thu)$y
  wv <- floor((thu - from_ymd(y, 1, 1)) / 7) + 1
  out[ok] <- ifelse(dd == "u", wu, ifelse(dd == "w", ww, wv))
  out
}

# Day-count bases of DATDIF and YRDIF (dates are truncated to integers).
# 30/360: a start on the last day of February or on the 31st counts as the
# 30th; an end on the 31st counts as the 30th when the start is the 30th or 31st.
day_count <- function(a, b, basis) {
  if (basis %in% c("ACT/ACT", "ACTUAL", "ACT/360", "ACT/365")) {
    return(b - a)
  }
  if (basis %in% c("30/360", "360")) {
    pa <- civil(a)
    pb <- civil(b)
    last_feb <- pa$m == 2 & pa$d == days_in_month(pa$y, rep_len(2, length(pa$y)))
    d1 <- ifelse(last_feb, 30, pmin(pa$d, 30))
    d2 <- ifelse(pb$d == 31 & d1 >= 30, 30, pb$d)
    return((pb$y - pa$y) * 360 + (pb$m - pa$m) * 30 + (d2 - d1))
  }
  NA_real_
}

#' SAS `DATDIF(sdate, edate, basis)`
#'
#' Days between two dates under a day-count basis. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param start Starting SAS date value (SAS sdate). Missing gives missing.
#' @param end Ending SAS date value (SAS edate); before `start` gives a negative result. Missing gives missing.
#' @param basis Day-count basis: 'ACT/ACT' (or 'ACTUAL') counts actual days; '30/360' (or '360') counts 30-day months, treating the 31st as the 30th. Default 'ACT/ACT'.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_datdif.R
#' @family datetime functions
#' @name sas_fn_datdif
NULL

#' @export
sas_fn_datdif <- function(start, end, basis = "ACT/ACT", .at = NULL) {
  a <- recycle_n(start, end, basis)
  out <- rep(NA_real_, length(a[[1]]))
  ok <- !is.na(a[[1]]) & !is.na(a[[2]])
  bs <- toupper(strip_both(a[[3]]))
  # one day count per distinct basis
  for (b in unique(bs[ok])) {
    i <- which(ok & bs %in% b)
    out[i] <- rep_len(day_count(floor(a[[1]][i]), floor(a[[2]][i]), b), length(i))
  }
  out
}

# day of the year in a 365-day calendar (29 February counts as 28 February)
doy365 <- function(p) {
  c(0, 31, 59, 90, 120, 151, 181, 212, 243, 273, 304, 334)[p$m] +
    pmin(p$d, ifelse(p$m == 2, 28, 31))
}

# Number of days before SAS day `x` that fall in 366-day years, counted from
# 1 January of year 1 of the proleptic calendar (only differences are used).
# Years divisible by 4000 are not leap years, as in from_ymd().
leap_days_before <- function(x) {
  y <- civil(x)$y
  t <- y - 1
  nleap <- floor(t / 4) - floor(t / 100) + floor(t / 400) - floor(t / 4000)
  leap <- (y %% 4 == 0 & y %% 100 != 0) | (y %% 400 == 0 & y %% 4000 != 0)
  366 * nleap + ifelse(leap, x - from_ymd(y, 1, 1), 0)
}

#' SAS `YRDIF(sdate, edate <, basis>)`
#'
#' Years between two dates under a day-count basis. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param start Starting SAS date value (SAS sdate). Missing gives missing.
#' @param end Ending SAS date value (SAS edate). Missing gives missing.
#' @param basis Optional basis: 'AGE' (default) gives the age in completed years plus a fraction; 'ACT/ACT' divides actual days in each calendar year by 365 or 366; '30/360' uses 30-day months and 360-day years; 'ACT/360' and 'ACT/365' divide actual days by 360 or 365.
#' @param .whole `FALSE` (default) gives the value. `TRUE` gives, for 'AGE', a stand-in with the sign and the whole years of the age (plus 0.5 when there is a fraction): `FLOOR()`, `INT()` and `CEIL()` of it equal those of the age. Translated code passes it for `FLOOR(YRDIF(start, end, 'AGE'))`, the age in completed years.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_yrdif.R
#' @family datetime functions
#' @name sas_fn_yrdif
NULL

#' @export
sas_fn_yrdif <- function(start, end, basis = "AGE", .whole = FALSE, .at = NULL) {
  a <- recycle_n(start, end, basis)
  out <- rep(NA_real_, length(a[[1]]))
  ok <- which(!is.na(a[[1]]) & !is.na(a[[2]]))
  if (!length(ok)) {
    return(out)
  }
  sa <- floor(a[[1]][ok])
  sb <- floor(a[[2]][ok])
  bs <- toupper(strip_both(a[[3]][ok]))
  res <- rep(NA_real_, length(ok))
  # the first row whose value is not supported stops the call: 1 a missing
  # basis, 2 AGE
  err <- integer(length(ok))
  err[is.na(bs)] <- 1L
  sgn <- ifelse(sb < sa, -1, 1)
  lo <- pmin(sa, sb)
  hi <- pmax(sa, sb)
  i <- which(bs %in% "AGE")
  if (length(i)) {
    # whole years plus the remaining days in a 365-day year; the last bits
    # of a fractional age are not exact, so only whole years are in the
    # supported domain
    pa <- civil(lo[i])
    pb <- civil(hi[i])
    da <- doy365(pa)
    db <- doy365(pb)
    yrs <- pb$y - pa$y - as.numeric(db < da)
    d <- (db - da) %% 365
    if (!isTRUE(.whole)) {
      err[i[d != 0]] <- 2L
      res[i] <- sgn[i] * (yrs + d / 365)
    } else {
      # inside FLOOR, INT or CEIL: a fraction d/365 (d > 0) is at least 1/365
      # away from an integer, far more than the error of its last bits, so
      # these give on the age what they give on a stand-in with the same sign
      # and whole part (n + 0.5 for a fraction), signed zeros included
      res[i] <- sgn[i] * (yrs + 0.5 * (d > 0))
    }
  }
  i <- which(bs %in% c("30/360", "360"))
  res[i] <- day_count(sa[i], sb[i], "30/360") / 360
  i <- which(bs %in% "ACT/360")
  res[i] <- (sb[i] - sa[i]) / 360
  i <- which(bs %in% "ACT/365")
  res[i] <- (sb[i] - sa[i]) / 365
  i <- which(bs %in% c("ACT/ACT", "ACTUAL"))
  if (length(i)) {
    # days in 366-day years / 366 + days in 365-day years / 365, in this
    # order of summation
    d366 <- leap_days_before(hi[i]) - leap_days_before(lo[i])
    d365 <- (hi[i] - lo[i]) - d366
    res[i] <- sgn[i] * (d365 / 365 + d366 / 366)
  }
  e <- which(err > 0L)
  if (length(e)) {
    switch(
      err[e[1L]],
      stop("missing value where TRUE/FALSE needed", call. = FALSE),
      abort_unsupported(
        "YRDIF with basis 'AGE' for dates that are not a whole number of years apart (the last bits of the fraction are not exact)"
      )
    )
  }
  out[ok] <- res
  out
}

# Intervals for INTCK / INTNX ----------------------------------------------------

# Parse an interval name: list(base, mult, shift, dt) where dt marks datetime
# (and time) intervals.
parse_interval <- function(x) {
  s <- tolower(strip_both(x))
  shift <- 1
  if (grepl(".", s, fixed = TRUE)) {
    shift <- as.numeric(sub("^.*\\.", "", s))
    s <- sub("\\..*$", "", s)
  }
  sp <- split_trailing_digits(s)
  base <- sp$base
  mult <- if (is.na(sp$width)) 1 else sp$width
  dt <- FALSE
  if (startsWith(base, "dt") && base != "dtday" || base == "dtday") {
    dt <- TRUE
    base <- substring(base, 3L)
  }
  if (base %in% c("hour", "minute", "second")) {
    dt <- TRUE
  }
  ok <- c(
    "day",
    "week",
    "weekday",
    "tenday",
    "semimonth",
    "month",
    "qtr",
    "semiyear",
    "year",
    "hour",
    "minute",
    "second"
  )
  if (!base %in% ok || is.na(mult) || mult < 1 || is.na(shift)) {
    return(NULL)
  }
  list(base = base, mult = mult, shift = shift, dt = dt)
}

# intervals supported only in their plain form, with the default INTCK method
# and the default INTNX alignment
interval_narrow <- c("weekday", "tenday", "semimonth")

interval_or_fail <- function(x, fname, .at) {
  iv <- parse_interval(x)
  nm <- sub("[0-9.]+$", "", tolower(strip_both(x)))
  if (
    is.null(iv) &&
      nm %in%
        c(
          "weekv",
          "yearv",
          "r445yr",
          "r454yr",
          "r544yr",
          "r445qtr",
          "r454qtr",
          "r544qtr",
          "r445mon",
          "r454mon",
          "r544mon",
          "week1",
          "dtweekv",
          "dtyearv"
        )
  ) {
    abort_unsupported(paste0(toupper(fname), " interval '", strip_both(x), "'"))
  }
  # WEEKDAYdaysW (weekend days, e.g. WEEKDAY17W) is a valid SAS interval: not
  # implemented, so never "invalid"
  if (is.null(iv) && grepl("^(dt)?weekday[0-9]*w([0-9.]*)$", tolower(strip_both(x)))) {
    abort_unsupported(paste0(toupper(fname), " interval '", strip_both(x), "' (weekend days)"))
  }
  if (is.null(iv)) {
    return(NULL)
  }
  # WEEKDAY / TENDAY / SEMIMONTH: only the plain date interval is supported;
  # multipliers, shift indexes and the DT forms fail loud
  if (iv$base %in% interval_narrow && (iv$mult != 1 || iv$shift != 1 || iv$dt)) {
    abort_unsupported(paste0(
      toupper(fname),
      " interval '",
      strip_both(x),
      "' (multiplier, shift index or DT form)"
    ))
  }
  # the shift index of YEAR/SEMIYEAR/QTR is in months and of WEEKn (n > 1) in weeks
  if (
    iv$shift != 1 &&
      (iv$base %in% c("year", "semiyear", "qtr") || (iv$base == "week" && iv$mult > 1))
  ) {
    abort_unsupported(paste0(toupper(fname), " interval '", strip_both(x), "' (shift index)"))
  }
  if (iv$base == "week") {
    # WEEK.d: weeks start on weekday d (1 = Sunday); the shift is in days
    iv$wshift <- iv$shift - 1
    iv$shift <- 1
  }
  iv
}

# SAS date values run from 1 January 1582 to 31 December 20000.
date_in_range <- function(v, iv) {
  lo <- -138061
  hi <- 6589335
  ok <- if (iv$dt) v >= lo * 86400 & v < (hi + 1) * 86400 else v >= lo & v <= hi
  isTRUE(ok)
}

# Index of the interval containing value v (calendar-based, before the multiplier).
interval_index <- function(v, iv) {
  if (iv$base %in% c("hour", "minute", "second")) {
    sec <- switch(iv$base, hour = 3600, minute = 60, second = 1)
    return(floor(v / sec))
  }
  d <- if (iv$dt) floor(v / 86400) else floor(v)
  switch(
    iv$base,
    day = d,
    week = floor((d + 5 - (iv$wshift %||% 0)) / 7), # weeks start on Sunday; 1960-01-01 was a Friday
    month = {
      p <- civil_ymd(d)
      (p$y - 1960) * 12 + p$m - 1
    },
    qtr = {
      p <- civil_ymd(d)
      (p$y - 1960) * 4 + (p$m - 1) %/% 3
    },
    semiyear = {
      p <- civil_ymd(d)
      (p$y - 1960) * 2 + (p$m - 1) %/% 6
    },
    semimonth = {
      # two blocks per month: days 1-15 and 16-end
      p <- civil_ymd(d)
      (p$y - 1960) * 24 + (p$m - 1) * 2 + (p$d > 15)
    },
    tenday = {
      # three blocks per month: days 1-10, 11-20, 21-end
      p <- civil_ymd(d)
      (p$y - 1960) * 36 + (p$m - 1) * 3 + pmin(p$d - 1, 20) %/% 10
    },
    year = civil_ymd(d)$y - 1960
  )
}

# First value (date or datetime) of interval index k.
interval_start <- function(k, iv) {
  if (iv$base %in% c("hour", "minute", "second")) {
    return(k * switch(iv$base, hour = 3600, minute = 60, second = 1))
  }
  d <- switch(
    iv$base,
    day = k,
    week = k * 7 - 5 + (iv$wshift %||% 0),
    month = from_ymd(1960 + k %/% 12, k %% 12 + 1, 1),
    qtr = from_ymd(1960 + k %/% 4, (k %% 4) * 3 + 1, 1),
    semiyear = from_ymd(1960 + k %/% 2, (k %% 2) * 6 + 1, 1),
    semimonth = from_ymd(1960 + k %/% 24, (k %% 24) %/% 2 + 1, ifelse(k %% 2 == 0, 1, 16)),
    tenday = from_ymd(1960 + k %/% 36, (k %% 36) %/% 3 + 1, ((k %% 3) * 10) + 1),
    year = from_ymd(1960 + k, 1, 1)
  )
  if (iv$dt) d * 86400 else d
}

# Multiplier / shift: group base intervals into blocks of `mult` starting at `shift`.
block_index <- function(k, iv) floor((k - (iv$shift - 1)) / iv$mult)
block_first <- function(b, iv) b * iv$mult + (iv$shift - 1)

# WEEKDAY is a shift interval: it has no calendar blocks, it counts weekdays.
# Day 0 (1960-01-01) was a Friday, so (d + 5) %% 7 is 0 = Sunday ... 6 = Saturday.
date_dow <- function(d) (d + 5) %% 7

weekdays_inclusive <- function(from, to) {
  n <- to - from + 1
  cnt <- (n %/% 7) * 5
  rem <- n %% 7
  for (j in 1:6) {
    wd <- date_dow(from + j - 1L)
    cnt <- cnt + (j <= rem & wd >= 1 & wd <= 5)
  }
  cnt
}

# Number of weekdays in (a, b], negative when b < a (vectors).
weekday_intck <- function(a, b) {
  ifelse(a == b, 0, ifelse(a < b, weekdays_inclusive(a + 1, b), -weekdays_inclusive(b + 1, a)))
}

# Move `n` weekdays from date d (vectors).  A weekend d steps to the next
# (n > 0) or previous (n < 0) weekday on the first step; n = 0 keeps a
# weekday (on a weekend: not supported, NA here, see weekday_zero_weekend()).
weekday_shift <- function(d, n) {
  wd <- date_dow(d) # 0 Sun ... 6 Sat
  up_first <- d + ifelse(wd == 5L, 3, ifelse(wd == 6L, 2, 1))
  r <- n - 1
  up <- ifelse(r == 0, up_first, up_first + r + 2 * ((r + date_dow(up_first) - 1) %/% 5))
  down_first <- d - ifelse(wd == 1L, 3, ifelse(wd == 0L, 2, 1))
  r2 <- -n - 1
  down <- ifelse(
    r2 == 0,
    down_first,
    down_first - (r2 + 2 * ((r2 + (5 - date_dow(down_first))) %/% 5))
  )
  ifelse(n > 0, up, ifelse(n == 0, ifelse(wd >= 1L & wd <= 5L, d, NA_real_), down))
}

weekday_zero_weekend <- function(d, n) {
  wd <- date_dow(d)
  n == 0 & !(wd >= 1L & wd <= 5L)
}

# SAS date values run from 1 January 1582 to 31 December 20000 (vectors; NA
# for a missing value).
date_in_range_vec <- function(v, iv) {
  lo <- -138061
  hi <- 6589335
  if (iv$dt) v >= lo * 86400 & v < (hi + 1) * 86400 else v >= lo & v <= hi
}

# INTNX of a calendar interval (not WEEKDAY) for vectors of start values,
# whole increments and alignments ("b", "m", "e", "s"): the block arithmetic.
# list(value, first) with `first` the first value of the target block.
intnx_core <- function(iv, s, k, al) {
  blk <- block_index(interval_index(s, iv), iv) + k
  first <- interval_start(block_first(blk, iv), iv)
  last <- interval_start(block_first(blk + 1, iv), iv) - 1
  out <- first
  e <- al == "e"
  out[e] <- last[e]
  m <- al == "m"
  out[m] <- floor((first[m] + last[m]) / 2)
  sm <- al == "s"
  if (any(sm)) {
    out[sm] <- intnx_same_vec(s[sm], first[sm], iv)
  }
  list(value = out, first = first)
}

# Alignment S: the same position in the target interval.
intnx_same_vec <- function(s, first, iv) {
  if (iv$base %in% c("day", "hour", "minute", "second")) {
    return(first + (s - interval_start(interval_index(s, iv), iv)))
  }
  if (iv$base == "week") {
    st <- interval_start(interval_index(s, iv), iv)
    return(
      first +
        (floor(if (iv$dt) s / 86400 else s) - floor(if (iv$dt) st / 86400 else st)) *
          (if (iv$dt) 86400 else 1)
    )
  }
  d0 <- if (iv$dt) floor(s / 86400) else floor(s)
  p0 <- civil(d0)
  f0 <- if (iv$dt) floor(first / 86400) else first
  pf <- civil(f0)
  startblk <- interval_start(block_first(block_index(interval_index(s, iv), iv), iv), iv)
  ps <- civil(if (iv$dt) floor(startblk / 86400) else startblk)
  mon_off <- (p0$y - ps$y) * 12 + (p0$m - ps$m)
  ty <- pf$y + (pf$m - 1 + mon_off) %/% 12
  tm <- (pf$m - 1 + mon_off) %% 12 + 1
  dim <- days_in_month(ty, tm)
  out <- from_ymd(ty, tm, pmin(p0$d, dim))
  if (iv$dt) out * 86400 + (s - floor(s / 86400) * 86400) else out
}

# The interval of every row, read once per distinct interval name: list(iv,
# cond) per row group, with `cond` the condition interval_or_fail() signals
# (not supported, or an R error), to be signalled at the first row that reads
# it.  `g`: the group of each row.
interval_groups <- function(ivt, fname, .at) {
  u <- unique(ivt)
  ivs <- lapply(u, function(x) {
    tryCatch(list(iv = interval_or_fail(x, fname, .at), cond = NULL), error = function(e) {
      list(iv = NULL, cond = e)
    })
  })
  list(ivs = ivs, g = match(ivt, u))
}

# The condition abort_unsupported(msg) signals, to be signalled later.
# The condition of abort_unsupported(msg), built without signalling it (no
# backtrace: cheap enough to build for every call).
unsupported_cond <- function(msg) {
  rlang::error_cnd(
    class = c("sasonr_unsupported", "sasonr_error"),
    message = paste("Unsupported:", msg),
    sas_line = NULL
  )
}

# Write the NOTEs of the invalid rows and stop at the first row that fails
# loud, in row order (the order of the row-wise code): `note`: per row NA (no
# NOTE) or the argument number of a numbered NOTE (0 for "Invalid argument");
# `cond`: per row NULL, the condition, or a function that writes the NOTEs of
# the row and stops; `args(i)`: the arguments of the rows i (one vector per
# argument).
# A value that is not finite (from R code) is shown as a missing value.
interval_events <- function(fname, note, cond, args, .at) {
  stops <- which(lengths(cond) > 0L)
  first_stop <- if (length(stops)) stops[1L] else length(note) + 1L
  rows <- which(!is.na(note) & seq_along(note) < first_stop)
  if (length(rows)) {
    a <- lapply(args(rows), function(v) {
      if (is.double(v)) {
        bad <- which(!is.na(v) & !is.finite(v))
        v[bad] <- NA_real_
      }
      v
    })
    note_invalid_rows(fname, note[rows], .at, a)
  }
  if (length(stops)) {
    cnd <- cond[[first_stop]]
    if (is.function(cnd)) cnd() else stop(cnd)
  }
  invisible()
}

#' SAS `INTCK(interval, start, end <, method>)`
#'
#' Number of interval boundaries between two dates. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param interval Character interval name such as 'DAY', 'WEEK', 'MONTH', 'QTR', 'YEAR', 'DTDAY', 'HOUR'; may include a multiplier and shift index (e.g. 'MONTH2.2').
#' @param from Starting date, time or datetime value (must match the interval type).
#' @param to Ending date, time or datetime value.
#' @param method Optional counting method: 'DISCRETE' (default, 'D') counts interval boundaries crossed; 'CONTINUOUS' ('C') counts complete intervals measured from `from`.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_intck.R
#' @family datetime functions
#' @name sas_fn_intck
NULL

#' @export
sas_fn_intck <- function(interval, from, to, method = "d", .at = NULL) {
  if (missing(method)) {
    out <- intck_fast(interval, from, to)
    if (!is.null(out)) {
      return(out)
    }
    return(intck_general(interval, from, to, .at = .at))
  }
  intck_general(interval, from, to, method, .at)
}

# INTCK for any interval, method and row (the fast path is intck_fast()).
intck_general <- function(interval, from, to, method = "d", .at = NULL) {
  has_m <- !missing(method)
  r <- recycle_n(interval, from, to, method)
  ivt <- r[[1]]
  a <- r[[2]]
  b <- r[[3]]
  m <- r[[4]]
  n <- length(ivt)
  out <- rep(NA_real_, n)
  if (n == 0L) {
    return(out)
  }
  note <- rep(NA_integer_, n)
  cond <- vector("list", n)
  gr <- interval_groups(ivt, "intck", .at)
  # the text of each distinct method, read once
  mu <- unique(m)
  mm <- tolower(strip_both(mu))[match(m, mu)]
  ok_raw <- nzchar(mm) & (startsWith("continuous", mm) | startsWith("discrete", mm))
  ok_m <- ok_raw %in% TRUE
  cont <- !is.na(mm) & nzchar(mm) & substr(mm, 1L, 1L) == "c"
  for (j in seq_along(gr$ivs)) {
    rows <- which(gr$g == j)
    gi <- gr$ivs[[j]]
    if (!is.null(gi$cond)) {
      cond[rows] <- list(gi$cond)
      next
    }
    iv <- gi$iv
    if (is.null(iv)) {
      note[rows] <- 0L
      next
    }
    ra <- is.na(a[rows]) | (date_in_range_vec(a[rows], iv) %in% TRUE)
    rb <- is.na(b[rows]) | (date_in_range_vec(b[rows], iv) %in% TRUE)
    # a missing method (from R code) with dates in range: the row-wise code
    # stopped on the missing condition
    na_m <- is.na(ok_raw[rows]) & ra & rb
    cond[rows[na_m]] <- list(simpleError("missing value where TRUE/FALSE needed"))
    bad <- !ok_m[rows] | !ra | !rb
    bad[na_m] <- FALSE
    note[rows[bad]] <- 0L
    rows <- rows[!bad & !na_m]
    if (iv$base %in% interval_narrow && has_m && length(rows)) {
      cond[rows] <- list(unsupported_cond(paste0(
        "INTCK with the ",
        toupper(iv$base),
        " interval and an explicit method (only the default is supported)"
      )))
      next
    }
    rows <- rows[!is.na(a[rows]) & !is.na(b[rows])]
    if (!length(rows)) {
      next
    }
    if (iv$base == "weekday") {
      out[rows] <- weekday_intck(a[rows], b[rows])
      next
    }
    cr <- rows[cont[rows]]
    dr <- rows[!cont[rows]]
    if (length(dr)) {
      out[dr] <- block_index(interval_index(b[dr], iv), iv) -
        block_index(interval_index(a[dr], iv), iv)
    }
    if (length(cr)) {
      res <- intck_continuous(iv, a[cr], b[cr])
      out[cr] <- res$n
      # a step outside the date range: INTNX's NOTE, then the row-wise code
      # stopped on the missing value
      for (q in which(!is.na(res$fail))) {
        i <- cr[q]
        cond[[i]] <- local({
          args <- list(ivt[i], a[i], res$fail[q], "s")
          function() {
            note_invalid_arg("intnx", NULL, NULL, args)
            stop("missing value where TRUE/FALSE needed", call. = FALSE)
          }
        })
      }
    }
  }
  interval_events(
    "intck",
    note,
    cond,
    function(i) c(list(ivt[i], a[i], b[i]), if (has_m) list(m[i])),
    .at
  )
  out
}

# The continuous method: whole intervals from a's position, rounded toward
# minus infinity, i.e. the largest n with INTNX(interval, a, n, 'S') <= b.
# DAY, WEEK, HOUR, MINUTE, SECOND: by division; other intervals: from the
# number of interval boundaries crossed, adjusted until INTNX brackets b.
intck_continuous <- function(iv, a, b) {
  if (iv$base %in% c("day", "hour", "minute", "second", "week")) {
    unit <- switch(
      iv$base,
      day = if (iv$dt) 86400 else 1,
      week = if (iv$dt) 7 * 86400 else 7,
      hour = 3600,
      minute = 60,
      second = 1
    )
    return(list(n = trunc((b - a) / (unit * iv$mult)), fail = rep(NA_real_, length(a))))
  }
  same <- function(k) intnx_core(iv, a, k, rep("s", length(a)))$value
  n <- block_index(interval_index(b, iv), iv) - block_index(interval_index(a, iv), iv)
  repeat {
    hi <- which(same(n) > b)
    if (!length(hi)) {
      break
    }
    n[hi] <- n[hi] - 1
  }
  repeat {
    lo <- which(same(n + 1) <= b)
    if (!length(lo)) {
      break
    }
    n[lo] <- n[lo] + 1
  }
  # the row-wise code stepped through INTNX(interval, a, j, 'S') for j = 1 ..
  # n + 1 (b >= a) or -1 .. n (b < a); a step whose target block starts
  # outside the SAS date range wrote INTNX's NOTE and stopped there
  blk_a <- block_index(interval_index(a, iv), iv)
  first_of <- function(j) interval_start(block_first(blk_a + j, iv), iv)
  fail <- rep(NA_real_, length(a))
  up <- which(b >= a & !(date_in_range_vec(first_of(n + 1), iv) %in% TRUE))
  fail[up] <- n[up] + 1
  dn <- which(b < a & !(date_in_range_vec(first_of(n), iv) %in% TRUE))
  if (length(dn)) {
    # the largest j <= -1 whose block starts before the range
    lo_v <- if (iv$dt) -138061 * 86400 else -138061
    blk_lo <- block_index(interval_index(lo_v, iv), iv)
    before <- blk_lo - (interval_start(block_first(blk_lo, iv), iv) >= lo_v)
    fail[dn] <- pmin(-1, before - blk_a[dn])
  }
  list(n = n, fail = fail)
}

#' SAS `INTNX(interval, start, increment <, alignment>)`
#'
#' Date advanced by a number of intervals. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param interval Character interval name such as 'DAY', 'WEEK', 'MONTH', 'QTR', 'YEAR', 'DTDAY', 'HOUR'; may include a multiplier and shift index (e.g. 'MONTH2.2').
#' @param start Starting date, time or datetime value (must match the interval type).
#' @param n Integer number of intervals to move; negative moves backwards, 0 stays in the interval of `start`. Non-integers are truncated.
#' @param align Optional alignment of the result within the interval: 'BEGINNING' ('B', default), 'MIDDLE' ('M'), 'END' ('E') or 'SAME' ('S', same position as `start`).
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_intnx.R
#' @family datetime functions
#' @name sas_fn_intnx
NULL

#' @export
sas_fn_intnx <- function(interval, start, n, align = "b", .at = NULL) {
  out <- intnx_fast(interval, start, n, align)
  if (!is.null(out)) {
    return(out)
  }
  if (missing(align)) {
    return(intnx_general(interval, start, n, .at = .at))
  }
  intnx_general(interval, start, n, align, .at)
}

# INTNX for any interval, alignment and row (the fast path is intnx_fast()).
intnx_general <- function(interval, start, n, align = "b", .at = NULL) {
  has_al <- !missing(align)
  r <- recycle_n(interval, start, n, align)
  ivt <- r[[1]]
  s <- r[[2]]
  k <- r[[3]]
  al_in <- r[[4]]
  len <- length(ivt)
  out <- rep(NA_real_, len)
  if (len == 0L) {
    return(out)
  }
  note <- rep(NA_integer_, len)
  cond <- vector("list", len)
  gr <- interval_groups(ivt, "intnx", .at)
  # the text of each distinct alignment, read once
  au <- unique(al_in)
  al_txt <- tolower(strip_both(au))[match(al_in, au)]
  al <- unname(c(
    b = "b",
    beginning = "b",
    m = "m",
    middle = "m",
    e = "e",
    end = "e",
    s = "s",
    same = "s",
    sameday = "s"
  )[al_txt])
  for (j in seq_along(gr$ivs)) {
    rows <- which(gr$g == j)
    gi <- gr$ivs[[j]]
    if (!is.null(gi$cond)) {
      cond[rows] <- list(gi$cond)
      next
    }
    iv <- gi$iv
    if (is.null(iv)) {
      note[rows] <- 1L
      next
    }
    # an explicit 'B' is the default
    if (iv$base %in% interval_narrow && has_al) {
      ab <- rows[!al_txt[rows] %in% c("b", "beginning")]
      if (length(ab)) {
        cond[ab] <- list(unsupported_cond(paste0(
          "INTNX with the ",
          toupper(iv$base),
          " interval and an alignment other than the default (not supported)"
        )))
      }
      rows <- setdiff(rows, ab)
    }
    bad_al <- rows[is.na(al[rows])]
    note[bad_al] <- 4L
    rows <- setdiff(rows, bad_al)
    rows <- rows[!is.na(s[rows]) & !is.na(k[rows])]
    # a non-integer increment is rounded toward minus infinity
    kf <- floor(k[rows])
    inr <- date_in_range_vec(s[rows], iv)
    note[rows[!inr]] <- 0L
    kf <- kf[inr]
    rows <- rows[inr]
    if (!length(rows)) {
      next
    }
    if (iv$base == "weekday") {
      z <- weekday_zero_weekend(s[rows], kf)
      if (any(z)) {
        cond[rows[z]] <- list(unsupported_cond(
          "INTNX with the WEEKDAY interval and an increment of 0 on a weekend (not supported)"
        ))
      }
      out[rows[!z]] <- weekday_shift(s[rows[!z]], kf[!z])
      next
    }
    # increments beyond 1E7, or a target block outside the SAS date range
    far <- abs(kf) > 1e7
    note[rows[far]] <- 0L
    rows <- rows[!far]
    kf <- kf[!far]
    if (!length(rows)) {
      next
    }
    v <- intnx_core(iv, s[rows], kf, al[rows])
    inr <- date_in_range_vec(v$first, iv) %in% TRUE
    note[rows[!inr]] <- 0L
    out[rows[inr]] <- v$value[inr]
  }
  interval_events(
    "intnx",
    note,
    cond,
    function(i) c(list(ivt[i], s[i], k[i]), if (has_al) list(al_in[i])),
    .at
  )
  out
}

# Fast paths of INTNX and INTCK ------------------------------------------------

# The DAY interval (no multiplier or shift) and the MONTH, QTR and YEAR
# intervals (multipliers; MONTH shifts up to the multiplier) of date values
# from 1 January 1582 to 31 December 3999: the block arithmetic of the general
# code (block_index(), block_first()) with the IDate calendar of data.table
# and a table of the first days of the months (fast_month_tab()).
# They return NULL whenever a row needs more (a value or target outside those
# years, a NOTE, another interval or alignment, recycling); the caller then
# runs the general code on all rows.

# First day of 1582 and of 4000 (SAS days).
fast_day_lo <- -138061
fast_day_hi <- 745095

# The interval text when a fast path covers it (parse_interval() fields, `u`:
# months per base interval, 0 for DAY), else NULL.
fast_interval <- function(interval) {
  if (!is.character(interval) || length(interval) != 1L || is.na(interval)) {
    return(NULL)
  }
  iv <- parse_interval(interval)
  if (is.null(iv) || iv$dt) {
    return(NULL)
  }
  if (iv$base == "day") {
    if (iv$mult != 1 || iv$shift != 1) {
      return(NULL)
    }
    iv$u <- 0
    return(iv)
  }
  if (!iv$base %in% c("month", "qtr", "year")) {
    return(NULL)
  }
  if (
    iv$shift != 1 &&
      (iv$base != "month" || iv$shift != floor(iv$shift) || iv$shift < 1 || iv$shift > iv$mult)
  ) {
    return(NULL)
  }
  iv$u <- switch(iv$base, month = 1, qtr = 3, year = 12)
  iv
}

# Calendar fields of SAS days in 1582-3999 (integers).
fast_ymd <- function(day) {
  p <- structure(as.integer(floor(day) - 3653), class = c("IDate", "Date"))
  list(y = data.table::year(p), m = data.table::month(p), d = data.table::mday(p))
}

# The first day (SAS day) of each month from January 1582 to January 4000;
# element mi + 4537 for month index mi (months since January 1960).  Made
# once, at the first use.
fast_month_tab <- local({
  tab <- NULL
  function() {
    if (is.null(tab)) {
      tab <<- as.numeric(seq(as.Date("1582-01-01"), as.Date("4000-01-01"), by = "month")) + 3653
    }
    tab
  }
})

# The interval index (interval_index()) of values in range: NULL when a value
# is outside 1582-3999 (DAY: outside the SAS date range).
fast_index <- function(v, iv) {
  if (iv$u == 0) {
    if (!all(v >= -138061 & v <= 6589335)) {
      return(NULL)
    }
    return(floor(v))
  }
  if (!all(v >= fast_day_lo & v < fast_day_hi)) {
    return(NULL)
  }
  p <- fast_ymd(v)
  mi <- (p$y - 1960) * 12 + p$m - 1
  switch(iv$base, month = mi, qtr = (p$y - 1960) * 4 + (p$m - 1) %/% 3, year = p$y - 1960)
}

# Month index (months since January 1960) of base interval index k.
fast_month_index <- function(k, iv) k * iv$u

# First day of month index mi, or NULL when a month is outside 1582-3999.
fast_month_start <- function(mi) {
  y <- 1960 + mi %/% 12
  if (!all(y >= 1582 & y <= 3999)) {
    return(NULL)
  }
  fast_month_tab()[mi + 4537]
}

intnx_align_codes <- c(
  b = "b",
  beginning = "b",
  m = "m",
  middle = "m",
  e = "e",
  end = "e",
  s = "s",
  same = "s",
  sameday = "s"
)

intnx_fast <- function(interval, start, n, align) {
  len <- length(start)
  if (
    !is.double(start) ||
      !is.double(n) ||
      len == 0L ||
      (length(n) != len && length(n) != 1L) ||
      !is.character(align) ||
      length(align) != 1L ||
      is.na(align)
  ) {
    return(NULL)
  }
  al <- intnx_align_codes[tolower(strip_both(align))]
  if (is.na(al)) {
    return(NULL)
  }
  iv <- fast_interval(interval)
  if (is.null(iv)) {
    return(NULL)
  }
  k <- floor(n)
  if (length(k) != len) {
    k <- rep_len(k, len)
  }
  live <- !is.na(start) & !is.na(k)
  out <- rep(NA_real_, len)
  i <- if (all(live)) NULL else which(live)
  s <- if (is.null(i)) start else start[i]
  if (!length(s)) {
    return(out)
  }
  if (!is.null(i)) {
    k <- k[i]
  }
  idx <- fast_index(s, iv)
  if (is.null(idx)) {
    return(NULL)
  }
  blk <- block_index(idx, iv) + k
  if (iv$u == 0) {
    first <- block_first(blk, iv)
    if (!all(first >= -138061 & first <= 6589335)) {
      return(NULL)
    }
    last <- block_first(blk + 1, iv) - 1
    val <- switch(
      al,
      b = first,
      e = last,
      m = floor((first + last) / 2),
      s = first + (s - floor(s))
    )
  } else {
    first <- fast_month_start(fast_month_index(block_first(blk, iv), iv))
    nxt <- if (is.null(first)) {
      NULL
    } else {
      fast_month_start(fast_month_index(block_first(blk + 1, iv), iv))
    }
    if (is.null(nxt)) {
      return(NULL)
    }
    last <- nxt - 1
    val <- switch(
      al,
      b = first,
      e = last,
      m = floor((first + last) / 2),
      s = {
        # the same month and day in the target block (the last day of a
        # shorter month)
        p0 <- fast_ymd(s)
        mon_off <- (p0$y - 1960) *
          12 +
          p0$m -
          1 -
          fast_month_index(block_first(block_index(idx, iv), iv), iv)
        mt <- fast_month_index(block_first(blk, iv), iv) + mon_off
        tab <- fast_month_tab()
        st <- tab[mt + 4537]
        st + pmin(p0$d, tab[mt + 4538] - st) - 1
      }
    )
  }
  if (is.null(i)) {
    return(val)
  }
  out[i] <- val
  out
}

intck_fast <- function(interval, from, to) {
  len <- length(from)
  if (!is.double(from) || !is.double(to) || len == 0L || length(to) != len) {
    return(NULL)
  }
  iv <- fast_interval(interval)
  if (is.null(iv)) {
    return(NULL)
  }
  live <- !is.na(from) & !is.na(to)
  out <- rep(NA_real_, len)
  i <- if (all(live)) NULL else which(live)
  a <- if (is.null(i)) from else from[i]
  if (!length(a)) {
    return(out)
  }
  b <- if (is.null(i)) to else to[i]
  ia <- fast_index(a, iv)
  ib <- if (is.null(ia)) NULL else fast_index(b, iv)
  if (is.null(ib)) {
    return(NULL)
  }
  val <- block_index(ib, iv) - block_index(ia, iv)
  if (is.null(i)) {
    return(val)
  }
  out[i] <- val
  out
}

#' SAS `MDY(month, day, year)`
#'
#' SAS date from month, day and year. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param m Month, an integer from 1 to 12.
#' @param d Day of the month, an integer valid for the month and year.
#' @param y Year with 2 or 4 digits; a 2-digit year is resolved with the YEARCUTOFF option. An invalid combination or a missing argument gives missing (with a note for invalid dates).
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_mdy.R
#' @family datetime functions
#' @name sas_fn_mdy
NULL

#' @export
sas_fn_mdy <- function(m, d, y, .at = NULL) {
  out <- mdy_fast(m, d, y)
  if (is.null(out)) mdy_general(m, d, y) else out
}
#' SAS `YEAR(date)`
#'
#' Year. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS date value (days since 1 January 1960; negative values are dates before 1960). A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_year.R
#' @family datetime functions
#' @name sas_fn_year
NULL

#' @export
sas_fn_year <- function(x, .at = NULL) date_part(x, "year")
#' SAS `MONTH(date)`
#'
#' Month. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS date value (days since 1 January 1960; negative values are dates before 1960). A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_month.R
#' @family datetime functions
#' @name sas_fn_month
NULL

#' @export
sas_fn_month <- function(x, .at = NULL) date_part(x, "month")
#' SAS `DAY(date)`
#'
#' Day of the month. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS date value (days since 1 January 1960; negative values are dates before 1960). A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_day.R
#' @family datetime functions
#' @name sas_fn_day
NULL

#' @export
sas_fn_day <- function(x, .at = NULL) date_part(x, "day")
#' SAS `WEEKDAY(date)`
#'
#' Day of the week (1 = Sunday). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS date value (days since 1 January 1960; negative values are dates before 1960). A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_weekday.R
#' @family datetime functions
#' @name sas_fn_weekday
NULL

#' @export
sas_fn_weekday <- function(x, .at = NULL) date_part(x, "wday")
#' SAS `QTR(date)`
#'
#' Quarter of the year. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS date value (days since 1 January 1960; negative values are dates before 1960). A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_qtr.R
#' @family datetime functions
#' @name sas_fn_qtr
NULL

#' @export
sas_fn_qtr <- function(x, .at = NULL) floor((date_part(x, "month") - 1) / 3) + 1
#' SAS `TODAY()`
#'
#' Current date. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_today.R
#' @family datetime functions
#' @name sas_fn_today
NULL

#' @export
sas_fn_today <- function(.at = NULL) as.numeric(Sys.Date() - sas_epoch)
#' SAS `DATE()`
#'
#' Current date. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_date.R
#' @family datetime functions
#' @name sas_fn_date
NULL

#' @export
sas_fn_date <- function(.at = NULL) sas_fn_today()
#' SAS `DATEPART(datetime)`
#'
#' Date part of a datetime value. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS datetime value (seconds since midnight, 1 January 1960). A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_datepart.R
#' @family datetime functions
#' @name sas_fn_datepart
NULL

#' @export
sas_fn_datepart <- function(x, .at = NULL) floor(x / 86400) + 0 # DATEPART(-0) is 0
#' SAS `TIMEPART(datetime)`
#'
#' Time part of a datetime value. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS datetime value (seconds since midnight, 1 January 1960). A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_timepart.R
#' @family datetime functions
#' @name sas_fn_timepart
NULL

#' @export
sas_fn_timepart <- function(x, .at = NULL) x - floor(x / 86400) * 86400
#' SAS `HOUR(time | datetime)`
#'
#' Hour. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS time value (seconds since midnight) or datetime value (seconds since 1 January 1960); only the time of day is used. A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_hour.R
#' @family datetime functions
#' @name sas_fn_hour
NULL

#' @export
sas_fn_hour <- function(x, .at = NULL) floor((x %% 86400) / 3600)
#' SAS `MINUTE(time | datetime)`
#'
#' Minute. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS time value (seconds since midnight) or datetime value (seconds since 1 January 1960); only the time of day is used. A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_minute.R
#' @family datetime functions
#' @name sas_fn_minute
NULL

#' @export
sas_fn_minute <- function(x, .at = NULL) ifelse(!is.na(x) & x == 0, x, floor((x %% 3600) / 60)) # MINUTE(-0) is -0
#' SAS `SECOND(time | datetime)`
#'
#' Second. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS time value (seconds since midnight) or datetime value (seconds since 1 January 1960); only the time of day is used. A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_second.R
#' @family datetime functions
#' @name sas_fn_second
NULL

#' @export
sas_fn_second <- function(x, .at = NULL) ifelse(!is.na(x) & x == 0, x, x %% 60) # SECOND(-0) is -0
#' SAS `HMS(hour, minute, second)`
#'
#' Time value from hour, minute and second. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param h Numeric hours. Missing gives missing.
#' @param m Numeric minutes; values above 59 carry over. Missing gives missing.
#' @param s Numeric seconds, fractions allowed. Missing gives missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: sasonr dates count days and sasonr datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example examples/sas_fn_hms.R
#' @family datetime functions
#' @name sas_fn_hms
NULL

#' @export
sas_fn_hms <- function(h, m, s, .at = NULL) h * 3600 + m * 60 + s
