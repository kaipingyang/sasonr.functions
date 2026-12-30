month_full <- c(
  "January",
  "February",
  "March",
  "April",
  "May",
  "June",
  "July",
  "August",
  "September",
  "October",
  "November",
  "December"
)
day_full <- c("Sunday", "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday")
# Year, month and day only (the fields of civil() that need the calendar).
civil_ymd <- function(day) greg_civil(sas_day_to_greg(floor(as.numeric(day))))
civil <- function(day) {
  day <- floor(as.numeric(day))
  p <- civil_ymd(day)
  # weekday: 1 = Sunday (1960-01-01, day 0, was a Friday)
  p$wday <- (day + 5) %% 7 + 1
  p$yday <- day - from_ymd(p$y, 1, 1) + 1
  p
}
# Date writers -----------------------------------------------------------------

# formatC(x, width = w, flag = "0") (four significant digits: 12345 is
# "1.234e+04"): sprintf() for the whole numbers below 1E4 in magnitude, where
# the two agree, formatC() for the others
zero_pad <- function(x, w) {
  if (is.integer(x)) {
    return(formatC(x, width = w, flag = "0"))
  }
  out <- sprintf(paste0("%0", w, ".0f"), x)
  odd <- which(is.na(x) | !(abs(x) < 1e4) | x != trunc(x))
  if (length(odd)) {
    out[odd] <- formatC(x[odd], width = w, flag = "0")
  }
  out
}
two <- function(x) zero_pad(x, 2L)
four <- function(x) zero_pad(x, 4L)

# Bases written by the time writer (fmt_time_v()); bases whose value counts
# seconds (datetime) rather than days; bases that fail loud beyond 9999.
time_fmt_bases <- c("time", "tod", "hhmm", "hour", "mmss", "e8601tm", "is8601tm", "timeampm")
dt_fmt_bases <- c("datetime", "e8601dt", "is8601dt", "e8601dn", "dtdate", "dtmonyy", "dtyear")
y9999_fmt_bases <- c(
  "date",
  "yymmdd",
  "mmddyy",
  "ddmmyy",
  "datetime",
  "e8601da",
  "is8601da",
  "b8601da",
  "e8601dt",
  "is8601dt",
  "e8601dn"
)

# Date, datetime and time formats of values that are not missing, all at
# once: list(text, err).
fmt_date_v <- function(v, base, w, sep = NULL, d = NA_integer_) {
  if (base %in% time_fmt_bases) {
    return(fmt_time_v(v, base, w, d))
  }
  n <- length(v)
  text <- rep(NA_character_, n)
  err <- rep(NA_character_, n)
  # datetime values are rounded to the decimals shown (86399.5 is 02JAN60:00:00:00 with DATETIME16.)
  if (base %in% c("datetime", "e8601dt", "is8601dt")) {
    nd <- if (is.na(d)) 0L else d
    r <- round_half_away_v(v, nd)
    # a negative value half way between two shown values goes up
    # (-0.5 is 01JAN60:00:00:00)
    m <- 10^nd
    nh <- which(!is.na(v) & v < 0 & abs(v) * m - floor(abs(v) * m) == 0.5)
    r$r[nh] <- -floor(abs(v[nh]) * m) / m
    # a fraction just below a half at the decimals shown (86399.95 with one
    # decimal): not supported
    amb <- which(near_half_below(v, nd) & is.na(r$err))
    r$err[amb] <- sprintf("format %s of a value just below a half (not supported)", toupper(base))
    v <- r$r
    err <- r$err
  }
  dd <- if (base %in% dt_fmt_bases) floor(v / 86400) else floor(v)
  open <- is.na(err)
  # before 1 January 1582 and from day 6999999 on: asterisks; the days after
  # 31 December 9999 up to there are not supported
  st <- open & (dd < -138061 | dd >= 6999999)
  text[st] <- stars(w)
  open[st] <- FALSE
  # YYMM, MMYY and YYMMN: a year after 9999 is written (date_body_v()) up to
  # day 3652059 (a year 11968); YYMM and MMYY write asterisks from day 6999998
  # on; the days between are not supported
  ym <- base %in% c("yymm", "mmyy", "yymmn")
  if (base %in% c("yymm", "mmyy")) {
    st <- open & dd >= 6999998
    text[st] <- stars(w)
    open[st] <- FALSE
  }
  far <- open & dd > (if (ym) 3652059 else 2936548)
  err[far] <- sprintf("format %s of a date after the year 9999 (not supported)", toupper(base))
  open[far] <- FALSE
  i <- which(open)
  if (!length(i)) {
    return(list(text = text, err = err))
  }
  p <- civil(dd[i])
  bad <- rep(NA_character_, length(i))
  if (base %in% y9999_fmt_bases) {
    bad[p$y > 9999] <- sprintf("format %s for a year beyond 9999 (not supported)", toupper(base))
  }
  # the day of the week of the dates in 1582
  if (base %in% c("downame", "weekdate", "weekdatx", "weekday")) {
    bad[is.na(bad) & dd[i] < -137696] <- sprintf(
      "format %s of a date in 1582 (not supported)",
      toupper(base)
    )
  }
  if (base == "month" && w < 2) {
    bad[is.na(bad) & p$m >= 10] <- "MONTH1. for October to December"
  }
  if (
    (base %in% c("weekdate", "weekdatx") && w < 29) || (base == "worddatx" && w < 12 && w != 3L)
  ) {
    bad[is.na(bad)] <- sprintf("%s%d. (narrow widths not supported)", toupper(base), w)
  }
  # WORDDATE and WORDDATX: the month names in 3 (both), 5 and 10
  # (WORDDATE) columns; the abbreviated date in 12 and 14 columns even
  # when the full one fits (WORDDATX14. of 0 is 1 Jan 1960); the other
  # widths below 18 fail loud
  if (base == "worddate" && w %in% c(1:2, 4L, 6:9, 11L, 13L, 15:17)) {
    bad[is.na(bad)] <- sprintf("WORDDATE%d. (this width is not supported)", w)
  }
  if (base == "worddatx" && w %in% c(13L, 15:17)) {
    bad[is.na(bad)] <- sprintf("WORDDATX%d. (this width is not supported)", w)
  }
  e <- !is.na(bad)
  err[i[e]] <- bad[e]
  i <- i[!e]
  if (!length(i)) {
    return(list(text = text, err = err))
  }
  p <- lapply(p, `[`, !e)
  b <- date_body_v(base, p, v[i], w, sep, d)
  err[i] <- b$err
  ok <- is.na(b$err)
  s <- b$text[ok]
  text[i[ok]] <- ifelse(nchar(s) > w, stars(w), pad_left(s, w))
  list(text = text, err = err)
}

# The text of each date (fields p = civil()) before the width check:
# list(text, err).
date_body_v <- function(base, p, v, w, sep, d) {
  n <- length(v)
  err <- rep(NA_character_, n)
  y2 <- two(p$y %% 100)
  mon <- month_abb[p$m]
  fy <- function(cond) if (cond) four(p$y) else y2
  # a four-digit year after 9999 as asterisks (YYMMD7. of 1 January 10000 is
  # ****-01); a two-digit year is the last two digits (YYMMD5. of 1 January
  # 10000 is 00-01)
  fy_stars <- function(cond) if (cond) ifelse(p$y > 9999, "****", four(p$y)) else y2
  hms <- function() {
    sec <- v - floor(v / 86400) * 86400
    h <- floor(sec / 3600)
    mi <- floor((sec - h * 3600) / 60)
    list(h = h, mi = mi, s = sec - h * 3600 - mi * 60)
  }
  text <- switch(
    base,
    date = ,
    dtdate = {
      if (w < 5) {
        rep(stars(w), n)
      } else if (w >= 11) {
        paste0(two(p$d), "-", mon, "-", four(p$y))
      } else if (w >= 9) {
        paste0(two(p$d), mon, four(p$y))
      } else if (w >= 7) {
        paste0(two(p$d), mon, y2)
      } else {
        paste0(two(p$d), mon)
      }
    },
    yymmdd = ,
    mmddyy = ,
    ddmmyy = {
      s <- if (is.null(sep)) (if (base == "yymmdd") "-" else "/") else sep
      date3_text(base, p, w, s, explicit = !is.null(sep))
    },
    e8601da = ,
    is8601da = ,
    e8601dn = paste0(four(p$y), "-", two(p$m), "-", two(p$d)),
    b8601da = paste0(four(p$y), two(p$m), two(p$d)),
    e8601dt = ,
    is8601dt = {
      t <- hms()
      out <- paste0(four(p$y), "-", two(p$m), "-", two(p$d), "T", two(t$h), ":", two(t$mi))
      if (w >= 19) {
        nd <- if (is.na(d)) 0L else min(d, max(0L, w - 20L))
        st <- sec_text_v(t$s, nd)
        err <- st$err
        out <- paste(out, ":", st$text, sep = "")
      }
      out
    },
    datetime = {
      if (w < 16 && w > 7 && w != 10 && w != 13) {
        err[] <- sprintf("DATETIME%d.", w)
        return(list(text = rep(NA_character_, n), err = err))
      }
      t <- hms()
      # four-digit year only when the full value with a 4-digit year fits with one column to spare
      nd0 <- if (is.na(d)) 0L else d
      f4 <- w >= 19L + if (nd0 > 0) nd0 + 1L else 0L
      out <- paste0(two(p$d), mon, fy(f4))
      ww <- if (f4) w - 2L else w
      if (ww >= 10) {
        out <- paste(out, ":", two(t$h), sep = "")
      }
      if (ww >= 13) {
        out <- paste(out, ":", two(t$mi), sep = "")
      }
      if (ww >= 16) {
        nd <- rep(nd0, n)
        if (nd0 > 0) {
          over <- nchar(out) + 4L + nd0 > w
          nd[over] <- pmax(0L, w - nchar(out[over]) - 4L)
        }
        st <- sec_text_v(t$s, nd)
        err <- st$err
        out <- paste(out, ":", st$text, sep = "")
      }
      out
    },
    monyy = ,
    dtmonyy = paste0(mon, fy(w >= 7)),
    monname = substr(month_full[p$m], 1L, w),
    downame = substr(day_full[p$wday], 1L, w),
    worddate = {
      full <- paste0(month_full[p$m], " ", p$d, ", ", p$y)
      alt <- if (w >= 12) {
        paste0(substr(month_full[p$m], 1L, 3L), " ", p$d, ", ", p$y)
      } else if (w >= 10) {
        month_full[p$m]
      } else {
        substr(month_full[p$m], 1L, 3L)
      }
      ifelse(w >= nchar(full) & w >= 18L, full, alt)
    },
    worddatx = {
      full <- paste0(p$d, " ", month_full[p$m], " ", p$y)
      alt <- if (w >= 12) {
        paste0(p$d, " ", substr(month_full[p$m], 1L, 3L), " ", p$y)
      } else {
        substr(month_full[p$m], 1L, 3L)
      }
      ifelse(w >= nchar(full) & w >= 18L, full, alt)
    },
    weekdate = {
      full <- paste0(day_full[p$wday], ", ", month_full[p$m], " ", p$d, ", ", p$y)
      alt <- if (w >= 17) {
        paste0(
          substr(day_full[p$wday], 1L, 3L),
          ", ",
          substr(month_full[p$m], 1L, 3L),
          " ",
          p$d,
          ", ",
          p$y
        )
      } else {
        substr(day_full[p$wday], 1L, min(w, 3L))
      }
      ifelse(w >= nchar(full), full, alt)
    },
    weekdatx = {
      full <- paste0(day_full[p$wday], ", ", p$d, " ", month_full[p$m], " ", p$y)
      alt <- paste0(
        substr(day_full[p$wday], 1L, 3L),
        ", ",
        p$d,
        " ",
        substr(month_full[p$m], 1L, 3L),
        " ",
        p$y
      )
      ifelse(w >= nchar(full), full, alt)
    },
    year = ,
    dtyear = fy(w >= 4),
    qtr = as.character(floor((p$m - 1) / 3) + 1),
    month = as.character(p$m),
    day = as.character(p$d),
    weekday = as.character(p$wday),
    yymm = {
      four <- w >= 7 || (!is.null(sep) && !nzchar(sep) && w >= 6)
      err[ym_beyond(p$y, v, four, four && w == 7L)] <- sprintf(
        "YYMM%d. of a year after 9999 (not supported)",
        w
      )
      paste0(fy_stars(four), sep %||% "M", two(p$m))
    },
    yymmn = {
      # a year after 9999: asterisks in 6 columns, all its digits in 8
      big <- p$y > 9999
      err[big & !w %in% c(6L, 8L)] <- sprintf("YYMMN%d. of a year after 9999 (not supported)", w)
      ifelse(big & w == 8L, paste0(p$y, two(p$m)), paste0(fy_stars(w >= 6), two(p$m)))
    },
    mmyy = {
      four <- w >= 7 || (!is.null(sep) && !nzchar(sep) && w >= 6)
      err[ym_beyond(p$y, v, four, four && w %in% c(7L, 10L))] <- sprintf(
        "MMYY%d. of a year after 9999 (not supported)",
        w
      )
      paste0(two(p$m), sep %||% "M", fy_stars(four))
    },
    yyq = paste0(fy(w >= 6), "Q", floor((p$m - 1) / 3) + 1),
    julian = paste0(fy(w >= 7), zero_pad(p$yday, 3L)),
    abort_unsupported(paste0("format ", toupper(base)))
  )
  list(text = text, err = err)
}

# The YYMM and MMYY values of a year after 9999 that are not supported: a
# four-digit year at widths other than the supported ones (`four_ok`), a
# two-digit year after 1 January 10000.
ym_beyond <- function(y, v, four, four_ok) {
  big <- y > 9999
  if (four) big & !four_ok else big & floor(v) > 2936548
}

# Seconds with nd decimals (nd one number or one per value): list(text, err).
sec_text_v <- function(s, nd) {
  n <- length(s)
  nd <- rep_len(nd, n)
  text <- character(n)
  err <- rep(NA_character_, n)
  z <- nd <= 0
  text[z] <- two(floor(s[z] + 1e-9))
  for (k in unique(nd[!z])) {
    i <- which(!z & nd == k)
    r <- round_half_away_v(s[i], k)
    err[i] <- r$err
    t <- sprintf("%.*f", k, r$r)
    lo <- floor(s[i]) < 10
    t[lo] <- paste0("0", t[lo])
    text[i] <- t
  }
  list(text = text, err = err)
}

# round half away from zero at nd decimals (on the decimal value of the binary
# number) for the time and datetime formats: list(r, err).  The 1E-9 fuzz is
# checked against the one display engine (display_round_v): where the two
# disagree (a value just below a half point) the rounding is not supported, so
# it fails loud.
# Values whose decimal expansion lies just below a half at `nd` decimals
# (86399.95 is 86399.94999...): their rounding is not supported.
near_half_below <- function(v, nd) {
  out <- rep(FALSE, length(v))
  k <- which(!is.na(v) & is.finite(v) & abs(v) < 1e15)
  if (length(k)) {
    t <- sprintf("%.30f", abs(v[k]))
    dec <- sub("^[0-9]*\\.", "", t)
    out[k] <- startsWith(substring(dec, nd + 1L), "4999999")
  }
  out
}

round_half_away_v <- function(v, nd) {
  m <- 10^nd
  r <- sign(v) * floor(abs(v) * m + 0.5 + 1e-9) / m
  na <- is.na(v)
  r[na] <- v[na]
  err <- rep(NA_character_, length(v))
  i <- which(!na & abs(v) < 1e15)
  if (length(i)) {
    e <- display_round_v(v[i], nd, edge = "up")$text
    bad <- which(!is.na(e) & as.numeric(e) != abs(r[i]))
    if (length(bad)) {
      err[i[bad]] <- paste0(
        "time format rounding of ",
        fmt17(v[i[bad]]),
        " to ",
        nd,
        " decimals: the value lies just below a half point (not supported)"
      )
    }
  }
  list(r = r, err = err)
}

# YYMMDD / MMDDYY / DDMMYY width ladder.
date3_text <- function(base, p, w, sep, explicit) {
  four_year <- if (explicit && !nzchar(sep)) w >= 8 else w >= 10
  yr <- if (four_year) four(p$y) else two(p$y %% 100)
  parts <- switch(
    base,
    yymmdd = list(yr, two(p$m), two(p$d)),
    mmddyy = list(two(p$m), two(p$d), yr),
    ddmmyy = list(two(p$d), two(p$m), yr)
  )
  full <- if (explicit) w >= 8 || (!nzchar(sep) && w >= 6) else w >= 8
  if (full) {
    return(paste(parts[[1L]], parts[[2L]], parts[[3L]], sep = sep))
  }
  if (w >= 6) {
    return(paste0(parts[[1L]], parts[[2L]], parts[[3L]]))
  }
  if (w == 5) {
    return(paste(parts[[1L]], parts[[2L]], sep = sep))
  }
  if (w == 4) {
    return(paste0(parts[[1L]], parts[[2L]]))
  }
  parts[[1L]]
}

# Time formats of values that are not missing, all at once: list(text, err).
fmt_time_v <- function(v, base, w, d) {
  nd <- if (is.na(d)) 0L else d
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
  if (base %in% c("e8601tm", "is8601tm")) {
    done(which(v < 0 | v >= 86400), stars(w))
  }
  if (base == "hour") {
    fail(which(v < 0), "HOUR format of a negative time")
  }
  # values of 1E15 seconds or more: asterisks; above 1E10: not supported
  if (base %in% c("time", "tod", "hhmm", "hour", "mmss", "timeampm")) {
    big <- open & is.finite(v) & abs(v) >= 1e15
    done(which(big), stars(w))
    fail(
      which(open & is.finite(v) & abs(v) > 1e10),
      sprintf("format %s of a value above 1E10 (not supported)", toupper(base))
    )
  }
  # HHMM, MMSS and HOUR without room for the number: "**" in two columns,
  # asterisks from 1E15 on; other widths are not supported
  no_room <- function(k, vk) {
    st <- w == 2L | abs(vk) >= 1e15
    done(k[st], stars(w))
    fail(
      k[!st],
      sprintf("format %s%d. of a value too wide for it (not supported)", toupper(base), w)
    )
  }
  if (base %in% c("time", "tod", "hhmm", "mmss", "timeampm")) {
    fail(
      which(open & is.infinite(v)),
      sprintf("format %s of an infinite value (not supported)", toupper(base))
    )
  }
  if (base %in% c("time", "tod", "e8601tm", "is8601tm")) {
    i <- which(open)
    r <- round_half_away_v(v[i], nd)
    # TOD of a value that the rounding moves to the next day: not supported
    if (base == "tod") {
      nx <- which(is.na(r$err) & floor(r$r / 86400) != floor(v[i] / 86400))
      r$err[nx] <- "format TOD of a value rounded to the next day (not supported)"
    }
    v[i] <- r$r
    e <- !is.na(r$err)
    fail(i[e], r$err[e])
  }
  if (base %in% c("tod", "e8601tm", "is8601tm")) {
    v <- v - floor(v / 86400) * 86400
  }
  i <- which(open)
  if (!length(i)) {
    return(list(text = text, err = err))
  }
  vi <- v[i]
  av <- abs(vi)
  sg <- c("", "-")[(vi < 0) + 1L]
  if (base == "hhmm") {
    if (nd > 0) {
      # minutes with decimals: 10:30.25
      r <- round_half_away_v(av / 60, nd)
      mins <- r$r
      hh <- floor(mins / 60)
      mm <- mins - hh * 60
      txt <- sprintf("%.*f", nd, mm)
      lo <- mm < 10
      txt[lo] <- paste0("0", txt[lo])
      body <- paste0(sg, hh, ":", txt)
      e <- !is.na(r$err)
      fail(i[e], r$err[e])
      ok <- !e & nchar(body) <= w
      done(i[ok], pad_left(body[ok], w))
      fail(i[!e & !ok], sprintf("HHMM%d.%d for this value", w, nd))
      return(list(text = text, err = err))
    }
    tot <- floor(av / 60 + 0.5)
    body <- paste0(sg, floor(tot / 60), ":", two(tot %% 60))
    # too narrow for the minutes: the hours of the rounded minutes
    hb <- paste0(sg, floor(tot / 60))
    s <- ifelse(nchar(body) <= w, body, ifelse(nchar(hb) > w, NA_character_, hb))
    k <- !is.na(s)
    done(i[k], pad_left(s[k], w))
    no_room(i[!k], vi[!k])
    return(list(text = text, err = err))
  }
  if (base == "timeampm") {
    # -0.5 is noon (TIMEAMPM. of -0.5 is 12:00:00 PM); other negative values
    # above -0.5 and other negative halves are not supported
    noon <- vi == -0.5
    nh <- vi < 0 & !noon & (vi > -0.5 | abs(vi) - floor(abs(vi)) == 0.5)
    fail(
      i[nh],
      "format TIMEAMPM of a negative value half way between two seconds or above -0.5 (not supported)"
    )
    # whole seconds (half up, values just below a half fail loud), then the
    # fields that fit
    r <- round_half_away_v(vi, 0L)
    neg <- vi < 0 & !noon
    r$r[neg] <- floor(vi[neg] + 0.5)
    e <- !is.na(r$err) & !noon
    fail(i[e], r$err[e])
    vi <- r$r
    vi[noon] <- 43200
    sec <- vi - floor(vi / 86400) * 86400
    h <- floor(sec / 3600)
    m <- floor((sec - h * 3600) / 60)
    s <- floor(sec - h * 3600 - m * 60)
    ap <- ifelse(h < 12, "AM", "PM")
    h12 <- h %% 12
    h12[h12 == 0] <- 12
    if (w == 2) {
      k <- open[i]
      done(i[k], ap[k])
      return(list(text = text, err = err))
    }
    hms <- paste0(h12, ":", two(m), ":", two(s), " ", ap)
    hm <- paste0(h12, ":", two(m), " ", ap)
    body <- ifelse(
      nchar(hms) <= w & w >= 11,
      hms,
      ifelse(nchar(hm) <= w, hm, paste0(h12, " ", ap))
    )
    ok <- nchar(body) <= w & open[i]
    done(i[ok], pad_left(body[ok], w))
    fail(i[!ok & open[i]], sprintf("TIMEAMPM%d.", w))
    return(list(text = text, err = err))
  }
  if (base == "hour") {
    # the hours with nd decimals: the one display engine
    r <- display_fixed_v(av / 3600, nd)
    e <- !is.na(r$err)
    fail(i[e], r$err[e])
    txt <- paste0(sg, r$text)
    # too wide: the whole hours when one decimal does not fit either
    # (HOUR4.1 of 360000 is " 100"); fewer decimals are not supported
    long <- which(!e & nchar(txt) > w)
    if (nd > 0 && length(long)) {
      r1 <- display_fixed_v(av[long] / 3600, 1L)
      r0 <- display_fixed_v(av[long] / 3600, 0L)
      t0 <- paste0(sg[long], r0$text)
      ok0 <- is.na(r0$err) & is.na(r1$err) & nchar(paste0(sg[long], r1$text)) > w & nchar(t0) <= w
      txt[long[ok0]] <- t0[ok0]
    }
    fit <- !e & nchar(txt) <= w
    done(i[fit], pad_left(txt[fit], w))
    k <- !e & !fit
    no_room(i[k], vi[k])
    return(list(text = text, err = err))
  }
  if (base == "mmss") {
    r <- round_half_away_v(av, nd)
    # the seconds at nd decimals close to a half but not exactly a half in
    # binary (86399.95 in MMSS7.1) are not supported; exact halves round up
    # (MMSS8.2 of 0.045 is 0:00.05)
    p <- (av - floor(av / 60) * 60) * 10^nd
    fr <- p - floor(p)
    amb <- which(is.na(r$err) & abs(fr - 0.5) < 1e-6 & fr != 0.5)
    r$err[amb] <- "format MMSS of a value just below a half (not supported)"
    sv <- r$r
    mm <- floor(sv / 60)
    ss <- sv - mm * 60
    stxt <- if (nd > 0) sprintf("%.*f", nd, ss) else formatC(ss, format = "d")
    lo <- ss < 10
    stxt[lo] <- paste0("0", stxt[lo])
    body <- paste0(sg, mm, ":", stxt)
    # too narrow for the decimals: the text cut to the width; too narrow for
    # the seconds: the minutes of the rounded value
    whole <- paste0(sg, mm, ":", two(floor(ss)))
    cut <- nd > 0 & nchar(body) > w & nchar(whole) <= w
    body[cut] <- substr(body[cut], 1L, w)
    mb <- paste0(sg, mm)
    s <- ifelse(nchar(body) <= w, body, ifelse(nchar(mb) > w, NA_character_, mb))
    e <- !is.na(r$err)
    fail(i[e], r$err[e])
    nr <- !e & is.na(s)
    no_room(i[nr], vi[nr])
    k <- !e & !is.na(s)
    done(i[k], pad_left(s[k], w))
    return(list(text = text, err = err))
  }
  # TIME, TOD, E8601TM, IS8601TM: hours (two digits where padded), minutes,
  # seconds with as many decimals as fit; then fewer fields
  h <- floor(av / 3600)
  m <- floor((av - h * 3600) / 60)
  s <- av - h * 3600 - m * 60
  pad <- base %in% c("tod", "e8601tm", "is8601tm")
  hc <- as.character(h)
  h1 <- if (pad) two(h) else hc
  has2 <- pad & hc != h1
  m2 <- two(m)
  hs_at <- function(j) if (j == 1L) h1 else hc
  in_j <- function(j) if (j == 1L) rep(TRUE, length(i)) else has2
  for (j in 1:2) {
    hs <- hs_at(j)
    last <- if (j == 1L) !has2 else rep(TRUE, length(i))
    base_txt <- paste0(sg, hs, ":", m2, ":", two(floor(s)))
    if (nd > 0) {
      k <- pmin(nd, w - nchar(base_txt) - 1L)
      a <- which(open[i] & in_j(j) & k >= 1)
      if (length(a)) {
        st <- sec_text_v(s[a], k[a])
        e <- !is.na(st$err)
        fail(i[a[e]], st$err[e])
        a2 <- a[!e]
        done(i[a2], pad_left(paste0(sg[a2], hs[a2], ":", m2[a2], ":", st$text[!e]), w))
      }
    }
    fit <- nchar(base_txt) <= w
    a <- which(open[i] & in_j(j) & fit & ((w >= 8 || !pad) | last))
    done(i[a], pad_left(base_txt[a], w))
  }
  for (j in 1:2) {
    short <- paste0(sg, hs_at(j), ":", m2)
    a <- which(open[i] & in_j(j) & nchar(short) <= w)
    done(i[a], pad_left(short[a], w))
  }
  for (j in 1:2) {
    short <- paste0(sg, hs_at(j))
    a <- which(open[i] & in_j(j) & nchar(short) <= w)
    done(i[a], pad_left(short[a], w))
  }
  done(i[open[i]], stars(w))
  list(text = text, err = err)
}
# DATE7., DATE9., YYMMDD10. and MMDDYY10. of dates from 1 January 1582 to
# 31 December 3999 (the days of the IDate calendar and tables of the texts of
# the fields); the other values (missing values, other days, a subnormal
# number) go to the general writer.  NULL for other formats and widths, and
# when no value is such a date.
fmt_date_fast <- function(x, fmt) {
  w <- fmt$w
  name <- fmt$name
  if (
    !is.double(x) ||
      !length(x) ||
      is.object(x) ||
      isTRUE(fmt$char) ||
      !isTRUE(is.na(fmt$d)) ||
      !isTRUE(!is.na(w))
  ) {
    return(NULL)
  }
  kind <- if (name == "date") {
    if (w == 9L) {
      "date9"
    } else if (w == 7L) {
      "date7"
    }
  } else if (w == 10L) {
    if (name == "yymmdd") {
      "yymmdd10"
    } else if (name == "mmddyy") {
      "mmddyy10"
    }
  }
  if (is.null(kind) || has_subnormal(x)) {
    return(NULL)
  }
  ok <- x >= -138061 & x < 745095
  if (!anyNA(ok) && all(ok)) {
    return(fmt_date_fast_text(x, kind))
  }
  i <- which(ok)
  if (!length(i)) {
    return(NULL)
  }
  out <- character(length(x))
  out[i] <- fmt_date_fast_text(x[i], kind)
  out[-i] <- sas_fmt_apply(x[-i], fmt)
  out
}

fmt_date_fast_two <- sprintf("%02d", 0:99)
fmt_date_fast_year <- sprintf("%04d", 1582:3999)
fmt_date_fast_mon <- c(
  "JAN",
  "FEB",
  "MAR",
  "APR",
  "MAY",
  "JUN",
  "JUL",
  "AUG",
  "SEP",
  "OCT",
  "NOV",
  "DEC"
)

fmt_date_fast_text <- function(x, kind) {
  p <- structure(as.integer(floor(x) - 3653), class = c("IDate", "Date"))
  y <- data.table::year(p)
  m <- data.table::month(p)
  dd <- fmt_date_fast_two[data.table::mday(p) + 1L]
  switch(
    kind,
    date9 = paste0(dd, fmt_date_fast_mon[m], fmt_date_fast_year[y - 1581L]),
    date7 = paste0(dd, fmt_date_fast_mon[m], fmt_date_fast_two[y %% 100L + 1L]),
    yymmdd10 = paste0(fmt_date_fast_year[y - 1581L], "-", fmt_date_fast_two[m + 1L], "-", dd),
    mmddyy10 = paste0(fmt_date_fast_two[m + 1L], "/", dd, "/", fmt_date_fast_year[y - 1581L])
  )
}
