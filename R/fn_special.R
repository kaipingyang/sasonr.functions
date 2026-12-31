# Regular expressions (PRX) ----------------------------------------------------

# The PRXPARSE ids live in the session: `session` (an explicit sas_session())
# or the session of the running submission.  Outside a submission and without
# `session` there are no ids (NULL): a pattern text still works, an id fails.
prx_state <- function(session) {
  if (!is.null(session)) {
    return(session$rt)
  }
  # outside a run there are no PRXPARSE ids (a direct call's diagnostic
  # state, zzz_fn_layer.R, holds none)
  if (!fn_in_session()) NULL else fn_cfg()$rt
}

prx_no_session <- function(fname) {
  rlang::abort(
    paste0(
      fname,
      "() with a pattern id needs the session that holds the PRXPARSE ids: ",
      "pass `session = ` (a sas_session()) outside sas_run()."
    ),
    class = "sasonr_error"
  )
}

prx_compile <- function(re, rt = NULL, fname = "PRX") {
  if (is.null(rt)) {
    rt <- if (!fn_in_session()) NULL else fn_cfg()$rt
  }
  if (is.numeric(re)) {
    if (is.null(rt)) {
      prx_no_session(fname)
    }
    p <- rt$prx[[as.character(re)]]
    if (is.null(p)) {
      abort_runtime("PRX regular-expression id was not created by PRXPARSE")
    }
    return(p)
  }
  re <- strip_both(re)
  key <- paste0("re:", re)
  if (!is.null(rt) && !is.null(rt$prx_cache[[key]])) {
    return(rt$prx_cache[[key]])
  }
  sub <- FALSE
  if (startsWith(re, "s/") || startsWith(re, "s|")) {
    sub <- TRUE
    re <- substring(re, 2L)
  }
  d <- substr(re, 1L, 1L)
  if (d %in% c(letters, LETTERS, as.character(0:9), " ", "\\") || !nzchar(d)) {
    abort_unsupported(paste0("regular expression without delimiters: ", re))
  }
  ch <- chars_of(re)
  parts <- vector("character", length(ch))
  n_parts <- 0L
  chunks <- vector("list", length(ch))
  n_chunks <- 0L
  i <- 2L
  while (i <= length(ch)) {
    if (ch[i] == "\\" && i < length(ch)) {
      n_chunks <- n_chunks + 1L
      chunks[[n_chunks]] <- if (ch[i + 1L] == d) d else paste0("\\", ch[i + 1L])
      i <- i + 2L
      next
    }
    if (ch[i] == d) {
      n_parts <- n_parts + 1L
      parts[[n_parts]] <- paste0(chunks[seq_len(n_chunks)], collapse = "")
      n_chunks <- 0L
      i <- i + 1L
      next
    }
    n_chunks <- n_chunks + 1L
    chunks[[n_chunks]] <- ch[i]
    i <- i + 1L
  }
  flags <- paste0(chunks[seq_len(n_chunks)], collapse = "")
  parts <- parts[seq_len(n_parts)]
  if (length(parts) < (if (sub) 2L else 1L)) {
    abort_syntax(paste0("invalid regular expression ", re))
  }
  pat <- parts[1]
  # Perl constructs that SAS PRX does not accept (named groups) and invalid patterns
  if (grepl("\\(\\?P?<[A-Za-z]", pat, perl = TRUE)) {
    return(NULL)
  }
  ok <- tryCatch(
    {
      regexpr(pat, "", perl = TRUE)
      TRUE
    },
    error = function(e) FALSE,
    warning = function(w) FALSE
  )
  if (!ok) {
    return(NULL)
  }
  if (grepl("x", flags, fixed = TRUE)) {
    pat <- paste0("(?x)", pat)
  }
  if (grepl("s", flags, fixed = TRUE)) {
    pat <- paste0("(?s)", pat)
  }
  if (grepl("m", flags, fixed = TRUE)) {
    pat <- paste0("(?m)", pat)
  }
  out <- list(
    pattern = pat,
    icase = grepl("i", flags, fixed = TRUE),
    sub = sub,
    repl = if (sub) gsub("\\$([0-9])", "\\\\\\1", parts[2]) else NULL
  )
  if (!is.null(rt)) {
    if (is.null(rt$prx_cache)) {
      rt$prx_cache <- list()
    }
    rt$prx_cache[[key]] <- out
  }
  out
}

# An invalid regular expression (PRXMATCH, PRXCHANGE): sasonr does not write
# the Perl compiler's diagnostic to the log, so it fails loud.
prx_invalid_note <- function(fname, args, .at) {
  abort_unsupported(
    sprintf(
      "%s() of an invalid regular expression (the Perl diagnostic in the log is not supported)",
      toupper(fname)
    ),
    .at[1] %||% NULL
  )
}

#' SAS `PRXPARSE(perl-regular-expression)`
#'
#' Compiles a Perl regular expression. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param re Perl regular expression in delimiters, e.g. '/a+/i' or a substitution 's/a/b/'; options such as i follow the closing delimiter.
#' @param session A session from `sas_session()` that holds the PRXPARSE ids, for calls outside `sas_run()` (inside a run, the running session is used).
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_prxparse.R
#' @family special functions
#' @name sas_fn_prxparse
NULL

#' @export
sas_fn_prxparse <- function(re, .at = NULL, session = NULL) {
  rt <- prx_state(session)
  if (is.null(rt)) {
    prx_no_session("PRXPARSE")
  }
  # a constant pattern is compiled once per call site: the third element of
  # `.at` (from the translator) names the site, whose later calls return the
  # id of the first one
  site <- if (length(.at) >= 3L && !is.na(.at[3])) as.character(.at[3])
  if (!is.null(site)) {
    id <- rt$prx_site[[site]]
    if (is.null(id)) {
      id <- sas_fn_prxparse(re[1], .at = .at[1:2], session = session)
      if (!is.na(id)) {
        rt$prx_site[[site]] <- id
      }
    }
    return(rep(id, length(re)))
  }
  vapply(
    re,
    function(r) {
      if (is.null(rt$prx)) {
        rt$prx <- list()
      }
      p <- prx_compile(r, rt, "PRXPARSE")
      if (is.null(p)) {
        prx_invalid_note("prxparse", list(r), .at)
        return(NA_real_)
      }
      id <- length(rt$prx) + 1
      rt$prx[[as.character(id)]] <- p
      id
    },
    0,
    USE.NAMES = FALSE
  )
}

#' SAS `PRXMATCH(regular-expression-id | perl-regular-expression, source)`
#'
#' Position of the first match of a Perl regular expression. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param re Pattern identifier returned by PRXPARSE, or a Perl regular expression string in delimiters (e.g. '/b+/').
#' @param x Character source string to search; the result is the position of the first match, or 0.
#' @param session A session from `sas_session()` that holds the PRXPARSE ids, for calls outside `sas_run()` (inside a run, the running session is used).
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_prxmatch.R
#' @family special functions
#' @name sas_fn_prxmatch
NULL

#' @export
sas_fn_prxmatch <- function(re, x, .at = NULL, session = NULL) {
  rt <- prx_state(session)
  x <- auto_num_to_chr(x)
  ab <- recycle_n(re, x)
  n <- length(ab[[2]])
  out <- rep(NA_real_, n)
  # one compiled pattern per distinct pattern (or id), matched against all
  # its rows at once; a missing pattern gives a missing result
  loc <- if (n == 0L) {
    list()
  } else if (length(re) == 1L) {
    list(seq_len(n))
  } else {
    vctrs::vec_group_loc(ab[[1]])$loc
  }
  rows_group_apply(loc, function(i) {
    r <- ab[[1]][i[1L]]
    if (is.na(r)) {
      return()
    }
    p <- prx_compile(r, rt, "PRXMATCH")
    if (is.null(p)) {
      prx_invalid_note("prxmatch", list(r, ab[[2]][i[1L]]), .at)
      return()
    }
    k <- regexpr(p$pattern, ab[[2]][i], perl = TRUE, ignore.case = p$icase)
    out[i] <<- as.numeric(pmax(as.vector(k), 0L))
  })
  out
}

#' SAS `PRXCHANGE(perl-regular-expression, times, source)`
#'
#' Substitutes with a Perl regular expression. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param re Pattern identifier from PRXPARSE or a Perl substitution string 's/pattern/replacement/' (capture groups referenced as $1, $2).
#' @param times Number of matches to replace; -1 replaces all matches.
#' @param x Character source string.
#' @param session A session from `sas_session()` that holds the PRXPARSE ids, for calls outside `sas_run()` (inside a run, the running session is used).
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_prxchange.R
#' @family special functions
#' @name sas_fn_prxchange
NULL

#' @export
sas_fn_prxchange <- function(re, times, x, .at = NULL, session = NULL) {
  rt <- prx_state(session)
  x <- auto_num_to_chr(x)
  ab <- recycle_n(re, times, x)
  n <- length(ab[[3]])
  out <- character(n)
  # one compiled pattern per distinct pattern and number of replacements,
  # applied to all its rows at once
  loc <- if (n == 0L) {
    list()
  } else if (length(re) == 1L && length(times) == 1L) {
    list(seq_len(n))
  } else {
    vctrs::vec_group_loc(data.frame(r = ab[[1]], t = ab[[2]]))$loc
  }
  rows_group_apply(loc, function(i) {
    i1 <- i[1L]
    p <- prx_compile(ab[[1]][i1], rt, "PRXCHANGE")
    if (is.null(p)) {
      prx_invalid_note("prxchange", list(ab[[1]][i1], ab[[2]][i1], ab[[3]][i1]), .at)
      return()
    }
    if (!p$sub) {
      abort_runtime("PRXCHANGE needs a substitution (s/.../.../)")
    }
    k <- ab[[2]][i1]
    s <- ab[[3]][i]
    if (is.na(k)) {
      return()
    }
    if (k == -1 || k >= 2^31) {
      out[i] <<- gsub(p$pattern, p$repl, s, perl = TRUE, ignore.case = p$icase)
      return()
    }
    if (k < 0) {
      # an ERROR per value is written, the result is blank and the step
      # continues (-1E300 and below: invalid argument, see fn_policy)
      if (k > -1e300) {
        value <- trimws(fmt_best(k, 12L))
        for (j in seq_along(i)) {
          if (!.fn_sink$event("fn.prxchange_arg2", value = value)) {
            break
          }
        }
      }
      return()
    }
    k <- trunc(k)
    out[i] <<- if (k == 0) s else prx_replace_first(s, p, k)
  })
  out
}

# The first `k` matches of the pattern `p` in each value replaced, every
# match found in the original text and replaced on its own text (sub() of the
# matched piece), all values at once.
prx_replace_first <- function(s, p, k) {
  # a missing value (from R code): stops, as the value-by-value code did
  if (anyNA(s)) {
    stop("missing value where TRUE/FALSE needed", call. = FALSE)
  }
  m <- gregexpr(p$pattern, s, perl = TRUE, ignore.case = p$icase)
  st <- unlist(m, use.names = FALSE)
  len <- unlist(lapply(m, attr, "match.length"), use.names = FALSE)
  row <- rep.int(seq_along(s), lengths(m))
  keep <- !is.na(st) & st > 0L & sequence(lengths(m)) <= k
  out <- s
  if (!any(keep)) {
    return(out)
  }
  st <- st[keep]
  len <- len[keep]
  row <- row[keep]
  piece <- substr(s[row], st, st + len - 1L)
  rep_txt <- sub(p$pattern, p$repl, piece, perl = TRUE, ignore.case = p$icase)
  # the text before each match: from the end of the previous match of the
  # same value (or the start)
  first <- !duplicated(row)
  from <- c(1L, (st + len)[-length(st)])
  from[first] <- 1L
  seg <- paste0(substr(s[row], from, st - 1L), rep_txt)
  last <- !duplicated(row, fromLast = TRUE)
  rows <- row[last]
  body <- vapply(split(seg, factor(row, levels = rows)), paste, "", collapse = "")
  out[rows] <- paste0(body, substring(s[rows], (st + len)[last]))
  out
}

# Bitwise functions on unsigned 32-bit integers (outside 0..2^32-1: missing).
bit32_op <- function(a, b, f, name, .at = NULL) {
  ab <- recycle_n(as.numeric(a), as.numeric(b))
  ab <- lapply(ab, trunc)
  ok <- !is.na(ab[[1]]) &
    !is.na(ab[[2]]) &
    ab[[1]] >= 0 &
    ab[[2]] >= 0 &
    ab[[1]] < 2^32 &
    ab[[2]] < 2^32
  out <- rep(NA_real_, length(ok))
  hi <- function(x) as.integer(floor(x / 65536))
  lo <- function(x) as.integer(x %% 65536)
  x <- ab[[1]][ok]
  y <- ab[[2]][ok]
  out[ok] <- f(hi(x), hi(y)) * 65536 + f(lo(x), lo(y))
  out
}
#' SAS `BAND(argument-1, argument-2)`
#'
#' Bitwise AND of two nonnegative integers. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a Numeric value treated as an unsigned 32-bit integer (0 to 4294967295); non-integers and values outside that range are invalid. Missing gives missing.
#' @param b Numeric value treated as an unsigned 32-bit integer (0 to 4294967295); non-integers and values outside that range are invalid. Missing gives missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @example examples/sas_fn_band.R
#' @family special functions
#' @name sas_fn_band
NULL

#' @export
sas_fn_band <- function(a, b, .at = NULL) bit32_op(a, b, bitwAnd, "band", .at)
#' SAS `BOR(argument-1, argument-2)`
#'
#' Bitwise OR. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a Numeric value treated as an unsigned 32-bit integer (0 to 4294967295); non-integers and values outside that range are invalid. Missing gives missing.
#' @param b Numeric value treated as an unsigned 32-bit integer (0 to 4294967295); non-integers and values outside that range are invalid. Missing gives missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @example examples/sas_fn_bor.R
#' @family special functions
#' @name sas_fn_bor
NULL

#' @export
sas_fn_bor <- function(a, b, .at = NULL) bit32_op(a, b, bitwOr, "bor", .at)
#' SAS `BXOR(argument-1, argument-2)`
#'
#' Bitwise exclusive OR. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a Numeric value treated as an unsigned 32-bit integer (0 to 4294967295); non-integers and values outside that range are invalid. Missing gives missing.
#' @param b Numeric value treated as an unsigned 32-bit integer (0 to 4294967295); non-integers and values outside that range are invalid. Missing gives missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @example examples/sas_fn_bxor.R
#' @family special functions
#' @name sas_fn_bxor
NULL

#' @export
sas_fn_bxor <- function(a, b, .at = NULL) bit32_op(a, b, bitwXor, "bxor", .at)
#' SAS `BNOT(argument)`
#'
#' Bitwise NOT. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a Numeric value treated as an unsigned 32-bit integer (0 to 4294967295); non-integers and values outside that range are invalid. Missing gives missing. All 32 bits are inverted.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @example examples/sas_fn_bnot.R
#' @family special functions
#' @name sas_fn_bnot
NULL

#' @export
sas_fn_bnot <- function(a, .at = NULL) bit32_op(a, 2^32 - 1, bitwXor, "bnot", .at)
bit_shift <- function(a, n, f, name, .at) {
  a <- trunc(a)
  n <- trunc(n)
  bad <- !is.na(a) & !is.na(n) & (a < 0 | a >= 2^32 | n < 0 | n > 31)
  out <- f(a, n)
  out[bad | is.na(a) | is.na(n)] <- NA_real_
  out
}
#' SAS `BLSHIFT(argument-1, argument-2)`
#'
#' Bitwise left shift. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a Numeric value treated as an unsigned 32-bit integer (0 to 4294967295); non-integers and values outside that range are invalid. Missing gives missing.
#' @param n Number of bit positions to shift left, an integer from 0 to 31; bits shifted beyond bit 32 are lost.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @example examples/sas_fn_blshift.R
#' @family special functions
#' @name sas_fn_blshift
NULL

#' @export
sas_fn_blshift <- function(a, n, .at = NULL) {
  bit_shift(a, n, function(a, n) (a * 2^n) %% 2^32, "blshift", .at)
}
#' SAS `BRSHIFT(argument-1, argument-2)`
#'
#' Bitwise right shift. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a Numeric value treated as an unsigned 32-bit integer (0 to 4294967295); non-integers and values outside that range are invalid. Missing gives missing.
#' @param n Number of bit positions to shift right, an integer from 0 to 31; zeros are shifted in from the left.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @example examples/sas_fn_brshift.R
#' @family special functions
#' @name sas_fn_brshift
NULL

#' @export
sas_fn_brshift <- function(a, n, .at = NULL) {
  bit_shift(a, n, function(a, n) floor(a / 2^n) + 0, "brshift", .at)
}
#' SAS `NVALID(string <, validvarname>)`
#'
#' 1 when the value is a valid SAS variable name. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to check as a SAS variable name; trailing blanks are ignored.
#' @param opt Optional naming rules: 'V7' (default) requires a letter or underscore first, then letters, digits or underscores, up to 32 characters; 'ANY' accepts any 1 to 32 characters; 'UPCASE' is V7 with uppercase letters only; 'NLITERAL' accepts V7 names and name literals such as 'my var'n.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_nvalid.R
#' @family special functions
#' @name sas_fn_nvalid
NULL

#' @export
sas_fn_nvalid <- function(x, opt = "v7", .at = NULL) {
  a <- recycle_n(auto_num_to_chr(x), opt)
  s <- chr_rtrim(a[[1]])
  o <- tolower(strip_both(a[[2]]))
  out <- rep(NA_real_, length(s))
  if (!length(s)) {
    return(out)
  }
  # a missing option is not a valid option: its rows stay missing (fn_policy)
  o[!nzchar(o)] <- "v7"
  v7 <- grepl("^[A-Za-z_][A-Za-z0-9_]{0,31}$", s)
  i <- which(o == "any")
  out[i] <- as.numeric(nchar(s[i]) >= 1 & nchar(s[i]) <= 32)
  i <- which(o == "v7")
  out[i] <- as.numeric(v7[i])
  i <- which(o == "nliteral")
  out[i] <- as.numeric(grepl("^(['\"]).*\\1[nN]$", s[i]) | v7[i])
  # UPCASE: a V7 name in upper case; other option values are invalid (fn_policy)
  i <- which(o == "upcase")
  out[i] <- as.numeric(grepl("^[A-Z_][A-Z0-9_]{0,31}$", s[i]))
  out
}
#' SAS `MISSING(numeric-expression | character-expression)`
#'
#' 1 if the value is missing (blank for character), else 0. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric or character value. A number is missing if it is `.` or a special missing value (`.A` to `.Z`, `._`); a character value is missing if it is blank.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Blank character values and special missing values (.A-.Z, ._) are missing; `is.na()` knows neither.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_missing.R
#' @family special functions
#' @name sas_fn_missing
NULL

#' @export
sas_fn_missing <- function(x, .at = NULL) as.numeric(sas_is_missing(x))

# LAG and DIF over a whole vector ------------------------------------------------------

#' LAG and DIF over a whole vector
#'
#' `sas_fn_lag(x, n)` is the SAS function LAGn called on every row: the value
#' of `x` from `n` rows earlier, missing (the blank value " " for character values) on the
#' first `n` rows. `sas_fn_dif(x, n)` is DIFn, `x` minus its LAGn: missing
#' where either is missing (a special missing value gives `.`). A difference
#' too large for a number gives a missing value and is a data error ("A
#' number has become too large").
#'
#' In a SAS program LAG keeps one queue per call, which moves only when the
#' call runs: `if c then y = lag(x);` is not `lag()` of the rows where `c` is
#' true. Without `.when` these functions are the unconditional calls, over
#' all rows. With `.when` they are a call that runs only on the rows where
#' `.when` is `TRUE`: the queue takes the values of those rows only, and the
#' result on such a row is the value of the `n`-th earlier row where the call
#' ran (or missing). On the other rows the result is `x` itself; use it only
#' on the rows where the call runs.
#'
#' A character `NA` in `x` counts as the blank value `" "` (sasonr has no
#' character missing value apart from blank). A logical `NA` fails loud for
#' `sas_fn_lag()` (it may be a number or a text) and is the numeric missing
#' value for `sas_fn_dif()`.
#'
#' @param x A numeric vector (`sas_fn_lag()` also takes character vectors).
#' @param n The lag: a whole number from 1 (LAG, LAG1) up.
#' @param length For character values: their length in bytes. The first
#'   `n` results are blanks of this length (one blank when `NULL`).
#' @param .when `NULL` (the call runs on every row) or a logical vector, one
#'   value per row: the rows where the call runs (only `TRUE` counts).
#' @template fn-at
#' @return A vector of the type of `x`, as long as `x` (or as `.when`).
#' @family SAS operators and values
#' @examples
#' sas_fn_lag(c(1, 2, 3))
#' # NA 1 2
#' sas_fn_lag(c("a", "b"))
#' # " " "a"
#' sas_fn_lag(c("abc", "de "), length = 3)
#' # "   " "abc"
#' sas_fn_dif(c(1, 4, 9, NA, 25))
#' # NA 3 5 NA NA
#' # if x > 1 then y = lag(x);  (y is used only where x > 1)
#' x <- c(1, 2, 0, 3)
#' sas_fn_lag(x, .when = x > 1)
#' # 1 NA 0 2
#' @export
sas_fn_lag <- function(x, n = 1L, length = NULL, .when = NULL, .at = NULL) {
  if (!is.null(.when)) {
    return(lag_on(x, lag_n_arg(n, "sas_fn_lag"), .when, length))
  }
  x <- val_arg(x, "x", "sas_fn_lag")
  n <- lag_n_arg(n, "sas_fn_lag")
  dplyr::lag(x, n, default = lag_start(x, length))
}

# The values a LAG queue starts with: missing, or blanks of the length of
# the character argument (one blank when it is not known).
lag_start <- function(x, length = NULL) {
  if (!is.character(x)) {
    return(NA_real_)
  }
  strrep(" ", if (is.null(length)) 1L else length)
}

#' @rdname sas_fn_lag
#' @export
sas_fn_dif <- function(x, n = 1L, .when = NULL, .at = NULL) {
  if (!is.null(.when)) {
    return(dif_on(x, lag_n_arg(n, "sas_fn_dif"), .when))
  }
  x <- num_arg(x, "x", "sas_fn_dif")
  n <- lag_n_arg(n, "sas_fn_dif")
  dif_value(x, dplyr::lag(x, n, default = NA_real_))
}

# LAG and DIF under a condition (`.when =` of sas_fn_lag()/sas_fn_dif()): the
# queue moves on the rows where `run` is TRUE; the other rows keep `x`.
lag_on <- function(x, n, run, length = NULL) {
  x <- val_arg(x, "x", "sas_fn_lag")
  x <- on_rows(x, run)
  on <- which(rep_len(run %in% TRUE, length(x)))
  if (length(on)) {
    x[on] <- dplyr::lag(x[on], n, default = lag_start(x, length))
  }
  x
}

dif_on <- function(x, n, run) {
  x <- num_arg(x, "x", "sas_fn_dif")
  x <- on_rows(x, run)
  on <- which(rep_len(run %in% TRUE, length(x)))
  if (length(on)) {
    v <- x[on]
    x[on] <- dif_value(v, dplyr::lag(v, n, default = NA_real_))
  }
  x
}

# A constant argument of a LAG/DIF call under IF: one value per row of `run`.
on_rows <- function(x, run) {
  if (length(x) == 1L && length(run) != 1L) rep(x, length(run)) else x
}

lag_n_arg <- function(n, fn) {
  if (!is.numeric(n) || length(n) != 1L || is.na(n) || n < 1 || n != trunc(n)) {
    rlang::abort(
      sprintf("`n` of `%s()` must be one whole number from 1.", fn),
      class = "sasonr_error"
    )
  }
  as.integer(n)
}

# DIF, the one kernel of sas_fn_dif() and of the queue of a DIF call in
# row-by-row code (sas_rt_dif()): the value minus its lagged value.
#   - missing where either is missing, always the ordinary missing value `.`
#     (also for a special missing value), without a missing-value NOTE;
#   - a difference too large for a number is a data error: per value the
#     NOTE "A number has become too large" (at the place `.at` of the call
#     when translated code gives it), the place in the step's
#     "Mathematical operations could not be performed" NOTE, `_ERROR_`, and
#     a missing result.
dif_value <- function(x, lagged, .at = NULL) {
  r <- x - lagged
  if (anyNA(r)) {
    r[is.na(r)] <- NA_real_
  }
  big <- is.infinite(r)
  if (any(big)) {
    note_too_large(.at, sum(big))
    r[big] <- NA_real_
  }
  r
}

# LAG ---------------------------------------------------------------------

#' LAG queue for row-wise (L3) code; one queue per call site
#' @export
#' @keywords internal
sas_rt_lag <- function(state, key, value, n = 1L, length = NULL) {
  q <- state[[key]]
  if (is.null(q)) {
    # character values: blanks of the length of the argument (`length`)
    q <- rep(list(if (is.character(value)) strrep(" ", length %||% 0L) else NA_real_), n)
  }
  state[[key]] <- c(q[-1L], list(value))
  q[[1L]]
}

#' DIF for row-wise code
#' @export
#' @keywords internal
sas_rt_dif <- function(state, key, value, n = 1L, .at = NULL) {
  dif_value(value, sas_rt_lag(state, key, value, n), .at)
}
