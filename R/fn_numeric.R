num_args <- function(...) {
  args <- list(...)
  if (length(args) == 0) {
    return(matrix(numeric(), 0, 0))
  }
  args_matrix(args)
}
#' SAS `IFN(condition, true, false <, missing>)`
#'
#' Numeric value chosen by a condition. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param cond Numeric condition: nonzero and nonmissing is true, 0 is false, missing selects `m`.
#' @param a Numeric value returned when the condition is true.
#' @param b Numeric value returned when the condition is false.
#' @param m Optional numeric value returned when the condition is missing; when omitted, `b` is returned.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_ifn.R
#' @family numeric functions
#' @name sas_fn_ifn
NULL

#' @export
sas_fn_ifn <- function(cond, a, b, m = NULL, .at = NULL) {
  ab <- recycle_n(cond, as.numeric(a), as.numeric(b), if (is.null(m)) NA_real_ else as.numeric(m))
  out <- ifelse(sas_true(ab[[1]]), ab[[2]], ab[[3]])
  if (!is.null(m)) {
    out[is.na(ab[[1]])] <- ab[[4]][is.na(ab[[1]])]
  }
  out
}
#' SAS `CHOOSEN(index, value-1 <, ..., value-n>)`
#'
#' Numeric value selected by index. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param k Numeric index of the value to return. A negative index counts from the end of the list (-1 is the last); 0, missing, or an index beyond the list gives a missing result with a note in the log.
#' @param ... Numeric values to choose from.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_choosen.R
#' @family numeric functions
#' @name sas_fn_choosen
NULL

#' @export
sas_fn_choosen <- function(k, ..., .at = NULL) {
  m <- num_args(...)
  nr <- nrow(m)
  nc <- ncol(m)
  if (nr == 0L) {
    return(numeric())
  }
  j <- floor(rep_len(k, nr))
  out <- rep(NA_real_, nr)
  ok <- !is.na(j) & j != 0 & abs(j) <= nc
  if (any(ok)) {
    idx <- which(ok)
    col <- as.integer(j[idx])
    neg <- col < 0L
    if (any(neg)) {
      col[neg] <- nc + col[neg] + 1L
    }
    out[idx] <- m[idx + (col - 1L) * nr]
  }
  out
}
#' SAS `WHICHN(argument, value-1 <, ..., value-n>)`
#'
#' Index of the first matching numeric value. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value to look up. A missing value gives a missing result.
#' @param ... Numeric values; the result is the index of the first one equal to `x`, or 0.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_whichn.R
#' @family numeric functions
#' @name sas_fn_whichn
NULL

#' @export
sas_fn_whichn <- function(x, ..., .at = NULL) {
  m <- num_args(...)
  nr <- nrow(m)
  if (nr == 0L) {
    return(numeric())
  }
  xx <- rep_len(x, nr)
  out <- rep(0, nr)
  na_x <- is.na(xx)
  if (any(na_x)) {
    out[na_x] <- NA_real_
  }
  todo <- which(!na_x)
  for (j in seq_len(ncol(m))) {
    if (!length(todo)) {
      break
    }
    hit <- m[todo, j] == xx[todo]
    hit[is.na(hit)] <- FALSE
    if (any(hit)) {
      out[todo[hit]] <- as.numeric(j)
      todo <- todo[!hit]
    }
  }
  out
}
# Numeric functions ------------------------------------------------------------

#' SAS `MODZ(dividend, divisor)`
#'
#' Remainder without fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a Numeric dividend; the remainder has its sign. Missing gives missing.
#' @param b Numeric divisor. 0 gives missing with a note in the log. No fuzzing is applied.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_modz.R
#' @family numeric functions
#' @name sas_fn_modz
NULL

#' @export
sas_fn_modz <- function(a, b, .at = NULL) {
  n <- recycled_n(a, b)
  a <- rep_len(as.numeric(a), n)
  b <- rep_len(as.numeric(b), n)
  zero <- !is.na(b) & b == 0
  if (any(zero & !is.na(a))) {
    note_invalid_arg("modz", NULL, .at, list(a, b), zero & !is.na(a))
  }
  mod_domain_check("MODZ", a, b, exact_only = FALSE)
  out <- mod_exact(a, b)
  out[zero] <- NA_real_
  out
}

# Remainder a - b * trunc(a / b) with one rounding (a fused multiply-add).
mod_exact <- function(a, b) {
  q <- trunc(a / b)
  out <- rep(NA_real_, length(a))
  ok <- !is.na(a) & !is.na(b) & b != 0
  out[ok] <- stats_fma(-b[ok], q[ok], a[ok])
  out
}

# Supported domain of MOD and MODZ (registry status partial).  MODZ: the
# arguments lie within 1E-140..1E140 in magnitude and a / b is not an integer
# unless the remainder is exactly 0 (the result is then 0 where the exact
# remainder is a few ulps).  MOD (`exact_only`) additionally needs arguments
# that are multiples of 2^-10 below 2^53 in magnitude (their remainder is exact,
# so the fuzz cannot change it) or a remainder that the fuzz rule sets to 0.
mod_domain_check <- function(fname, a, b, exact_only, fuzz_zero = NULL) {
  ok <- !is.na(a) & !is.na(b) & b != 0
  if (!any(ok)) {
    return(invisible())
  }
  aa <- a[ok]
  bb <- b[ok]
  rng <- function(x) x == 0 | (abs(x) >= 1e-140 & abs(x) <= 1e140)
  bad <- !(rng(aa) & rng(bb))
  qq <- aa / bb
  # the remainder only inside the range (the emulated fma fails loud outside it)
  r <- rep(NA_real_, length(aa))
  r[!bad] <- stats_fma(-bb[!bad], trunc(qq[!bad]), aa[!bad])
  bad <- bad | (!bad & qq == trunc(qq) & r != 0)
  if (exact_only) {
    dy <- function(x) abs(x) < 2^53 & (x * 1024) == trunc(x * 1024)
    fz <- if (is.null(fuzz_zero)) FALSE else fuzz_zero[ok]
    bad <- bad | !(dy(aa) & dy(bb) | fz)
  }
  if (any(bad)) {
    i <- which(bad)[1]
    abort_unsupported(sprintf(
      "%s(%s, %s): outside the supported domain (%s)",
      fname,
      format(aa[i], digits = 17),
      format(bb[i], digits = 17),
      if (exact_only) {
        "arguments that are multiples of 2**-10 below 2**53, or a remainder of 0 after fuzzing"
      } else {
        "magnitudes 1E-140..1E140; a / b not an integer unless the remainder is 0"
      }
    ))
  }
  invisible()
}

# Order statistics (MEDIAN, LARGEST, SMALLEST, PCTL) ---------------------------
#
# The non-missing values of every row of the argument matrix in ascending (or
# descending) order, missing values last: one radix ordering of (row, value)
# for the whole matrix; equal values keep their argument order.
row_sorted <- function(m, decreasing = FALSE) {
  nr <- nrow(m)
  nc <- ncol(m)
  if (!nr || !nc) {
    return(m)
  }
  v <- as.vector(m)
  # sort +0 and -0 as one key value: negating v for a descending sort turns
  # -0 into +0 and would reverse the order of equal signed zeros; the key
  # keeps the sign of the zero that LARGEST(1, -0, 0) picks.
  key <- v
  key[key == 0] <- 0
  o <- collapse::radixorder(rep.int(seq_len(nr), nc), if (decreasing) -key else key, na.last = TRUE)
  matrix(v[o], nr, nc, byrow = TRUE)
}

# The value at position j of every sorted row (missing where j is NA).
row_pick <- function(s, j) {
  out <- rep(NA_real_, nrow(s))
  ok <- which(!is.na(j))
  out[ok] <- s[cbind(ok, j[ok])]
  out
}

# Positions of the result among n sorted values: j1 alone, or the mean of j1
# and j2.  MEDIAN: the middle value, or the mean of the two middle values.
median_pos <- function(n) {
  odd <- n %% 2 == 1
  list(
    j1 = ifelse(n == 0, NA_real_, ifelse(odd, (n + 1) / 2, n / 2)),
    j2 = ifelse(n > 0 & !odd, n / 2 + 1, NA_real_)
  )
}

# PCTL (definition 5): with np = n p / 100 and j its integer part, the value
# j + 1 when np has a fraction (above 1E-12), else the mean of the values j
# and j + 1 (the first value for j = 0, the last for j = n).
pctl_pos <- function(p, n) {
  q <- p / 100
  j1 <- j2 <- rep(NA_real_, length(n))
  ok <- !is.na(q) & n > 0 & q >= 0 & q <= 1
  np <- n * q
  j <- floor(np)
  frac <- ok & np - j > 1e-12
  j1[frac] <- pmin(n[frac], j[frac] + 1)
  rest <- ok & !frac
  lo <- rest & j == 0
  j1[lo] <- 1
  hi <- rest & j >= n
  j1[hi] <- n[hi]
  mid <- which(rest & j > 0 & j < n)
  j1[mid] <- j[mid]
  j2[mid] <- j[mid] + 1
  list(j1 = j1, j2 = j2)
}

# Policy codes (fn_policy.R) of order statistics: "?" where the result is a
# zero picked among zeros of both signs (which zero is returned is not
# established; the mean of two zeros is -0 only when both are -0), "inv" where
# the sum of the two values of a mean overflows in a DATA step (an invalid
# argument), "?" where that overflow is evaluated in a WHERE expression (SAS
# stops there with a floating-point exception, so the value is not computed),
# and, for MEDIAN (`median`), "?" where a value of the mean or the mean is a
# subnormal number.  Only rows that can have such a result are sorted.
os_dom <- function(m, pos, decreasing = FALSE, median = FALSE) {
  nr <- nrow(m)
  out <- rep("ok", nr)
  if (!nr || !ncol(m)) {
    return(out)
  }
  am <- abs(m)
  # no zero, no huge value (and for MEDIAN no tiny value): nothing to check
  sp <- if (median) am < 2^-1020 | am >= 2^1022 else am == 0 | am >= 2^1022
  if (!any(sp, na.rm = TRUE)) {
    return(out)
  }
  isz <- !is.na(m) & m == 0
  neg <- isz & 1 / m < 0
  nneg <- rowSums(neg)
  npos <- rowSums(isz) - nneg
  big <- rowSums(am >= 2^1022, na.rm = TRUE) > 0
  tiny <- if (median) rowSums(m != 0 & am < 2^-1020, na.rm = TRUE) > 0 else FALSE
  rows <- which((nneg > 0 & npos > 0) | big | tiny)
  if (!length(rows)) {
    return(out)
  }
  s <- row_sorted(m[rows, , drop = FALSE], decreasing)
  a <- row_pick(s, pos$j1[rows])
  b <- row_pick(s, pos$j2[rows])
  pair <- !is.na(b)
  nn <- nneg[rows]
  np <- npos[rows]
  sub <- function(x) !is.na(x) & x != 0 & abs(x) < 2^-1022
  r <- (a + b) / 2
  code <- rep("ok", length(rows))
  over <- pair & is.finite(a) & is.finite(b) & is.infinite(a + b)
  code[over] <- if (isTRUE(.fn_state$where)) "?" else "inv"
  zero1 <- !pair & !is.na(a) & a == 0 & nn > 0 & np > 0
  zero2 <- pair & a == 0 & b == 0 & nn >= 2 & np > 0
  code[zero1 | zero2] <- "?"
  if (median) {
    code[pair & (sub(a) | sub(b) | sub(r))] <- "?"
  }
  out[rows] <- code
  out
}

# The result at the positions `pos` of the sorted rows; a mean of two values
# is their sum divided by 2 (one rounding).
os_value <- function(m, pos, decreasing = FALSE) {
  s <- row_sorted(m, decreasing)
  out <- row_pick(s, pos$j1)
  two <- which(!is.na(pos$j2))
  if (length(two)) {
    b <- s[cbind(two, pos$j2[two])]
    out[two] <- (out[two] + b) / 2
  }
  out
}

# DATA step moment functions: the moment kernel (stats_exact.R) with the
# DATA step derivation.  CSS and what follows from it (VAR, STD, STDERR, CV,
# SKEWNESS, KURTOSIS) are supported only for at most 9 non-missing arguments
# of magnitude 0 or 1E-140..1E140: other rows fail loud.  USS (a plain
# sequential sum of squares) has no such limit.  Rows with an argument of
# magnitude 1E300 or more are invalid (fn_policy.R sets them to missing) and
# are not computed.
ds_moments <- function(fname, m, css_based = TRUE) {
  if (!nrow(m) || !ncol(m)) {
    return(stats_moments(matrix(numeric(), 0, 1), "datastep"))
  }
  m[rowSums(abs(m) >= 1e300, na.rm = TRUE) > 0, ] <- NA_real_
  if (css_based) {
    n <- rowSums(!is.na(m))
    big <- which(n > 9)
    if (length(big)) {
      abort_unsupported(sprintf(
        "%s() of %d non-missing values: supported for at most 9",
        toupper(fname),
        n[big[1]]
      ))
    }
    ax <- abs(m[!is.na(m)])
    if (any(ax != 0 & (ax < 1e-140 | ax > 1e140))) {
      abort_unsupported(sprintf(
        "%s() of values beyond 1E140 or below 1E-140 in magnitude (not supported)",
        toupper(fname)
      ))
    }
  }
  stat <- switch(fname, skewness = "skew", kurtosis = "kurt", fname)
  stats_moments(m, "datastep", need = stat)
}

kth <- function(k, m, decreasing) {
  if (!nrow(m)) {
    return(numeric())
  }
  # the k-th value (k truncated) of the sorted non-missing values
  os_value(m, kth_pos(k, m), decreasing)
}
kth_pos <- function(k, m) {
  j <- trunc(rep_len(k, nrow(m)))
  n <- rowSums(!is.na(m))
  j[is.na(j) | j < 1 | j > n] <- NA_real_
  list(j1 = j, j2 = rep(NA_real_, length(j)))
}

#' SAS `FACT(n)`
#'
#' Factorial. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param n Nonnegative integer. Missing gives missing; a result too large to represent gives missing with a note in the log.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_fact.R
#' @family numeric functions
#' @name sas_fn_fact
NULL

#' @export
sas_fn_fact <- function(n, .at = NULL) {
  bad <- !is.na(n) & (n < 0 | n != trunc(n) | n > 170)
  out <- suppressWarnings(factorial(n))
  out[bad] <- NA_real_
  out
}
#' SAS `COMB(n, r)`
#'
#' Number of combinations. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param n Total number of elements, a nonnegative integer. Missing gives missing.
#' @param r Number of chosen elements, an integer from 0 to `n`. Missing gives missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_comb.R
#' @family numeric functions
#' @name sas_fn_comb
NULL

#' @export
sas_fn_comb <- function(n, r, .at = NULL) {
  out <- choose(n, r)
  out[
    is.na(n) | is.na(r) | r > n | r < 0 | n < 0 | n >= 2^53 | r >= 2^53 | is.infinite(out)
  ] <- NA_real_
  out
}
#' SAS `PERM(n <, r>)`
#'
#' Number of permutations. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param n Total number of elements, a nonnegative integer. Missing gives missing.
#' @param r Optional number of elements arranged, an integer from 0 to `n`; when omitted the result is n!.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_perm.R
#' @family numeric functions
#' @name sas_fn_perm
NULL

#' @export
sas_fn_perm <- function(n, r = NULL, .at = NULL) {
  if (is.null(r)) factorial(n) else factorial(n) / factorial(n - r)
}
#' SAS `GAMMA(argument)`
#'
#' Gamma function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value; must not be 0 or a negative integer (poles), which give missing with a note in the log. Missing gives missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_gamma.R
#' @family numeric functions
#' @name sas_fn_gamma
NULL

#' @export
sas_fn_gamma <- function(x, .at = NULL) {
  bad <- !is.na(x) & x <= 0 & x == trunc(x)
  out <- suppressWarnings(gamma(x))
  # negative arguments by the reflection formula
  neg <- !is.na(x) & x < 0 & !bad
  if (any(neg)) {
    out[neg] <- pi / (sin(pi * x[neg]) * suppressWarnings(gamma(1 - x[neg])))
  }
  out[bad | is.infinite(out)] <- NA_real_
  out
}
#' SAS `LGAMMA(argument)`
#'
#' Natural logarithm of the gamma function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Positive numeric value. Missing gives missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_lgamma.R
#' @family numeric functions
#' @name sas_fn_lgamma
NULL

#' @export
sas_fn_lgamma <- function(x, .at = NULL) {
  # The last digits of LGAMMA are supported for the integers up to 100, 0.5
  # and the extremes (at most 1E-300, at least 1E300); other positive
  # arguments fail loud
  unk <- which(
    !is.na(x) &
      x > 0 &
      !(x == trunc(x) & x <= 100) &
      x != 0.5 &
      x > 1e-300 &
      x < 1e300
  )
  if (length(unk)) {
    abort_unsupported(sprintf(
      "LGAMMA(%s): the last digits of LGAMMA for this argument are not known",
      format(x[unk[1]], digits = 17)
    ))
  }
  lgamma(x)
}
#' SAS `BETA(a, b)`
#'
#' Beta function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a First shape parameter, a positive number. Missing gives missing.
#' @param b Second shape parameter, a positive number. Missing gives missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_beta.R
#' @family numeric functions
#' @name sas_fn_beta
NULL

#' @export
sas_fn_beta <- function(a, b, .at = NULL) beta(a, b)
#' SAS `GCD(x-1 <, ..., x-n>)`
#'
#' Greatest common divisor. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Integer values. Any missing argument gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_gcd.R
#' @family numeric functions
#' @name sas_fn_gcd
NULL

#' @export
sas_fn_gcd <- function(..., .at = NULL) {
  m <- num_args(...)
  nr <- nrow(m)
  if (nr == 0L) {
    return(numeric())
  }
  out <- rep(NA_real_, nr)
  ok <- which(rowSums(is.na(m) | abs(m) >= 2^53) == 0L)
  if (!length(ok)) {
    return(out)
  }
  # a single argument is returned truncated, with its sign
  a <- trunc(m[ok, 1L])
  if (ncol(m) > 1L) {
    a <- abs(a)
    for (j in 2L:ncol(m)) {
      b <- abs(trunc(m[ok, j]))
      nz <- which(b != 0)
      while (length(nz)) {
        aa <- a[nz]
        bb <- b[nz]
        a[nz] <- bb
        b[nz] <- aa %% bb
        nz <- nz[b[nz] != 0]
      }
    }
  }
  out[ok] <- a
  out
}
#' SAS `LCM(x-1 <, ..., x-n>)`
#'
#' Least common multiple. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Integer values. Any missing argument gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_lcm.R
#' @family numeric functions
#' @name sas_fn_lcm
NULL

#' @export
sas_fn_lcm <- function(..., .at = NULL) {
  m <- num_args(...)
  nr <- nrow(m)
  if (nr == 0L) {
    return(numeric())
  }
  out <- rep(NA_real_, nr)
  ok <- which(rowSums(is.na(m) | abs(m) >= 2^53) == 0L)
  if (!length(ok)) {
    return(out)
  }
  # a single argument is returned truncated, with its sign
  acc <- trunc(m[ok, 1L])
  if (ncol(m) > 1L) {
    acc <- abs(acc)
    for (j in 2L:ncol(m)) {
      b <- abs(trunc(m[ok, j]))
      z <- acc == 0 | b == 0
      if (any(z)) {
        acc[z] <- 0
      }
      pos <- which(!z & is.finite(acc))
      if (length(pos)) {
        ga <- acc[pos]
        gb <- b[pos]
        nz <- seq_along(pos)
        while (length(nz)) {
          aa <- ga[nz]
          bb <- gb[nz]
          ga[nz] <- bb
          gb[nz] <- aa %% bb
          nz <- nz[gb[nz] != 0]
        }
        acc[pos] <- (acc[pos] / ga) * b[pos]
      }
    }
  }
  acc[!is.finite(acc) | acc > 2^53] <- NA_real_
  out[ok] <- acc
  out
}
#' SAS `DIVIDE(x, y)`
#'
#' Division that returns special missing values for division by zero. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a Numeric dividend (SAS x). Missing gives missing.
#' @param b Numeric divisor (SAS y). Division by 0 gives the special missing value .I for a positive dividend, .M for a negative one, and . for 0/0, without a log note.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_divide.R
#' @family numeric functions
#' @name sas_fn_divide
NULL

#' @export
sas_fn_divide <- function(a, b, .at = NULL) {
  ab <- recycle_n(as.numeric(a), as.numeric(b))
  out <- ab[[1]] / ab[[2]]
  # x/0 and overflow: .I (positive) or .M (negative); 0/0: .
  # division by zero: the sign of the numerator only (1/-0 is .I)
  z0 <- !is.na(ab[[2]]) & ab[[2]] == 0 & !is.na(ab[[1]]) & ab[[1]] != 0
  out[z0] <- ifelse(ab[[1]][z0] > 0, Inf, -Inf)
  out[!is.na(out) & out == Inf] <- sas_na(".I")
  out[!is.na(out) & out == -Inf] <- sas_na(".M")
  z <- !is.na(ab[[2]]) & ab[[2]] == 0
  out[z & !is.na(ab[[1]]) & ab[[1]] == 0] <- NA_real_
  # a missing numerator is passed through (special missing values kept); a missing denominator gives .
  na <- is.na(ab[[1]])
  out[na] <- ab[[1]][na]
  out[!na & is.na(ab[[2]])] <- ab[[2]][!na & is.na(ab[[2]])]
  out
}

trig <- function(f, name, dom = NULL) {
  force(f)
  force(dom)
  function(x, .at = NULL) {
    bad <- if (is.null(dom)) rep(FALSE, length(x)) else !is.na(x) & !rlang::exec(dom, x)
    out <- suppressWarnings(f(x))
    out[bad] <- NA_real_
    out
  }
}
#' SAS `SIN(argument)`
#'
#' Sine. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value in radians. A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_sin.R
#' @family numeric functions
#' @name sas_fn_sin
NULL

#' @export
sas_fn_sin <- trig(sin, "sin")
#' SAS `COS(argument)`
#'
#' Cosine. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value in radians. A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_cos.R
#' @family numeric functions
#' @name sas_fn_cos
NULL

#' @export
sas_fn_cos <- trig(cos, "cos")
#' SAS `TAN(argument)`
#'
#' Tangent. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value in radians. A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_tan.R
#' @family numeric functions
#' @name sas_fn_tan
NULL

#' @export
sas_fn_tan <- trig(tan, "tan")
#' SAS `ARSIN(argument)`
#'
#' Arcsine. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value in from -1 to 1. Values outside the domain give a missing result with a note in the log; missing gives missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_arsin.R
#' @family numeric functions
#' @name sas_fn_arsin
NULL

#' @export
sas_fn_arsin <- trig(asin, "arsin", function(x) abs(x) <= 1)
#' SAS `ARCOS(argument)`
#'
#' Arccosine. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value in from -1 to 1. Values outside the domain give a missing result with a note in the log; missing gives missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_arcos.R
#' @family numeric functions
#' @name sas_fn_arcos
NULL

#' @export
sas_fn_arcos <- trig(acos, "arcos", function(x) abs(x) <= 1)
#' SAS `ATAN(argument)`
#'
#' Arctangent. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value (any real number). A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_atan.R
#' @family numeric functions
#' @name sas_fn_atan
NULL

#' @export
sas_fn_atan <- trig(atan, "atan")
#' SAS `ATAN2(argument-1, argument-2)`
#'
#' Arctangent of the quotient of two arguments. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param y Numeric y coordinate (SAS argument-1). A missing value gives a missing result.
#' @param x Numeric x coordinate (SAS argument-2); the signs of `y` and `x` select the quadrant of the angle in (-pi, pi]. A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_atan2.R
#' @family numeric functions
#' @name sas_fn_atan2
NULL

#' @export
sas_fn_atan2 <- function(y, x, .at = NULL) atan2(y, x)
#' SAS `SINH(argument)`
#'
#' Hyperbolic sine. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value (any real number). A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_sinh.R
#' @family numeric functions
#' @name sas_fn_sinh
NULL

#' @export
sas_fn_sinh <- trig(sinh, "sinh")
#' SAS `COSH(argument)`
#'
#' Hyperbolic cosine. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value (any real number). A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_cosh.R
#' @family numeric functions
#' @name sas_fn_cosh
NULL

#' @export
sas_fn_cosh <- trig(cosh, "cosh")
#' SAS `TANH(argument)`
#'
#' Hyperbolic tangent. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value (any real number). A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_tanh.R
#' @family numeric functions
#' @name sas_fn_tanh
NULL

#' @export
sas_fn_tanh <- trig(tanh, "tanh")
#' SAS `LOGBETA(a, b)`
#'
#' Logarithm of the beta function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a First shape parameter, a positive number. Missing gives missing.
#' @param b Second shape parameter, a positive number. Missing gives missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_logbeta.R
#' @family numeric functions
#' @name sas_fn_logbeta
NULL

#' @export
sas_fn_logbeta <- function(a, b, .at = NULL) lbeta(a, b)

#' SAS `CONSTANT(constant <, parameter>)`
#'
#' Mathematical and machine constants. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param name Character name of the constant, not case sensitive: 'PI', 'E', 'EULER', 'BIG', 'LOGBIG', 'SQRTBIG', 'SMALL', 'LOGSMALL', 'SQRTSMALL', 'MACEPS', 'LOGMACEPS', 'SQRTMACEPS' or 'EXACTINT'.
#' @param p Optional numeric parameter, used only by 'EXACTINT': the number of bytes (integer from 3 to 8); without it 'EXACTINT' refers to 8 bytes.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_constant.R
#' @family numeric functions
#' @name sas_fn_constant
NULL

#' @export
sas_fn_constant <- function(name, p = NULL, .at = NULL) {
  ab <- recycle_n(
    tolower(strip_both(auto_num_to_chr(name))),
    if (is.null(p)) NA_real_ else as.numeric(p)
  )
  vapply(
    seq_along(ab[[1]]),
    function(i) {
      nm <- ab[[1]][i]
      pp <- ab[[2]][i]
      if (nm == "exactint" && !is.null(p) && !is.na(pp)) {
        # EXACTINT(n): largest integer stored exactly in n bytes (3 to 8)
        if (is.na(pp) || pp != trunc(pp) || pp < 2 || pp > 8) {
          # an ERROR is written, the result is missing and the step continues (fn_policy counts the place)
          if (!is.na(pp)) {
            .fn_sink$event("fn.constant_exactint_arg2")
          }
          return(NA_real_)
        }
        return(2^(8 * pp - 11))
      }
      if (
        !is.null(p) &&
          !is.na(pp) &&
          nm %in%
            c(
              "big",
              "e",
              "euler",
              "logbig",
              "logmaceps",
              "logsmall",
              "maceps",
              "pi",
              "small",
              "sqrtbig",
              "sqrtmaceps",
              "sqrtsmall"
            )
      ) {
        return(NA_real_) # a parameter for another constant: invalid (fn_policy)
      }
      switch(
        nm,
        pi = pi,
        e = exp(1),
        euler = 0.577215664901532860606512,
        big = .Machine$double.xmax,
        logbig = log(.Machine$double.xmax),
        sqrtbig = sqrt(.Machine$double.xmax),
        # LOGSMALL: SAS 9.4 value (hex C0862336F49C3C4F), not log(SMALL)
        small = .Machine$double.xmin,
        logsmall = -708.40183374461219,
        sqrtsmall = sqrt(.Machine$double.xmin),
        maceps = .Machine$double.eps,
        logmaceps = log(.Machine$double.eps),
        sqrtmaceps = sqrt(.Machine$double.eps),
        exactint = 2^53,
        if (nm %in% c("bigrecip", "golden", "logbigrecip", "logsmallrecip", "smallrecip")) {
          abort_unsupported(paste0("CONSTANT('", nm, "')"))
        } else {
          .fn_sink$event("fn.constant_name")
          NA_real_
        }
      )
    },
    0
  )
}

# Noncentral t distribution function.  R's pnt() stops at an absolute error of
# about 1e-13 (pt(-40, 100, 5) is 2.3e-13 where the true value is 7.5e-88, and
# pt(-1000, 100, 5) equals pt(-1e6, 1000, 5)), so the function is computed here
# instead.  The method follows Boost.Math's `non_central_t`
# (Boost Software License 1.0; see inst/COPYRIGHTS):
#   t >= 0, nc >= 0:  P = Phi(-nc) + S/2, where S is the noncentral beta
#                     distribution function plus a Poisson-weighted correction
#                     series (no cancellation: every term is positive);
#   t < 0,  nc > 0:   P = E[Phi(t s - nc)] with s = sqrt(chi2_df / df), which is
#                     the small tail; it is integrated in w = log s (Simpson on
#                     a window 50 nats below the mode of the log integrand), so
#                     the s^(df-1) singularity at 0 disappears for df < 1 and
#                     the result keeps its relative accuracy far from 1.
# Every other sign combination follows from P(T <= t; nc) = 1 - P(T <= -t; -nc).
# The accuracy is established for t = -40..40, df = 0.5..1E10 and nc = 0..5.
pnt_cdf <- function(t, v, nc) {
  if (is.na(t) || is.na(v) || is.na(nc) || v <= 0) {
    return(NA_real_)
  }
  if (nc == 0) {
    # Central t through the incomplete beta: R's pt() loses up to ~2000 ulp
    # for large df (pt(-0.5, 10000) for example).
    y <- v / (v + t * t)
    iy <- stats::pbeta(y, v / 2, 0.5)
    return(if (t < 0) 0.5 * iy else 1 - 0.5 * iy)
  }
  if (is.infinite(t)) {
    return(if (t > 0) 1 else 0)
  }
  if (t == 0) {
    return(stats::pnorm(-nc))
  }
  if (t > 0) {
    if (nc > 0) {
      return(pnt_series(t, v, nc))
    }
    return(1 - pnt_tail(-t, v, -nc))
  }
  if (nc > 0) {
    return(pnt_tail(t, v, nc))
  }
  1 - pnt_series(-t, v, -nc)
}

# Noncentral beta distribution function as a Poisson mixture, plus the
# correction series for the t case; both summed in log space.
pnt_series <- function(t, v, d) {
  x <- t^2 / (v + t^2)
  d2 <- d^2 / 2
  k <- 0:ceiling(d2 + 12 * sqrt(d2) + 40)
  # pbeta() reports underflow to -Inf for large v and x close to 1; the term is
  # negligible there, so the warnings are noise.
  linit <- suppressWarnings(
    stats::dpois(k, d2, log = TRUE) +
      stats::pbeta(x, 0.5 + k, v / 2, log.p = TRUE)
  )
  m1 <- max(linit)
  init <- exp(m1) * sum(exp(linit - m1))
  lpois <- k * log(d2) - d2 - lgamma(k + 1.5) + log(d / sqrt(2))
  lterm <- suppressWarnings(lpois + stats::pbeta(x, k + 1, v / 2, log.p = TRUE))
  m2 <- max(lterm)
  s <- exp(m2) * sum(exp(lterm - m2))
  stats::pnorm(-d) + (init + s) / 2
}

# log Phi(z).  R's pnorm(log.p = TRUE) is only absolute-accurate in the log:
# at z = -200 it is off by 1.8e-12, which becomes a relative error of 1.8e-12
# after exp() - enough to spoil the far tail.  The Mills-ratio asymptotic
# series below matches a 256-bit reference to the last bit from about z = -10.
log_pnorm <- function(z) {
  out <- numeric(length(z))
  far <- !is.na(z) & z < -8
  if (any(far)) {
    out[far] <- log_pnorm_neg(-z[far])
  }
  if (any(!far)) {
    out[!far] <- stats::pnorm(z[!far], log.p = TRUE)
  }
  out
}

# log Phi(-x) for x > 0: -x^2/2 - log(x) - log(2*pi)/2 + log(1 - 1/x^2 + 3/x^4 - ...),
# truncated where the terms stop shrinking (the smallest term bounds the error).
log_pnorm_neg <- function(x) {
  x2 <- x * x
  s <- numeric(length(x))
  term <- -1 / x2
  best <- abs(term)
  k <- 1L
  repeat {
    s <- s + term
    k <- k + 1L
    term <- term * (-(2 * k - 1)) / x2
    if (all(abs(term) >= best) || k > 200L) {
      break
    }
    best <- pmin(best, abs(term))
  }
  -x2 / 2 - log(x) - 0.5 * log(2 * pi) + log1p(s)
}

# log Phi(z) - log Phi(z0), for z < z0 < -8: every piece is written as a
# difference of O(1) quantities, because the two logs themselves are large
# (about -200) and their difference computed directly would lose 1e-14.
log_pnorm_diff <- function(dz, zsum, z0) {
  # dz = z - z0, zsum = z + z0, both formed exactly by the caller
  -(dz * zsum) / 2 - log1p(dz / z0) + log1p((mills_corr(z0 + dz) - mills_corr(z0)) / mills_corr(z0))
}

# 1 - 1/x^2 + 3/x^4 - 15/x^6 + ... (the Mills-ratio correction)
mills_corr <- function(x) {
  x2 <- x * x
  s <- 0
  term <- -1 / x2
  best <- abs(term)
  k <- 1L
  repeat {
    s <- s + term
    k <- k + 1L
    term <- term * (-(2 * k - 1)) / x2
    if (abs(term) >= best || k > 200L) {
      break
    }
    best <- min(best, abs(term))
  }
  1 + s
}

# Gauss-Legendre nodes and weights for the composite rule in pnt_tail().
# Generated here (Newton's method on the Legendre polynomials) rather than
# transcribed, so the numbers cannot be mistyped; 16 nodes integrate every
# polynomial of degree 31 exactly, which is enough for a panel that spans a few
# local scales of a smooth integrand.  Top-level so the work is done once when
# the package is built, not on every call.
.pnt_gl <- local({
  n <- 16L
  x <- cos(pi * (seq_len(n) - 0.25) / (n + 0.5)) # asymptotic roots as start values
  for (it in 1:100) {
    p0 <- 1
    p1 <- x
    for (j in 2:n) {
      p2 <- ((2 * j - 1) * x * p1 - (j - 1) * p0) / j
      p0 <- p1
      p1 <- p2
    }
    dx <- p1 / (n * (x * p1 - p0) / (x * x - 1))
    x <- x - dx
    if (max(abs(dx)) < 1e-16) break
  }
  p0 <- 1
  p1 <- x
  for (j in 2:n) {
    p2 <- ((2 * j - 1) * x * p1 - (j - 1) * p0) / j
    p0 <- p1
    p1 <- p2
  }
  dp <- n * (x * p1 - p0) / (x * x - 1)
  list(x = x, w = 2 / ((1 - x * x) * dp * dp))
})
# multiplicative grids used by pnt_tail(): .pnt_m nodes per search round,
# fractions (0..1) for the geometric scan, and doubling factors for the
# search for the point where F(s) = 1
.pnt_m <- 10L
.pnt_w <- (0:(.pnt_m - 1L)) / (.pnt_m - 1L)
.pnt_k <- 0:20

# P(T <= t) for t < 0, d > 0, by parts:
#
#   P = E[Phi(t S - d)] = |t| * Integral_0^inf  F(s) * phi(t s - d) ds,
#   F(s) = P(S <= s) = pgamma(v s^2 / 2, v/2)
#
# The density of S = sqrt(chi2_v / v) needs exp() of a large negative number
# (about -120 at the mode), which quantises the result at ulp(120) ~ 3e-14;
# pgamma() and dnorm() both return small probabilities with full relative
# accuracy, so the by-parts integrand keeps its last bits.
#
# The integrand is a rising factor F(s) times a falling one phi(|t| s + d), so
# it is unimodal, but its scale changes by many orders of magnitude with
# (t, v, d): for large v the chi-square factor turns over inside a window of
# width 1/sqrt(2v) around s = 1, while the normal factor falls off over
# 1/|t|.  A uniform Simpson rule therefore needs ~10^4 nodes (the previous
# version used 12002 and cost 3.5 ms per point), and a uniform Gauss rule
# misses the mode completely - in an earlier version Gauss-Legendre with 120-300
# evenly spaced nodes gave only ~1e-7 relative.  So the panels below are graded
# geometrically *in the distance from the mode*, whose local width is
# min(s/sqrt(v), 1/(|t|(|t| s + d))) (the chi-square and normal curvatures),
# and 16-node Gauss rules on those panels reach machine precision with ~250
# nodes: median 1 ulp, p90 3 ulp, max 14 ulp against a 32001-node Simpson
# reference on tail points where that reference is itself converged (the old
# 12002-node rule was 0-115 ulp away from it).
# Beyond the first s with P(S > s) < 1e-19 the chi-square factor is 1 to double
# precision, so that part is not integrated at all: it is exactly
# Phi(-(|t| s + d)).  That is what removes the long, slowly decaying normal
# tail, whose panels were the accuracy bottleneck of an earlier attempt.  The
# result is at least as accurate as the 12002-node rule, at 0.38 instead of
# 3.5 ms per point.
pnt_tail <- function(t, v, d) {
  at <- abs(t)
  al <- v / 2
  # 1. mode of the integrand, by multiplicative scan + three halvings of the
  #    bracket (the mode can be far too narrow for a fixed grid to hit: for
  #    v = 1e10 it is a corner of width 1e-5 relative)
  # sA solves |t|(|t| s + d) = v/s, i.e. the mode when F is still ~ s^v
  sA <- (sqrt(d * d + 4 * v) - d) / (2 * at)
  a <- min(sA, 1) / 4
  b <- max(sA, 1) * 4
  g <- a * (b / a)^.pnt_w
  fv <- at * stats::pgamma(v * g * g / 2, al) * stats::dnorm(t * g - d)
  for (st in 1:3) {
    i <- which.max(fv)
    a <- g[max(1, i - 1L)]
    b <- g[min(.pnt_m, i + 1L)]
    g <- a * (b / a)^.pnt_w
    fv <- at * stats::pgamma(v * g * g / 2, al) * stats::dnorm(t * g - d)
  }
  sp <- g[which.max(fv)]
  if (!is.finite(sp) || sp <= 0) {
    return(0)
  }
  # 2. local width of the mode in s, converted to the u = sqrt(s) variable:
  #    min(chi-square curvature, normal curvature)
  ws <- min(sp / sqrt(v), 1 / (at * (at * sp + d)))
  us <- sqrt(sp)
  wu <- ws / (2 * us)
  if (!is.finite(wu) || wu <= 0) {
    wu <- us / 64
  }
  # 3. where F(s) = 1 to double precision: above it the integrand is exactly
  #    |t| phi(|t| s + d), and that tail is Phi(-(|t| s + d)) in closed form
  sc <- sp * 2^.pnt_k
  up <- stats::pgamma(al * sc * sc, al, lower.tail = FALSE)
  hit <- which(up < 1e-19 | at * sc + d > 40)
  sb <- if (length(hit)) sc[hit[1L]] else Inf
  pright <- if (is.infinite(sb)) 0 else stats::pnorm(-(at * sb + d))
  ub <- if (is.infinite(sb)) sqrt(max(0, (40 - d) / at)) else sqrt(sb)
  if (!is.finite(ub) || ub <= 0) {
    return(pright)
  }
  # 4. panels: geometric in the distance from the mode on both sides (ratio 2
  #    near the mode, 4 further out, where the integrand is a plain normal tail)
  off <- c(2^(-2:6), 2^6 * 4^(1:16))
  b <- sort(unique(c(0, us - wu * off, us, us + wu * off, ub)))
  b <- b[b >= 0 & b <= ub]
  if (length(b) < 2L) {
    return(pright)
  }
  # The leftmost panel touches s = 0, where F(s) ~ s^v; in u that is the
  # algebraic u^(2v+1), which a fixed-order Gauss rule cannot integrate to
  # machine precision when v is small (one panel left ~1e-12 relative error at
  # v ~ 1).  Subdividing that panel geometrically removes it - the panels that
  # no longer touch 0 are analytic - but the region is empty (F = 0) whenever v
  # is large, so it is only subdivided when the integrand there is visible.
  X <- b[2L]
  gX <- at * stats::pgamma(v * X^4 / 2, al) * stats::dnorm(t * X^2 - d)
  if (gX > 1e-18 * max(fv)) {
    b <- sort(unique(c(b, X / 2^(1:6))))
    b <- b[b >= 0 & b <= ub]
  }
  # substitute s = u^2: for v < 2 the integrand behaves like s^v at 0, which
  # becomes u^(2v+1) and is smooth there.  One pgamma/dnorm call for all nodes
  # (about 6x faster than a vapply loop, with identical results).
  mid <- (b[-1L] + b[-length(b)]) / 2
  hw <- (b[-1L] - b[-length(b)]) / 2
  u <- as.vector(outer(hw, .pnt_gl$x) + mid)
  s <- u * u
  gv <- at * stats::pgamma(v * s * s / 2, al) * stats::dnorm(t * s - d) * 2 * u
  pright + sum(as.vector(outer(hw, .pnt_gl$w)) * gv)
}
# Noncentral F distribution function as the Poisson mixture of regularized
# incomplete beta functions, summed outwards from the largest Poisson weight
# (R's pnbeta() stops at an absolute error of 1e-9).
pnf_series <- function(x, n, d, nc) {
  if (anyNA(c(x, n, d, nc)) || n <= 0 || d <= 0 || nc < 0) {
    return(NA_real_)
  }
  if (x <= 0) {
    return(0)
  }
  y <- n * x / (n * x + d)
  lam <- nc / 2
  # the series walks outwards from the Poisson mode one term at a time: for a
  # mode beyond 1e6 (or j + 1 == j) it cannot be summed term by term
  if (lam > 1e6) {
    abort_unsupported("noncentral F distribution with a noncentrality above 2e6")
  }
  term <- function(j) {
    exp(stats::dpois(j, lam, log = TRUE) + stats::pbeta(y, n / 2 + j, d / 2, log.p = TRUE))
  }
  j0 <- floor(lam)
  tot <- term(j0)
  # `<=`: when every term underflows to 0 the sum stays 0 and `<` never holds
  j <- j0 + 1
  repeat {
    t <- term(j)
    tot <- tot + t
    if (t <= 1e-20 * tot && stats::dpois(j, lam) < 1e-20) {
      break
    }
    j <- j + 1
    if (j - j0 > 1e7) {
      abort_unsupported(
        "noncentral F distribution: the series does not converge for these arguments"
      )
    }
  }
  j <- j0 - 1
  while (j >= 0) {
    t <- term(j)
    tot <- tot + t
    if (t <= 1e-20 * tot) {
      break
    }
    j <- j - 1
  }
  min(tot, 1)
}

qnf_series <- function(p, n, d, nc) {
  if (anyNA(c(p, n, d, nc)) || p < 0 || p > 1) {
    return(NA_real_)
  }
  if (p == 0) {
    return(0)
  }
  if (p == 1) {
    return(Inf)
  }
  x0 <- suppressWarnings(stats::qf(p, n, d, nc))
  lo <- x0 * (1 - 1e-6)
  hi <- x0 * (1 + 1e-6)
  # bracket the quantile; each side gets at most 2100 halvings / doublings
  # (the double range), after that the arguments are outside what is implemented
  for (k in 0:2100) {
    if (k == 2100) {
      abort_unsupported("noncentral F quantile: no bracket found for these arguments")
    }
    if (!(pnf_series(lo, n, d, nc) > p)) {
      break
    }
    lo <- lo / 2
  }
  for (k in 0:2100) {
    if (k == 2100 || !is.finite(hi)) {
      abort_unsupported("noncentral F quantile: no bracket found for these arguments")
    }
    if (!(pnf_series(hi, n, d, nc) < p)) {
      break
    }
    hi <- hi * 2
  }
  for (k in 1:200) {
    mid <- (lo + hi) / 2
    if (mid <= lo || mid >= hi) {
      break
    }
    if (pnf_series(mid, n, d, nc) < p) lo <- mid else hi <- mid
  }
  (lo + hi) / 2
}
# The arguments for which the FINV quantile is known to be a value: FINV
# gives a missing value ("Invalid argument") in parts of the far lower tail,
# for small degrees of freedom and for p from 0.999999 on; the lower-tail
# limit depends on all arguments. Outside these bounds the result
# is not determined; finv_impl() gives NaN there, so that the call fails loud
# also with sasonr.strict = FALSE.
finv_known <- function(p, n, d, nc) {
  nc[is.na(nc)] <- 0
  is.na(p) |
    is.na(n) |
    is.na(d) |
    (p >= 1e-9 & p < 0.999999 & n >= 0.5 & n <= 1e5 & d >= 1 & d <= 1e6 & nc <= 500)
}

# the distribution names (prefixes of these are not decided here: fail loud)
sas_dist_names <- c(
  "bernoulli",
  "beta",
  "binomial",
  "cauchy",
  "chisquare",
  "exponential",
  "f",
  "gamma",
  "gaussian",
  "geometric",
  "genpoisson",
  "hypergeometric",
  "igauss",
  "laplace",
  "logistic",
  "lognormal",
  "negb",
  "negbinomial",
  "normal",
  "pareto",
  "poisson",
  "t",
  "tweedie",
  "uniform",
  "wald",
  "weibull"
)
sas_dist_known <- function(d) {
  nzchar(d) && any(startsWith(sas_dist_names, d) | startsWith(d, sas_dist_names))
}

dist_fun <- function(kind, dist, x, args) {
  d <- tolower(strip_both(dist))
  a <- function(k, default) if (length(args) >= k) args[[k]] else default
  nc <- function(k) if (length(args) >= k) args[[k]] else NULL
  # a normal standard deviation (or another scale) that is not positive is invalid
  pos <- function(v) if (is.null(v)) v else ifelse(!is.na(v) & v <= 0, NaN, v)
  f <- switch(
    d,
    normal = ,
    gauss = ,
    gaussian = list(
      p = stats::pnorm,
      d = stats::dnorm,
      q = stats::qnorm,
      a = list(a(1, 0), pos(a(2, 1)))
    ),
    t = list(p = stats::pt, d = stats::dt, q = stats::qt, a = list(a(1, NULL), nc(2))),
    chisq = ,
    chisquare = list(
      p = stats::pchisq,
      d = stats::dchisq,
      q = stats::qchisq,
      a = list(a(1, NULL), nc(2))
    ),
    f = list(p = stats::pf, d = stats::df, q = stats::qf, a = list(a(1, NULL), a(2, NULL), nc(3))),
    binomial = ,
    binom = list(
      p = stats::pbinom,
      d = stats::dbinom,
      q = stats::qbinom,
      a = list(a(2, NULL), a(1, NULL)),
      discrete = TRUE
    ),
    poisson = list(
      p = stats::ppois,
      d = stats::dpois,
      q = stats::qpois,
      a = list(a(1, NULL)),
      discrete = TRUE
    ),
    uniform = list(
      p = stats::punif,
      d = stats::dunif,
      q = stats::qunif,
      a = list(a(1, 0), a(2, 1))
    ),
    exponential = ,
    expo = list(p = stats::pexp, d = stats::dexp, q = stats::qexp, a = list(1 / pos(a(1, 1)))),
    beta = list(
      p = stats::pbeta,
      d = stats::dbeta,
      q = stats::qbeta,
      a = list(a(1, NULL), a(2, NULL))
    ),
    gamma = list(
      p = stats::pgamma,
      d = stats::dgamma,
      q = stats::qgamma,
      a = list(a(1, NULL), 1 / pos(a(2, 1)))
    ),
    lognormal = list(
      p = stats::plnorm,
      d = stats::dlnorm,
      q = stats::qlnorm,
      a = list(a(1, 0), pos(a(2, 1)))
    ),
    if (sas_dist_known(d)) {
      abort_unsupported(paste0("distribution '", dist, "'"))
    } else {
      list(blank = TRUE)
    }
  )
  if (isTRUE(f$blank)) {
    # not a SAS distribution: ERROR, missing result (the step continues; fn_policy counts the place)
    .fn_sink$event("fn.dist_first_arg", fn = toupper(kind))
    return(rep(NaN, length(x)))
  }
  if (kind == "quantile" && d %in% c("t") && any(!is.na(x) & x == 0.5)) {
    abort_unsupported("QUANTILE('T', 0.5, ...) (not supported)")
  }
  fa <- Filter(Negate(is.null), f$a)
  # log(0) is written as -SQRT(BIG) in LOGPDF/LOGCDF/LOGSDF
  logz <- function(v) ifelse(!is.na(v) & v == -Inf, -sqrt(.Machine$double.xmax), v)
  out <- suppressWarnings(switch(
    kind,
    cdf = rlang::exec(f$p, x, !!!fa),
    sdf = rlang::exec(f$p, x, !!!fa, lower.tail = FALSE),
    pdf = rlang::exec(f$d, x, !!!fa),
    quantile = rlang::exec(f$q, x, !!!fa),
    logpdf = logz(rlang::exec(f$d, x, !!!fa, log = TRUE)),
    logcdf = logz(rlang::exec(f$p, x, !!!fa, log.p = TRUE)),
    logsdf = logz(rlang::exec(f$p, x, !!!fa, lower.tail = FALSE, log.p = TRUE))
  ))
  # discrete distributions: p = 0 and p = 1 are valid quantiles; continuous ones: invalid
  if (kind == "quantile" && !isTRUE(f$discrete)) {
    out[!is.na(x) & (x <= 0 | x >= 1)] <- NaN
  }
  out
}

# dist_fun() row by row of the distribution name: one call for each name the
# rows hold (one call when every row names the same distribution); a missing
# name gives a missing result.
dist_rows <- function(kind, dist, x, args) {
  if (length(dist) <= 1L || length(unique(dist)) == 1L) {
    if (length(dist) && !is.na(dist[1])) {
      return(dist_fun(kind, dist[1], x, args))
    }
  }
  n <- if (length(dist) && length(x)) max(length(dist), length(x), lengths(args)) else 0L
  out <- rep(NA_real_, n)
  key <- rep_len(tolower(strip_both(dist)), n)
  x <- rep_len(x, n)
  args <- lapply(args, function(a) if (length(a) <= 1L) a else rep_len(a, n))
  for (u in unique(key[!is.na(key)])) {
    i <- which(key == u)
    sub <- lapply(args, function(a) if (length(a) <= 1L) a else a[i])
    out[i] <- dist_fun(kind, rep_len(dist, n)[i[1]], x[i], sub)
  }
  out
}

# Numeric functions -------------------------------------------------------

args_matrix <- function(args) {
  args <- lapply(args, as.numeric)
  n <- max(lengths(args))
  matrix(unlist(lapply(args, rep_len, n)), nrow = n)
}

# The numeric arguments of SUM, N, NMISS, MEAN, MIN and MAX as columns of one
# length (the columns of args_matrix()): the functions work column by column,
# in the order of the arguments, with the same operations per row as on the
# rows of the matrix.  No arguments: args_matrix() (its warning and error).
args_cols <- function(args) {
  args <- lapply(args, as.numeric)
  if (!length(args)) {
    args_matrix(args)
  }
  n <- max(lengths(args))
  lapply(args, rep_len, n)
}

# Arguments that are all single numbers that are not missing (row-wise code):
# the fast paths of SUM, MIN and MAX.
args_plain1 <- function(args) {
  if (!length(args)) {
    return(FALSE)
  }
  for (a in args) {
    if (!is.double(a) || length(a) != 1L || is.object(a) || is.na(a)) return(FALSE)
  }
  TRUE
}
# Arguments that are all single numbers, missing or not (N, NMISS).
args_num1 <- function(args) {
  if (!length(args)) {
    return(FALSE)
  }
  for (a in args) {
    if (!is.double(a) || length(a) != 1L || !is.null(attributes(a))) return(FALSE)
  }
  TRUE
}

# MEAN whose sum overflows: with two arguments an invalid argument (the NOTE,
# _ERROR_, the mathematical-operations NOTE and a missing result that is not
# counted as a generated missing value, sas_rt_mv_res()); with other numbers
# of arguments, or without a source position, not supported.
mean_overflow <- function(out, cols, args, .at) {
  inf <- is.infinite(out)
  if (!any(inf)) {
    return(out)
  }
  if (
    length(cols) != 2L || is.null(.at) || any(vapply(cols, function(v) any(is.infinite(v)), NA))
  ) {
    abort_unsupported("MEAN whose sum overflows", .at[1] %||% NULL)
  }
  note_invalid_arg("mean", NULL, .at, args, inf, math = TRUE)
  out[inf] <- NA_real_
  attr(out, "sasonr_inv") <- which(inf)
  out
}
# MIN and MAX: ties keep the first non-missing argument (its zero sign).
min_max <- function(args, max) {
  if (args_plain1(args)) {
    out <- args[[1L]]
    for (a in args[-1L]) {
      if (if (max) a > out else a < out) out <- a
    }
    return(as.numeric(out))
  }
  cols <- args_cols(args)
  # kit's parallel minimum and maximum skip missing values (special missing
  # values too) and keep the first of equal values (MIN(-0, 0) is -0); all
  # missing: a plain missing value
  out <- if (max) {
    rlang::exec(kit::fpmax, !!!cols, na.rm = TRUE)
  } else {
    rlang::exec(kit::fpmin, !!!cols, na.rm = TRUE)
  }
  out[is.na(out)] <- NA_real_
  out
}

fuzz_int <- function(x) {
  r <- round(x)
  ifelse(!is.na(x) & abs(x - r) < 1e-12 * pmax(1, abs(x)), r, x)
}

#' SAS `ABS(argument)`
#'
#' Absolute value. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_abs.R
#' @family numeric functions
#' @name sas_fn_abs
NULL

#' @export
sas_fn_abs <- function(x, .at = NULL) {
  x <- abs(x)
  x[is.na(x)] <- NA_real_ # special missing values give an ordinary missing
  x
}
#' SAS `SIGN(argument)`
#'
#' Sign of the argument. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_sign.R
#' @family numeric functions
#' @name sas_fn_sign
NULL

#' @export
sas_fn_sign <- function(x, .at = NULL) {
  x <- sign(x)
  x[is.na(x)] <- NA_real_
  x
}
#' SAS `SQRT(argument)`
#'
#' Square root. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Nonnegative numeric value. A negative value gives missing with a note in the log; missing gives missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_sqrt.R
#' @family numeric functions
#' @name sas_fn_sqrt
NULL

#' @export
sas_fn_sqrt <- function(x, .at = NULL) {
  # invalid arguments: see fn_policy (log NOTE, _ERROR_)
  ifelse(!is.na(x) & x < 0, NA_real_, sqrt(pmax(x, 0)))
}
#' SAS `EXP(argument)`
#'
#' Exponential function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result. Results that overflow give missing with a note in the log.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_exp.R
#' @family numeric functions
#' @name sas_fn_exp
NULL

#' @export
sas_fn_exp <- function(x, .at = NULL) {
  out <- exp(x)
  out[is.infinite(out)] <- NA_real_
  out
}
log_base <- function(x, f, name, .at) {
  bad <- !is.na(x) & x <= 0
  ifelse(bad, NA_real_, f(pmax(x, .Machine$double.xmin)))
}
#' SAS `LOG(argument)`
#'
#' Natural logarithm. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Positive numeric value. 0 or a negative value gives missing with a note in the log; missing gives missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_log.R
#' @family numeric functions
#' @name sas_fn_log
NULL

#' @export
sas_fn_log <- function(x, .at = NULL) log_base(x, log, "log", .at)
#' SAS `LOG10(argument)`
#'
#' Base-10 logarithm. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Positive numeric value. 0 or a negative value gives missing with a note in the log; missing gives missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_log10.R
#' @family numeric functions
#' @name sas_fn_log10
NULL

#' @export
sas_fn_log10 <- function(x, .at = NULL) log_base(x, log10, "log10", .at)
#' SAS `LOG2(argument)`
#'
#' Base-2 logarithm. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Positive numeric value. 0 or a negative value gives missing with a note in the log; missing gives missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_log2.R
#' @family numeric functions
#' @name sas_fn_log2
NULL

#' @export
sas_fn_log2 <- function(x, .at = NULL) {
  # powers of 2 give the exact exponent; other values log(x) * (1/log(2))
  log_base(
    x,
    function(v) {
      e <- log2(v)
      ifelse(e == round(e) & 2^round(e) == v, round(e), v * 0 + log(v) * (1 / log(2)))
    },
    "log2",
    .at
  )
}
#' SAS `MOD(dividend, divisor)`
#'
#' Remainder, with fuzz; sign of the dividend. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a Numeric dividend; the remainder has its sign. Missing gives missing.
#' @param b Numeric divisor. 0 gives missing with a note in the log. The computation is fuzzed to correct for binary rounding.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_mod.R
#' @family numeric functions
#' @name sas_fn_mod
NULL

#' @export
sas_fn_mod <- function(a, b, .at = NULL) {
  r <- mod_int_scalar(a, b)
  if (!is.null(r)) {
    return(r)
  }
  n <- recycled_n(a, b)
  a <- rep_len(as.numeric(a), n)
  b <- rep_len(as.numeric(b), n)
  if (n == 0L) {
    return(numeric())
  }
  # Vectorized integer fast path: for finite integer pairs below 2^53 whose
  # product b * trunc(a / b) is also below 2^53, plain arithmetic equals the
  # fused multiply-add and needs no Dekker splitting or domain check.
  fast <- !is.na(a) &
    !is.na(b) &
    b != 0 &
    a == trunc(a) &
    b == trunc(b) &
    abs(a) < 2^53 &
    abs(b) < 2^53
  if (any(fast)) {
    af <- a[fast]
    bf <- b[fast]
    qq <- af / bf
    q <- trunc(qq)
    bq <- bf * q
    rf <- af - bq
    ok2 <- abs(bq) < 2^53 & !(qq == q & rf != 0)
    if (all(ok2)) {
      tol <- 1e-12 * pmax(abs(af), abs(bf), 1)
      near <- abs(rf) < tol | abs(abs(rf) - abs(bf)) < tol
      if (any(near)) {
        rf[near] <- 0
      }
      z <- which(rf == 0)
      if (length(z)) {
        rf[z] <- ifelse(af[z] < 0, -0, 0)
      }
      if (all(fast)) {
        return(rf)
      }
      out <- numeric(n)
      out[fast] <- rf
      slow <- which(!fast)
      out[slow] <- mod_vec_slow(a[slow], b[slow], .at)
      return(out)
    }
    fi <- which(fast)
    fast[fi[!ok2]] <- FALSE
    if (any(fast)) {
      rf <- rf[ok2]
      af <- af[ok2]
      bf <- bf[ok2]
      tol <- 1e-12 * pmax(abs(af), abs(bf), 1)
      near <- abs(rf) < tol | abs(abs(rf) - abs(bf)) < tol
      if (any(near)) {
        rf[near] <- 0
      }
      z <- which(rf == 0)
      if (length(z)) {
        rf[z] <- ifelse(af[z] < 0, -0, 0)
      }
      out <- numeric(n)
      out[fast] <- rf
      slow <- which(!fast)
      out[slow] <- mod_vec_slow(a[slow], b[slow], .at)
      return(out)
    }
  }
  mod_vec_slow(a, b, .at)
}

mod_vec_slow <- function(a, b, .at) {
  out <- mod_exact(a, b)
  zero <- !is.na(b) & b == 0
  if (any(zero & !is.na(a))) {
    note_invalid_arg("mod", NULL, .at, list(a, b), zero & !is.na(a))
  }
  out[zero] <- NA_real_
  # fuzz: a remainder within 1e-12 (relative) of 0 or of the divisor is 0
  tol <- 1e-12 * pmax(abs(a), abs(b), 1, na.rm = TRUE)
  near <- !is.na(out) & (abs(out) < tol | abs(abs(out) - abs(b)) < tol)
  # the fuzz also moves other remainders by a few ulps toward the decimal
  # result; only exact remainders are in the supported domain
  mod_domain_check("MOD", a, b, exact_only = TRUE, fuzz_zero = near)
  out[near] <- 0
  out <- fuzz_int(out)
  # a zero remainder of integer arguments has the sign of a (MOD(-1, 1) is -0),
  # otherwise it is +0
  z <- !is.na(out) & out == 0
  out[z] <- ifelse(a[z] < 0 & a[z] == trunc(a[z]) & b[z] == trunc(b[z]), -0, 0)
  out
}

# MOD of one pair of integers below 2^53 in magnitude whose product b * q
# (q = trunc(a / b)) is below 2^53 as well: b * q and a - b * q are then exact,
# so the plain arithmetic is the fused multiply-add of the vector path, and
# the steps below are those of sas_fn_mod() for one value.  NULL for any other
# arguments and for a remainder outside the supported domain (the vector path
# fails loud there).
mod_int_scalar <- function(a, b) {
  if (
    length(a) != 1L ||
      length(b) != 1L ||
      !is.numeric(a) ||
      !is.numeric(b) ||
      is.na(a) ||
      is.na(b) ||
      b == 0 ||
      a != trunc(a) ||
      b != trunc(b) ||
      abs(a) >= 2^53 ||
      abs(b) >= 2^53
  ) {
    return(NULL)
  }
  a <- as.numeric(a)
  b <- as.numeric(b)
  qq <- a / b
  q <- trunc(qq)
  bq <- b * q
  if (abs(bq) >= 2^53) {
    return(NULL)
  }
  r <- a - bq
  if (qq == q && r != 0) {
    return(NULL)
  }
  tol <- 1e-12 * max(abs(a), abs(b), 1)
  if (abs(r) < tol || abs(abs(r) - abs(b)) < tol) {
    r <- 0
  }
  if (r == 0) {
    # computed, not written as the constants -0 and 0: the byte compiler may
    # keep one constant for both (identical(-0, 0) is TRUE)
    return(if (a < 0) -abs(r) else abs(r))
  }
  r
}
#' SAS `COALESCE(argument-1 <, ..., argument-n>)`
#'
#' First non-missing numeric argument. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Numeric values; the first one that is not `.` or a special missing value is returned. If all are missing the result is missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_coalesce.R
#' @family numeric functions
#' @name sas_fn_coalesce
NULL

#' @export
sas_fn_coalesce <- function(..., .at = NULL) {
  # the first argument that is not missing (special missing values are
  # missing); all missing: a plain missing value
  cols <- args_cols(list(...))
  out <- data.table::fcoalesce(cols)
  out[is.na(out)] <- NA_real_
  out
}
