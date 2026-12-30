#' SAS `MEDIAN(value-1 <, ..., value-n>)`
#'
#' Median of the non-missing values. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_median.R
#' @family descriptive functions
#' @name sas_fn_median
NULL

#' @export
sas_fn_median <- function(..., .at = NULL) {
  m <- num_args(...)
  if (!nrow(m)) {
    return(numeric())
  }
  os_value(m, median_pos(rowSums(!is.na(m))))
}
#' SAS `STD(argument-1, argument-2 <, ..., argument-n>)`
#'
#' Standard deviation. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Two or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if too few nonmissing values remain the result is missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_std.R
#' @family descriptive functions
#' @name sas_fn_std
NULL

#' @export
sas_fn_std <- function(..., .at = NULL) ds_moments("std", num_args(...))$std
#' SAS `VAR(argument-1, argument-2 <, ..., argument-n>)`
#'
#' Variance. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Two or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if too few nonmissing values remain the result is missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_var.R
#' @family descriptive functions
#' @name sas_fn_var
NULL

#' @export
sas_fn_var <- function(..., .at = NULL) ds_moments("var", num_args(...))$var
#' SAS `STDERR(argument-1, argument-2 <, ..., argument-n>)`
#'
#' Standard error of the mean. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Two or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if too few nonmissing values remain the result is missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_stderr.R
#' @family descriptive functions
#' @name sas_fn_stderr
NULL

#' @export
sas_fn_stderr <- function(..., .at = NULL) ds_moments("stderr", num_args(...))$stderr
#' SAS `CV(argument-1 <, ..., argument-n>)`
#'
#' Coefficient of variation. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Two or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if too few nonmissing values remain the result is missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_cv.R
#' @family descriptive functions
#' @name sas_fn_cv
NULL

#' @export
sas_fn_cv <- function(..., .at = NULL) ds_moments("cv", num_args(...))$cv
#' SAS `RANGE(argument-1 <, ..., argument-n>)`
#'
#' Range of the non-missing values. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_range.R
#' @family descriptive functions
#' @name sas_fn_range
NULL

#' @export
sas_fn_range <- function(..., .at = NULL) {
  m <- num_args(...)
  if (!nrow(m)) {
    return(numeric())
  }
  # the largest minus the smallest non-missing value (kit's parallel maximum
  # and minimum keep the first of equal values); all missing: missing
  cols <- lapply(seq_len(ncol(m)), function(j) m[, j])
  out <- rlang::exec(kit::fpmax, !!!cols, na.rm = TRUE) -
    rlang::exec(kit::fpmin, !!!cols, na.rm = TRUE)
  out[rowSums(!is.na(m)) == 0] <- NA_real_
  out
}
#' SAS `CSS(argument-1 <, ..., argument-n>)`
#'
#' Corrected sum of squares. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_css.R
#' @family descriptive functions
#' @name sas_fn_css
NULL

#' @export
sas_fn_css <- function(..., .at = NULL) ds_moments("css", num_args(...))$css
#' SAS `USS(argument-1 <, ..., argument-n>)`
#'
#' Uncorrected sum of squares. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_uss.R
#' @family descriptive functions
#' @name sas_fn_uss
NULL

#' @export
sas_fn_uss <- function(..., .at = NULL) ds_moments("uss", num_args(...), css_based = FALSE)$uss
#' SAS `GEOMEAN(argument-1 <, ..., argument-n>)`
#'
#' Geometric mean. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_geomean.R
#' @family descriptive functions
#' @name sas_fn_geomean
NULL

#' @export
sas_fn_geomean <- function(..., .at = NULL) {
  m <- num_args(...)
  nr <- nrow(m)
  if (nr == 0L) {
    return(numeric())
  }
  out <- rep(NA_real_, nr)
  cnt <- integer(nr)
  has_neg <- logical(nr)
  has_zero <- logical(nr)
  s <- numeric(nr)
  for (j in seq_len(ncol(m))) {
    v <- m[, j]
    ok <- !is.na(v)
    if (!any(ok)) {
      next
    }
    neg <- ok & v < 0
    if (any(neg)) {
      has_neg <- has_neg | neg
    }
    z <- ok & v == 0
    if (any(z)) {
      has_zero <- has_zero | z
    }
    pos <- ok & v > 0 & !has_neg & !has_zero
    if (any(pos)) {
      # sequential double sum of log(v) matching stats_seq_sum(log(v))
      s[pos] <- log(v[pos]) + s[pos]
    }
    cnt <- cnt + ok
  }
  valid <- cnt > 0L & !has_neg
  out[valid & has_zero] <- 0
  pos_out <- valid & !has_zero
  if (any(pos_out)) {
    out[pos_out] <- exp(s[pos_out] / cnt[pos_out])
  }
  out
}
#' SAS `HARMEAN(argument-1 <, ..., argument-n>)`
#'
#' Harmonic mean. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_harmean.R
#' @family descriptive functions
#' @name sas_fn_harmean
NULL

#' @export
sas_fn_harmean <- function(..., .at = NULL) {
  m <- num_args(...)
  nr <- nrow(m)
  if (nr == 0L) {
    return(numeric())
  }
  out <- rep(NA_real_, nr)
  cnt <- integer(nr)
  has_neg <- logical(nr)
  has_zero <- logical(nr)
  s <- numeric(nr)
  for (j in seq_len(ncol(m))) {
    v <- m[, j]
    ok <- !is.na(v)
    if (!any(ok)) {
      next
    }
    neg <- ok & v < 0
    if (any(neg)) {
      has_neg <- has_neg | neg
    }
    z <- ok & v == 0
    if (any(z)) {
      has_zero <- has_zero | z
    }
    pos <- ok & v > 0 & !has_neg & !has_zero
    if (any(pos)) {
      # sequential double sum of 1/v matching stats_seq_sum(1/v)
      s[pos] <- (1 / v[pos]) + s[pos]
    }
    cnt <- cnt + ok
  }
  valid <- cnt > 0L & !has_neg
  out[valid & has_zero] <- 0
  pos_out <- valid & !has_zero
  if (any(pos_out)) {
    out[pos_out] <- cnt[pos_out] / s[pos_out]
  }
  out
}
#' SAS `SKEWNESS(argument-1, argument-2, argument-3 <, ..., argument-n>)`
#'
#' Skewness. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Three or more numeric values. Missing values are ignored; with fewer than 3 nonmissing values or zero variance the result is missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_skewness.R
#' @family descriptive functions
#' @name sas_fn_skewness
NULL

#' @export
sas_fn_skewness <- function(..., .at = NULL) {
  sk <- ds_moments("skewness", num_args(...))$skew
  # A guard, not a fitted rule.  For symmetric argument lists the kernel can
  # leave a rounding residue of about 1E-15 where the skewness is 0, and no
  # threshold on the result separates such residues from small non-zero
  # results.  Results below 1E-12 in magnitude therefore fail loud.
  if (any(!is.na(sk) & sk != 0 & abs(sk) < 1e-12)) {
    abort_unsupported(
      "SKEWNESS() with a result below 1E-12 in magnitude (possibly a rounding residue of 0; not supported)"
    )
  }
  sk
}
#' SAS `KURTOSIS(argument-1, ..., argument-n)`
#'
#' Kurtosis. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Four or more numeric values. Missing values are ignored; with fewer than 4 nonmissing values or zero variance the result is missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_kurtosis.R
#' @family descriptive functions
#' @name sas_fn_kurtosis
NULL

#' @export
sas_fn_kurtosis <- function(..., .at = NULL) ds_moments("kurtosis", num_args(...))$kurt
#' SAS `LARGEST(k, value-1 <, ..., value-n>)`
#'
#' k-th largest non-missing value. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param k Positive integer rank: 1 returns the largest nonmissing value, 2 the second largest, and so on. A `k` larger than the count of nonmissing values gives a missing result.
#' @param ... Numeric values; missing values are ignored.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_largest.R
#' @family descriptive functions
#' @name sas_fn_largest
NULL

#' @export
sas_fn_largest <- function(k, ..., .at = NULL) kth(k, num_args(...), TRUE)
#' SAS `SMALLEST(k, value-1 <, ..., value-n>)`
#'
#' k-th smallest non-missing value. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param k Positive integer rank: 1 returns the smallest nonmissing value, 2 the second smallest, and so on. A `k` larger than the count of nonmissing values gives a missing result.
#' @param ... Numeric values; missing values are ignored.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_smallest.R
#' @family descriptive functions
#' @name sas_fn_smallest
NULL

#' @export
sas_fn_smallest <- function(k, ..., .at = NULL) kth(k, num_args(...), FALSE)
#' SAS `ORDINAL(k, argument-1 <, ..., argument-n>)`
#'
#' k-th smallest value (missing values first). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param k Positive integer rank from 1 to the number of values; 1 returns the smallest.
#' @param ... Numeric values; missing values are kept and sort lowest, so they can be returned.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_ordinal.R
#' @family descriptive functions
#' @name sas_fn_ordinal
NULL

#' @export
sas_fn_ordinal <- function(k, ..., .at = NULL) {
  m <- num_args(...)
  n <- nrow(m)
  p <- ncol(m)
  out <- rep(NA_real_, n)
  j <- trunc(rep_len(k, n))
  ok <- which(!is.na(j) & j >= 1 & j <= p)
  if (!length(ok)) {
    return(out)
  }
  # the values of the rows, row after row; one sort of all rows: missing
  # values first in their order (._ . .A ... .Z), then the numbers; equal
  # keys keep their argument order
  v <- as.vector(t(m[ok, , drop = FALSE]))
  code <- sas_miss_code(v)
  code[is.na(code)] <- 99L
  key <- v
  key[is.na(key)] <- 0
  o <- order(rep(seq_along(ok), each = p), code, key, method = "radix")
  out[ok] <- v[o[(seq_along(ok) - 1L) * p + j[ok]]]
  out
}
#' SAS `CMISS(argument-1 <, ..., argument-n>)`
#'
#' Number of missing arguments (numeric or character). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Numeric or character values. A numeric value counts as missing if it is `.` or a special missing value; a character value counts if it is blank.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_cmiss.R
#' @family descriptive functions
#' @name sas_fn_cmiss
NULL

#' @export
sas_fn_cmiss <- function(..., .at = NULL) {
  args <- list(...)
  n <- max(lengths(args))
  out <- numeric(n)
  for (a in args) {
    out <- out + rep_len(as.numeric(sas_is_missing(a)), n)
  }
  out
}
#' SAS `PCTL(percentage, value-1 <, ..., value-n>)`
#'
#' Percentile (definition 5). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param p Percentage from 0 to 100 (percentile definition 5 of PROC UNIVARIATE). Outside that range or missing gives missing.
#' @param ... Numeric values; missing values are ignored.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_pctl.R
#' @family descriptive functions
#' @name sas_fn_pctl
NULL

#' @export
sas_fn_pctl <- function(p, ..., .at = NULL) {
  m <- num_args(...)
  if (!nrow(m)) {
    return(numeric())
  }
  os_value(m, pctl_pos(rep_len(p, nrow(m)), rowSums(!is.na(m))))
}
#' SAS `SUM(argument-1 <, ..., argument-n>)`
#'
#' Sum of the non-missing values. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_sum.R
#' @family descriptive functions
#' @name sas_fn_sum
NULL

#' @export
sas_fn_sum <- function(..., .at = NULL) {
  args <- list(...)
  # single numbers, none missing: the sum in argument order
  if (args_plain1(args)) {
    s <- args[[1L]]
    for (a in args[-1L]) {
      s <- s + a
    }
    if (is.finite(s) && (s == 0 || abs(s) >= sas_double_min)) {
      return(as.numeric(s))
    }
  }
  cols <- args_cols(args)
  n <- length(cols[[1L]])
  if (n == 0L) {
    return(numeric())
  }
  # sequential double sum in argument order; a missing argument counts as +0
  # for the sign of a zero result (SUM(., -0) is +0)
  none <- rep(TRUE, n)
  inf_arg <- rep(FALSE, n)
  out <- NULL
  for (v in cols) {
    m <- is.na(v)
    none <- none & m
    inf_arg <- inf_arg | is.infinite(v)
    v[m] <- 0
    out <- if (is.null(out)) v else out + v
  }
  out[none] <- 0
  # an addition that overflows is a data error in a SAS program (its NOTE,
  # _ERROR_, a missing result): not supported
  if (any(is.infinite(out) & !inf_arg)) {
    abort_unsupported("SUM or a sum statement whose addition overflows")
  }
  out[none] <- NA_real_
  # a sum below the smallest normal number is a zero of its sign
  out <- flush_subnormal(out)
  # all arguments missing: SUM(.A) is .A; mixed missing kinds are not supported
  idx <- which(none)
  if (length(idx)) {
    first <- cols[[1L]][idx]
    code <- sas_miss_code(first)
    for (v in cols[-1L]) {
      if (any(sas_miss_code(v[idx]) != code)) {
        abort_unsupported("SUM of different special missing values")
      }
    }
    special <- code != 1L
    out[idx[special]] <- first[special]
  }
  out
}
#' SAS `N(argument-1 <, ..., argument-n>)`
#'
#' Number of non-missing values. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Numeric values. `.` and special missing values are not counted.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_n.R
#' @family descriptive functions
#' @name sas_fn_n
NULL

#' @export
sas_fn_n <- function(..., .at = NULL) {
  args <- list(...)
  # single numbers (row-wise code)
  if (args_num1(args)) {
    out <- 0
    for (a in args) {
      out <- out + !is.na(a)
    }
    return(out)
  }
  cols <- args_cols(args)
  length(cols) - as.numeric(rlang::exec(kit::pcountNA, !!!cols))
}
#' SAS `NMISS(argument-1 <, ..., argument-n>)`
#'
#' Number of missing numeric values. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Numeric values. `.` and special missing values such as `.A` are counted as missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_nmiss.R
#' @family descriptive functions
#' @name sas_fn_nmiss
NULL

#' @export
sas_fn_nmiss <- function(..., .at = NULL) {
  args <- list(...)
  if (args_num1(args)) {
    out <- 0
    for (a in args) {
      out <- out + is.na(a)
    }
    return(out)
  }
  cols <- args_cols(args)
  as.numeric(rlang::exec(kit::pcountNA, !!!cols))
}
#' SAS `MEAN(argument-1 <, ..., argument-n>)`
#'
#' Mean of the non-missing values. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_mean.R
#' @family descriptive functions
#' @name sas_fn_mean
NULL

#' @export
sas_fn_mean <- function(..., .at = NULL) {
  args <- list(...)
  # single numbers, none missing: the sum in argument order over their count
  if (args_plain1(args)) {
    s <- args[[1L]]
    zero <- s == 0
    for (a in args[-1L]) {
      s <- s + a
      zero <- zero && a == 0
    }
    if (is.finite(s)) {
      return(as.numeric(if (zero) args[[1L]] else s / length(args)))
    }
  }
  cols <- args_cols(args)
  n <- length(cols[[1L]])
  # sequential double sum of the non-missing arguments in argument order
  # (rowMeans accumulates in long double; MEAN(-0) is -0)
  s <- rep(NA_real_, n)
  first <- rep(NA_real_, n)
  cnt <- numeric(n)
  zero <- rep(TRUE, n)
  for (v in cols) {
    ok <- !is.na(v)
    one <- ok & cnt == 0
    more <- ok & cnt > 0
    first[one] <- v[one]
    s[one] <- v[one]
    s[more] <- s[more] + v[more]
    cnt <- cnt + ok
    zero <- zero & (!ok | v == 0)
  }
  out <- s / cnt
  # all values are zero: the result has the first non-missing argument's sign
  # (MEAN(-0, 0) is -0, MEAN(0, -0) is +0)
  z <- cnt > 0 & zero
  out[z] <- first[z]
  out[cnt == 0] <- NA_real_
  if (any(is.infinite(out))) {
    out <- mean_overflow(out, cols, args, .at)
  }
  out
}
#' SAS `MIN(argument-1 <, ..., argument-n>)`
#'
#' Smallest non-missing value. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_min.R
#' @family descriptive functions
#' @name sas_fn_min
NULL

#' @export
sas_fn_min <- function(..., .at = NULL) min_max(list(...), FALSE)
#' SAS `MAX(argument-1 <, ..., argument-n>)`
#'
#' Largest non-missing value. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example examples/sas_fn_max.R
#' @family descriptive functions
#' @name sas_fn_max
NULL

#' @export
sas_fn_max <- function(..., .at = NULL) min_max(list(...), TRUE)
