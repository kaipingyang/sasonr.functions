#' SAS `PROBNORM(x)`
#'
#' Standard normal cumulative probability. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value at which the standard normal CDF is evaluated. Missing gives missing.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example examples/sas_fn_probnorm.R
#' @family probability functions
#' @name sas_fn_probnorm
NULL

#' @export
sas_fn_probnorm <- function(x, .at = NULL) stats::pnorm(x)
#' SAS `PROBIT(p)`
#'
#' Standard normal quantile. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param p Numeric probability strictly between 0 and 1. A missing value gives a missing result.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example examples/sas_fn_probit.R
#' @family probability functions
#' @name sas_fn_probit
NULL

#' @export
sas_fn_probit <- function(p, .at = NULL) {
  out <- stats::qnorm(p)
  out[!is.na(out) & out == 0] <- -0 # PROBIT(0.5) is -0
  out
}
#' SAS `PROBT(x, df <, nc>)`
#'
#' t cumulative probability. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value at which the t CDF is evaluated. Missing gives missing.
#' @param df Degrees of freedom, a positive number.
#' @param nc Optional noncentrality parameter, default 0 (central distribution); must be nonnegative.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example examples/sas_fn_probt.R
#' @family probability functions
#' @name sas_fn_probt
NULL

#' @export
sas_fn_probt <- function(x, df, nc = 0, .at = NULL) {
  a <- recycle_n(x, df, nc)
  t <- a[[1]]
  v <- a[[2]]
  d <- a[[3]]
  out <- rep(NA_real_, length(t))
  ok <- which(!is.na(t) & !is.na(v) & !is.na(d) & v > 0)
  # central t through the incomplete beta, all values at once (pnt_cdf())
  i <- ok[d[ok] == 0]
  y <- v[i] / (v[i] + t[i] * t[i])
  iy <- stats::pbeta(y, v[i] / 2, 0.5)
  out[i] <- ifelse(t[i] < 0, 0.5 * iy, 1 - 0.5 * iy)
  # noncentral t: a series or an integral per value
  for (j in ok[d[ok] != 0]) {
    out[j] <- pnt_cdf(t[j], v[j], d[j])
  }
  out
}
#' SAS `PROBCHI(x, df <, nc>)`
#'
#' Chi-square cumulative probability. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value at which the chi-square CDF is evaluated. Missing gives missing.
#' @param df Degrees of freedom, a positive number.
#' @param nc Optional noncentrality parameter, default 0 (central distribution); must be nonnegative.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example examples/sas_fn_probchi.R
#' @family probability functions
#' @name sas_fn_probchi
NULL

#' @export
sas_fn_probchi <- function(x, df, nc = 0, .at = NULL) stats::pchisq(x, df, nc)
#' SAS `PROBF(x, ndf, ddf <, nc>)`
#'
#' F cumulative probability. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value at which the F CDF is evaluated. Missing gives missing.
#' @param n Numerator degrees of freedom (SAS ndf), a positive number.
#' @param d Denominator degrees of freedom (SAS ddf), a positive number.
#' @param nc Optional noncentrality parameter, default 0 (central distribution); must be nonnegative.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example examples/sas_fn_probf.R
#' @family probability functions
#' @name sas_fn_probf
NULL

#' @export
sas_fn_probf <- function(x, n, d, nc = 0, .at = NULL) {
  a <- recycle_n(x, n, d, nc)
  len <- length(a[[1]])
  out <- numeric(len)
  if (!len) {
    return(out)
  }
  ncv <- a[[4]]
  non <- !is.na(ncv) & ncv > 0
  # central (and missing) noncentrality: R's pf() on all values at once; its
  # "NaNs produced" warning is given once per value, as for one call per value
  i <- which(!non)
  nan_rows <- integer()
  if (length(i)) {
    args <- lapply(a, `[`, i)
    out[i] <- withCallingHandlers(
      stats::pf(args[[1]], args[[2]], args[[3]], args[[4]]),
      warning = function(w) {
        if (identical(conditionMessage(w), "NaNs produced")) {
          invokeRestart("muffleWarning")
        }
      }
    )
    nan_rows <- i[is.nan(out[i]) & !Reduce(`|`, lapply(args, is.na))]
  }
  # noncentral: the series per value; the first value that fails stops the call
  cnd <- NULL
  stop_at <- len + 1L
  for (j in which(non)) {
    r <- tryCatch(pnf_series(a[[1]][j], a[[2]][j], a[[3]][j], ncv[j]), error = function(e) e)
    if (inherits(r, "error")) {
      cnd <- r
      stop_at <- j
      break
    }
    out[j] <- r
  }
  for (j in nan_rows[nan_rows < stop_at]) {
    warning("NaNs produced", call. = FALSE)
  }
  if (!is.null(cnd)) {
    stop(cnd)
  }
  out
}
#' SAS `TINV(p, df <, nc>)`
#'
#' Quantile of the t distribution. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param p Numeric probability strictly between 0 and 1. A missing value gives a missing result.
#' @param df Degrees of freedom, a positive number (need not be an integer).
#' @param nc Optional noncentrality parameter, default 0 (central distribution); must be nonnegative.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example examples/sas_fn_tinv.R
#' @family probability functions
#' @name sas_fn_tinv
NULL

#' @export
sas_fn_tinv <- function(p, df, nc = 0, .at = NULL) stats::qt(p, df, nc)
#' SAS `CINV(p, df <, nc>)`
#'
#' Quantile of the chi-square distribution. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param p Numeric probability strictly between 0 and 1. A missing value gives a missing result.
#' @param df Degrees of freedom, a positive number (need not be an integer).
#' @param nc Optional noncentrality parameter, default 0 (central distribution); must be nonnegative.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example examples/sas_fn_cinv.R
#' @family probability functions
#' @name sas_fn_cinv
NULL

#' @export
sas_fn_cinv <- function(p, df, nc = 0, .at = NULL) stats::qchisq(p, df, nc)
#' SAS `FINV(p, ndf, ddf <, nc>)`
#'
#' Quantile of the F distribution. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param p Numeric probability strictly between 0 and 1. A missing value gives a missing result.
#' @param n Numerator degrees of freedom (SAS ndf), a positive number.
#' @param d Denominator degrees of freedom (SAS ddf), a positive number.
#' @param nc Optional noncentrality parameter, default 0 (central distribution); must be nonnegative.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example examples/sas_fn_finv.R
#' @family probability functions
#' @name sas_fn_finv
NULL

#' @export
sas_fn_finv <- function(p, n, d, nc = 0, .at = NULL) {
  a <- recycle_n(p, n, d, nc)
  out <- rep(NaN, length(a[[1]]))
  if (!length(out)) {
    return(numeric())
  }
  nn <- a[[2]]
  dd <- a[[3]]
  ncv <- a[[4]]
  # missing or invalid arguments: NaN
  ok <- !(Reduce(`|`, lapply(a, is.na)) | nn <= 0 | dd <= 0 | ncv < 0)
  # arguments where the result is not known: NaN (see finv_known())
  ok <- ok & finv_known(a[[1]], nn, dd, ncv)
  i <- which(ok & ncv == 0)
  out[i] <- suppressWarnings(stats::qf(a[[1]][i], nn[i], dd[i], ncv[i]))
  # noncentral: the quantile of the series per value
  for (j in which(ok & ncv > 0)) {
    out[j] <- qnf_series(a[[1]][j], nn[j], dd[j], ncv[j])
  }
  out
}
#' SAS `PROBBNML(p, n, m)`
#'
#' Binomial cumulative probability. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param p Success probability of each trial, from 0 to 1.
#' @param n Number of trials, a positive integer.
#' @param m Number of successes, an integer from 0 to `n`; the result is P(X <= m).
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example examples/sas_fn_probbnml.R
#' @family probability functions
#' @name sas_fn_probbnml
NULL

#' @export
sas_fn_probbnml <- function(p, n, m, .at = NULL) stats::pbinom(m, n, p)
#' SAS `POISSON(m, n)`
#'
#' Poisson cumulative probability. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param m Mean of the Poisson distribution, a nonnegative number.
#' @param n Count, a nonnegative integer; the result is P(X <= n).
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example examples/sas_fn_poisson.R
#' @family probability functions
#' @name sas_fn_poisson
NULL

#' @export
sas_fn_poisson <- function(m, n, .at = NULL) stats::ppois(n, m)
#' SAS `CDF(distribution, quantile <, parameters>)`
#'
#' Cumulative distribution function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param dist Character name of the distribution, not case sensitive: 'NORMAL' (or 'GAUSS'), 'T', 'CHISQ', 'F', 'BINOMIAL', 'POISSON', 'UNIFORM', 'EXPONENTIAL', 'BETA', 'GAMMA' or 'LOGNORMAL'.
#' @param x Numeric value at which the function is evaluated (a count for discrete distributions). A missing value gives a missing result.
#' @param ... Distribution parameters in the order SAS 9.4 defines: NORMAL location and scale (default 0, 1); T df <, nc>; CHISQ df <, nc>; F ndf, ddf <, nc>; BINOMIAL p, n; POISSON mean; UNIFORM left, right (default 0, 1); EXPONENTIAL scale (default 1); BETA a, b; GAMMA shape <, scale>; LOGNORMAL location, scale (default 0, 1).
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_cdf.R
#' @family probability functions
#' @name sas_fn_cdf
NULL

#' @export
sas_fn_cdf <- function(dist, x, ..., .at = NULL) dist_rows("cdf", dist, x, list(...))
#' SAS `SDF(distribution, quantile <, parameters>)`
#'
#' Survival function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param dist Character name of the distribution, not case sensitive: 'NORMAL' (or 'GAUSS'), 'T', 'CHISQ', 'F', 'BINOMIAL', 'POISSON', 'UNIFORM', 'EXPONENTIAL', 'BETA', 'GAMMA' or 'LOGNORMAL'.
#' @param x Numeric value at which the function is evaluated (a count for discrete distributions). A missing value gives a missing result.
#' @param ... Distribution parameters in the order SAS 9.4 defines: NORMAL location and scale (default 0, 1); T df <, nc>; CHISQ df <, nc>; F ndf, ddf <, nc>; BINOMIAL p, n; POISSON mean; UNIFORM left, right (default 0, 1); EXPONENTIAL scale (default 1); BETA a, b; GAMMA shape <, scale>; LOGNORMAL location, scale (default 0, 1).
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_sdf.R
#' @family probability functions
#' @name sas_fn_sdf
NULL

#' @export
sas_fn_sdf <- function(dist, x, ..., .at = NULL) dist_rows("sdf", dist, x, list(...))
#' SAS `PDF(distribution, quantile <, parameters>)`
#'
#' Probability density (mass) function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param dist Character name of the distribution, not case sensitive: 'NORMAL' (or 'GAUSS'), 'T', 'CHISQ', 'F', 'BINOMIAL', 'POISSON', 'UNIFORM', 'EXPONENTIAL', 'BETA', 'GAMMA' or 'LOGNORMAL'.
#' @param x Numeric value at which the function is evaluated (a count for discrete distributions). A missing value gives a missing result.
#' @param ... Distribution parameters in the order SAS 9.4 defines: NORMAL location and scale (default 0, 1); T df <, nc>; CHISQ df <, nc>; F ndf, ddf <, nc>; BINOMIAL p, n; POISSON mean; UNIFORM left, right (default 0, 1); EXPONENTIAL scale (default 1); BETA a, b; GAMMA shape <, scale>; LOGNORMAL location, scale (default 0, 1).
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_pdf.R
#' @family probability functions
#' @name sas_fn_pdf
NULL

#' @export
sas_fn_pdf <- function(dist, x, ..., .at = NULL) dist_rows("pdf", dist, x, list(...))
#' SAS `QUANTILE(distribution, probability <, parameters>)`
#'
#' Quantile function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param dist Character name of the distribution, not case sensitive: 'NORMAL' (or 'GAUSS'), 'T', 'CHISQ', 'F', 'BINOMIAL', 'POISSON', 'UNIFORM', 'EXPONENTIAL', 'BETA', 'GAMMA' or 'LOGNORMAL'.
#' @param x Numeric probability; strictly between 0 and 1 for continuous distributions, 0 to 1 inclusive for discrete ones. Missing gives missing.
#' @param ... Distribution parameters in the order SAS 9.4 defines: NORMAL location and scale (default 0, 1); T df <, nc>; CHISQ df <, nc>; F ndf, ddf <, nc>; BINOMIAL p, n; POISSON mean; UNIFORM left, right (default 0, 1); EXPONENTIAL scale (default 1); BETA a, b; GAMMA shape <, scale>; LOGNORMAL location, scale (default 0, 1).
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_quantile.R
#' @family probability functions
#' @name sas_fn_quantile
NULL

#' @export
sas_fn_quantile <- function(dist, x, ..., .at = NULL) dist_rows("quantile", dist, x, list(...))
#' SAS `LOGPDF(distribution, quantile <, parameters>)`
#'
#' Logarithm of the density. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param dist Character name of the distribution, not case sensitive: 'NORMAL' (or 'GAUSS'), 'T', 'CHISQ', 'F', 'BINOMIAL', 'POISSON', 'UNIFORM', 'EXPONENTIAL', 'BETA', 'GAMMA' or 'LOGNORMAL'.
#' @param x Numeric value at which the function is evaluated (a count for discrete distributions). A missing value gives a missing result.
#' @param ... Distribution parameters in the order SAS 9.4 defines: NORMAL location and scale (default 0, 1); T df <, nc>; CHISQ df <, nc>; F ndf, ddf <, nc>; BINOMIAL p, n; POISSON mean; UNIFORM left, right (default 0, 1); EXPONENTIAL scale (default 1); BETA a, b; GAMMA shape <, scale>; LOGNORMAL location, scale (default 0, 1).
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_logpdf.R
#' @family probability functions
#' @name sas_fn_logpdf
NULL

#' @export
sas_fn_logpdf <- function(dist, x, ..., .at = NULL) dist_rows("logpdf", dist, x, list(...))
#' SAS `LOGCDF(distribution, quantile <, parameters>)`
#'
#' Logarithm of the CDF. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param dist Character name of the distribution, not case sensitive: 'NORMAL' (or 'GAUSS'), 'T', 'CHISQ', 'F', 'BINOMIAL', 'POISSON', 'UNIFORM', 'EXPONENTIAL', 'BETA', 'GAMMA' or 'LOGNORMAL'.
#' @param x Numeric value at which the function is evaluated (a count for discrete distributions). A missing value gives a missing result.
#' @param ... Distribution parameters in the order SAS 9.4 defines: NORMAL location and scale (default 0, 1); T df <, nc>; CHISQ df <, nc>; F ndf, ddf <, nc>; BINOMIAL p, n; POISSON mean; UNIFORM left, right (default 0, 1); EXPONENTIAL scale (default 1); BETA a, b; GAMMA shape <, scale>; LOGNORMAL location, scale (default 0, 1).
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_logcdf.R
#' @family probability functions
#' @name sas_fn_logcdf
NULL

#' @export
sas_fn_logcdf <- function(dist, x, ..., .at = NULL) dist_rows("logcdf", dist, x, list(...))
#' SAS `LOGSDF(distribution, quantile <, parameters>)`
#'
#' Logarithm of the survival function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param dist Character name of the distribution, not case sensitive: 'NORMAL' (or 'GAUSS'), 'T', 'CHISQ', 'F', 'BINOMIAL', 'POISSON', 'UNIFORM', 'EXPONENTIAL', 'BETA', 'GAMMA' or 'LOGNORMAL'.
#' @param x Numeric value at which the function is evaluated (a count for discrete distributions). A missing value gives a missing result.
#' @param ... Distribution parameters in the order SAS 9.4 defines: NORMAL location and scale (default 0, 1); T df <, nc>; CHISQ df <, nc>; F ndf, ddf <, nc>; BINOMIAL p, n; POISSON mean; UNIFORM left, right (default 0, 1); EXPONENTIAL scale (default 1); BETA a, b; GAMMA shape <, scale>; LOGNORMAL location, scale (default 0, 1).
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_logsdf.R
#' @family probability functions
#' @name sas_fn_logsdf
NULL

#' @export
sas_fn_logsdf <- function(dist, x, ..., .at = NULL) dist_rows("logsdf", dist, x, list(...))
