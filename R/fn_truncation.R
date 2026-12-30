#' SAS `ROUND(argument <, rounding-unit>)`
#'
#' Rounds half away from zero to a multiple of the unit, with fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result.
#' @param unit Optional positive rounding unit, default 1; the result is the multiple of the unit nearest to `x`. Ties are rounded away from zero, with fuzzing to correct for binary representation.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Rounds half away from zero with a fuzz of about 1e-12 relative and returns the double nearest to the decimal multiple; `base::round()` rounds half to even on the binary value.
#' @example examples/sas_fn_round.R
#' @family numeric functions
#' @name sas_fn_round
NULL

#' @export
sas_fn_round <- function(x, unit = 1, .at = NULL) round_family(x, unit, "round", "round", .at)
#' SAS `ROUNDE(argument <, rounding-unit>)`
#'
#' Rounds to a multiple of the unit, ties to even, with fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result.
#' @param unit Optional positive rounding unit, default 1; the result is the multiple of the unit nearest to `x`. Exact ties are rounded to the even multiple.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Ties go to the even multiple as in `base::round()`, but with the same fuzz as ROUND, and the result is the decimal multiple.
#' @example examples/sas_fn_rounde.R
#' @family numeric functions
#' @name sas_fn_rounde
NULL

#' @export
sas_fn_rounde <- function(x, unit = 1, .at = NULL) round_family(x, unit, "even", "rounde", .at)
#' SAS `ROUNDZ(argument <, rounding-unit>)`
#'
#' Rounds to a multiple of the unit, ties to even, without fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result.
#' @param unit Optional positive rounding unit, default 1; the result is the multiple of the unit nearest to `x`. No fuzzing is applied, and exact ties are rounded to the even multiple.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: No fuzz; ties go to the even multiple; the result is the decimal multiple.
#' @example examples/sas_fn_roundz.R
#' @family numeric functions
#' @name sas_fn_roundz
NULL

#' @export
sas_fn_roundz <- function(x, unit = 1, .at = NULL) round_family(x, unit, "zero", "roundz", .at)
#' SAS `FLOOR(argument)`
#'
#' Largest integer <= the argument, with fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result. Fuzzed: a value within about 1E-12 of an integer is treated as that integer.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: A value within 1.5e-12 below an integer counts as that integer.
#' @example examples/sas_fn_floor.R
#' @family numeric functions
#' @name sas_fn_floor
NULL

#' @export
sas_fn_floor <- function(x, .at = NULL) floor_fuzz(as.numeric(x))
#' SAS `CEIL(argument)`
#'
#' Smallest integer >= the argument, with fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result. Fuzzed: a value within about 1E-12 of an integer is treated as that integer.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: A value within 1.5e-12 above an integer counts as that integer; a zero result is -0.
#' @example examples/sas_fn_ceil.R
#' @family numeric functions
#' @name sas_fn_ceil
NULL

#' @export
sas_fn_ceil <- function(x, .at = NULL) -floor_fuzz(-as.numeric(x))
#' SAS `INT(argument)`
#'
#' Integer part, with fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result. Fuzzed: a value within about 1E-12 of an integer is treated as that integer.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: A value within 1.5e-12 of the next integer counts as that integer; `INT(0)` is -0.
#' @example examples/sas_fn_int.R
#' @family numeric functions
#' @name sas_fn_int
NULL

#' @export
sas_fn_int <- function(x, .at = NULL) {
  x <- as.numeric(x)
  y <- daz(x)
  ifelse(!is.na(y) & y > 0, floor_fuzz(x), -floor_fuzz(-x))
}
#' SAS `FLOORZ(argument)`
#'
#' Largest integer <= the argument, without fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result. No fuzzing is applied.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_floorz.R
#' @family numeric functions
#' @name sas_fn_floorz
NULL

#' @export
sas_fn_floorz <- function(x, .at = NULL) {
  x <- as.numeric(x)
  x[is.na(x)] <- NA_real_ # special missing values give an ordinary missing
  floor(daz(x))
}
#' SAS `CEILZ(argument)`
#'
#' Smallest integer >= the argument, without fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result. No fuzzing is applied.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_ceilz.R
#' @family numeric functions
#' @name sas_fn_ceilz
NULL

#' @export
sas_fn_ceilz <- function(x, .at = NULL) {
  x <- as.numeric(x)
  x[is.na(x)] <- NA_real_ # special missing values give an ordinary missing
  ceiling(daz(x))
}
#' SAS `INTZ(argument)`
#'
#' Integer part, without fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result. No fuzzing is applied.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example examples/sas_fn_intz.R
#' @family numeric functions
#' @name sas_fn_intz
NULL

#' @export
sas_fn_intz <- function(x, .at = NULL) {
  x <- as.numeric(x)
  x[is.na(x)] <- NA_real_ # special missing values give an ordinary missing
  trunc(daz(x))
}
