# Assignment to a character variable ---------------------------------------------------

#' The value of a character variable of a given length
#'
#' `sas_as_char(x, length)` is the value a character variable of length
#' `length` holds after the assignment `v = x;`:
#'
#' * A longer value is cut to `length` bytes; a shorter one is padded with
#'   blanks. Lengths count bytes, so a character outside ASCII takes more
#'   than one; a cut inside such a character is not supported and fails.
#' * A number is first written with the format BEST12., right-aligned in 12
#'   characters (the documented conversion).
#' * A missing number (`NA_real_`, or a logical `NA`) is written with BEST12.,
#'   as `.` right-aligned; a character `NA` is the blank value `" "`.
#'
#' @param x A character or numeric vector.
#' @param length The length of the variable in bytes: a whole number from
#'   0, or one per value (`x` and `length` are then recycled to the longer of
#'   the two).
#' @return A character vector.
#' @family SAS operators and values
#' @examples
#' sas_as_char("ABCDE", 3)
#' # "ABC"
#' sas_as_char("A", 3)
#' # "A  "
#' sas_as_char(3.5, 12)
#' # "         3.5"
#' @export
sas_as_char <- function(x, length) char_value(x, length)

# The kernel of sas_as_char().
char_value <- function(x, len) {
  # one plain ASCII value and one whole length (row-wise code): cut or pad it
  if (
    is.numeric(len) &&
      length(len) == 1L &&
      !is.na(len) &&
      len >= 0 &&
      len == trunc(len) &&
      chr_ascii1(x)
  ) {
    n <- nchar(x)
    if (n > len) {
      return(substr(x, 1L, len))
    }
    k <- len - n
    return(paste0(x, if (k <= 256) chr_blanks[k + 1] else strrep(" ", k)))
  }
  if (!is.numeric(len) || anyNA(len) || any(len < 0) || any(len != trunc(len))) {
    rlang::abort(
      "`length` of `sas_as_char()` must be whole numbers from 0.",
      class = "sasonr_error"
    )
  }
  if (is.logical(x) && all(is.na(x))) {
    x <- as.numeric(x)
  }
  if (length(len) != 1L) {
    # one length per value: both recycled to the longer one
    n <- if (!length(x) || !length(len)) 0L else max(length(x), length(len))
    x <- rep_len(x, n)
    len <- rep_len(len, n)
  }
  if (is.numeric(x)) {
    x <- fmt_best(x, 12L)
  }
  if (!is.character(x)) {
    rlang::abort(
      "`x` of `sas_as_char()` must be a character or numeric vector.",
      class = "sasonr_error"
    )
  }
  x <- chr_blank_na(x)
  if (length(len) == 1L && !is.null(d <- chr_distinct(x))) {
    # ASCII values: each distinct value once; values already at their
    # length stay as they are
    p <- char_pad_ascii(d$u, len)
    if (is.null(p)) {
      return(x)
    }
    return(chr_distinct_map(d, p))
  }
  wide <- chr_wide(x)
  if (any(wide)) {
    return(sas_char_bytes(x, len, wide))
  }
  if (length(len) != 1L) {
    x <- substr(x, 1L, len)
    return(paste0(x, strrep(" ", pmax(0L, len - nchar(x)))))
  }
  char_pad_ascii(x, len) %||% paste0(x)
}

# ASCII values (no NA) cut or padded to one length; NULL when every value
# has that length already.
char_pad_ascii <- function(x, len) {
  # ASCII values: cut only when a value is longer than `len`
  n <- nchar(x)
  if (any(n > len)) {
    x <- substr(x, 1L, len)
    n <- pmin(n, len)
  } else if (all(n == len)) {
    return(NULL)
  }
  k <- pmax(0L, len - n)
  # short lengths: the blanks are looked up (strrep() per value is slower)
  if (len <= 256L) {
    return(paste0(x, strrep(" ", seq.int(0L, max(0L, len)))[k + 1L]))
  }
  paste0(x, strrep(" ", k))
}

# Sum statement ------------------------------------------------------------------------

#' Runtime helper: Implicit numeric-to-character conversion of a function argument.
#'
#' Implicit numeric-to-character conversion of a function argument.
#'
#' @param x Numeric value used where a character value is expected; it is written with the BEST12. format, right-aligned in 12 columns, and a missing value becomes `.`.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Used by translated code; not a SAS function.
#' @example examples/sas_rt_cvt_n2c.R
#' @family internal functions
#' @keywords internal
#' @name sas_rt_cvt_n2c
NULL

#' @export
sas_rt_cvt_n2c <- function(x, len = NULL) {
  s <- fmt_best(x, 12L)
  if (is.null(len) || len >= 12L) {
    return(s)
  }
  # assigned to a shorter variable: the rightmost characters
  cut <- substr(s, 1L, 12L - len)
  if (any(grepl("[^ ]", cut))) {
    abort_unsupported(paste0(
      "a number whose BEST12. text is longer than the ",
      len,
      " characters of the variable it is assigned to"
    ))
  }
  substr(s, 12L - len + 1L, 12L)
}

#' Runtime helper: Implicit character-to-numeric conversion of a function argument.
#'
#' Implicit character-to-numeric conversion of a function argument.
#'
#' @param x Character value used where a number is expected. Leading and trailing blanks are ignored; a value that is not a valid number gives a missing result with a note in the log.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Used by translated code; not a SAS function.
#' @example examples/sas_rt_cvt_c2n.R
#' @family internal functions
#' @keywords internal
#' @name sas_rt_cvt_c2n
NULL

#' @export
sas_rt_cvt_c2n <- function(x, name = NULL, .at = NULL) {
  in_sub <- fn_in_session()
  if (!in_sub) {
    rt <- .fn_sink$state_new()
    old_rt <- .fn_sink$bind(rt)
    on.exit(.fn_sink$bind(old_rt), add = TRUE)
  }
  s <- strip_both(x)
  ok <- grepl("^[-+]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eE][-+]?[0-9]+)?$", s)
  out <- rep(NA_real_, length(s))
  out[ok] <- as.numeric(s[ok])
  bad <- !ok & nzchar(s) & s != "."
  if (any(bad)) {
    value <- s[which(bad)[1]]
    if (is.null(name)) {
      .fn_sink$event("data.invalid_numeric_value", at = .at, value = value)
    } else {
      .fn_sink$event("data.invalid_numeric", at = .at, name = name, value = value)
    }
  }
  if (!in_sub) {
    fn_layer_data_errors(rt, "cvt_c2n")
  }
  out
}
