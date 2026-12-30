# The value layer: SAS operators and value rules as R functions --------------
#
# A pure vector function with SAS value semantics and no hidden state (no
# session, log context, program data vector or loop state) is public: the
# comparison, logical and arithmetic operators, concatenation, the MIN and MAX
# operators, FIRST./LAST. flags, LAG/DIF over a whole vector, the assignment to
# a character variable and the running total of a sum statement.  Translated
# code calls the same functions.  Anything that touches engine, session, log or
# PDV state stays a sas_rt_* helper.
#
# One kernel per operation.  The public arithmetic operators also take the
# execution arguments `.at` (the place of the operator), `.exact` and `.gen_*`;
# they record the place of their missing-value and math NOTEs in the log of
# the step.  A call that needs no place (a hand-written step, the tidy form of
# a script) uses the same public name without `.at`.
#
# Every public function passes the checker of the function layer
# (zzz_fn_layer.R, fn_layer_value_wrap()): inside a submission or a step form
# its data errors go to the log of the step, in plain R they are warnings of
# class `sasonr_data_error`.  Values never depend on the context.
#
# Results are SAS values: a comparison or a logical operator gives the number
# 1 or 0 (never missing), as in a SAS program; sas_true() turns a SAS value
# into R's TRUE/FALSE for filter() and if_else().

# Arguments --------------------------------------------------------------------

# A SAS value given to a public function: a numeric or a character vector; a
# logical vector counts as numeric (NA is the missing value, TRUE/FALSE are 1
# and 0).
val_arg <- function(x, arg, fn) {
  if (is.double(x)) {
    return(x)
  }
  if (is.character(x)) {
    # a character value is never missing in SAS: NA is the blank value
    return(chr_blank_na(x))
  }
  if (is.logical(x) || is.integer(x)) {
    return(as.numeric(x))
  }
  rlang::abort(
    sprintf("`%s` of `%s()` must be a numeric or a character vector.", arg, fn),
    class = "sasonr_error"
  )
}

# A numeric value given to an arithmetic operator.
num_arg <- function(x, arg, fn) {
  if (is.double(x)) {
    return(x)
  }
  if (is.logical(x) || is.integer(x)) {
    return(as.numeric(x))
  }
  rlang::abort(
    sprintf("`%s` of `%s()` must be a numeric vector.", arg, fn),
    class = "sasonr_error"
  )
}

# The flag `colon` of a comparison.
colon_arg <- function(colon, fn) {
  if (!isTRUE(colon) && !isFALSE(colon)) {
    rlang::abort(sprintf("`colon` of `%s()` must be TRUE or FALSE.", fn), class = "sasonr_error")
  }
  colon
}

# Comparisons --------------------------------------------------------------------

# The three-way comparison (sas_cmp(), below) of two SAS values, with the
# colon modifier when `colon` is TRUE: -1, 0 or 1 per value.
cmp3 <- function(x, y, colon, fn, sub0 = FALSE) {
  if (!is.double(x)) {
    x <- val_arg(x, "x", fn)
  }
  if (!is.double(y)) {
    y <- val_arg(y, "y", fn)
  }
  if (identical(colon, FALSE)) {
    return(sas_cmp(x, y, sub0))
  }
  if (!isTRUE(colon_arg(colon, fn))) {
    return(sas_cmp(x, y, sub0))
  }
  ab <- colon_cut(x, y)
  sas_cmp(ab[[1]], ab[[2]])
}

# The colon modifier (`s =: 'AB'`): both values cut to the shorter length,
# counted in bytes (byte text: the cut may split a character).
colon_cut <- function(x, y) {
  if (!is.character(x) || !is.character(y)) {
    abort_unsupported_construct("the colon modifier on a comparison of numeric values")
  }
  ab <- recycle2(x, y)
  if (any(chr_wide(ab[[1]]) | chr_wide(ab[[2]]), na.rm = TRUE)) {
    ab <- lapply(ab, chr_to_bytes)
  }
  len <- pmin(nchar(ab[[1]]), nchar(ab[[2]]))
  list(substr(ab[[1]], 1L, len), substr(ab[[2]], 1L, len))
}

# The comparison operator `op` (sas_rt_chain()): 1 or 0.
cmp_value <- function(op, x, y, colon, fn) {
  r <- cmp3(x, y, colon, fn, sub0 = TRUE)
  as.numeric(switch(
    op,
    "=" = r == 0L,
    "^=" = r != 0L,
    "<" = r < 0L,
    "<=" = r <= 0L,
    ">" = r > 0L,
    ">=" = r >= 0L
  ))
}

#' SAS comparison operators
#'
#' `sas_eq(x, y)` is the SAS comparison `x = y`; `sas_ne()`, `sas_lt()`,
#' `sas_le()`, `sas_gt()` and `sas_ge()` are `^=`, `<`, `<=`, `>` and `>=`.
#' They compare by the documented rules of the SAS language:
#'
#' * A missing value is smaller than every number. The special missing
#'   values sort in their documented order: `._` first, then `.`, then `.A` to `.Z`.
#' * A missing value equals a missing value of the same kind: `.` equals
#'   `.`, `.A` equals `.A`, and `.A` does not equal `.`.
#' * A number below the smallest normal number (about `2.2e-308`) compares
#'   as 0 with any other number. Two such numbers compared with each other
#'   are not supported.
#' * Character values are compared without their trailing blanks, so
#'   `"AB  "` equals `"AB"`. A character variable holds its value padded
#'   with blanks to its length. Characters are ordered by their bytes.
#' * The result is the number 1 (true) or 0 (false), never missing, as in a
#'   SAS program. Use [sas_true()] to get `TRUE`/`FALSE` for `filter()` or
#'   `if_else()`.
#' * A character `NA` is the blank value `" "` (a sasonr character value is never
#'   missing): `sas_eq(NA_character_, " ")` is 1.
#'
#' Do not subset with the result directly: `df[sas_eq(df$x, "A"), ]` indexes
#' the rows by the numbers 1 and 0 (row 1 for every match, no row for the
#' others), not by a condition. Write `df[sas_true(sas_eq(df$x, "A")), ]` or
#' `dplyr::filter(df, sas_true(sas_eq(x, "A")))`.
#'
#' `colon = TRUE` is the colon modifier (`=:`, `<:` ...): both values are cut
#' to the length of the shorter one before the comparison, so
#' `sas_eq(x, "AB", colon = TRUE)` is true for every value that starts with
#' `"AB"`. Lengths count bytes. It compares character values only.
#'
#' A character value compared with a numeric value fails (in a SAS program
#' one of them is converted, with a NOTE; write the conversion in R).
#'
#' @param x,y Two character vectors or two numeric vectors; a value of
#'   length 1 is recycled. A logical vector counts as numeric (`NA` is the
#'   missing value).
#' @param colon `TRUE` for the colon modifier.
#' @return A numeric vector of 1 and 0.
#' @family SAS operators and values
#' @examples
#' # trailing blanks do not count
#' sas_eq("AB  ", "AB")
#' # 1
#' # a missing value is smaller than every number
#' sas_lt(NA, -1e300)
#' # 1
#' # a missing value equals a missing value of the same kind
#' sas_eq(c(NA, 1), NA)
#' # 1 0
#' sas_eq(sas_na(".A"), NA)
#' # 0
#' # the colon modifier: compare the prefixes
#' sas_eq(c("ABC", "AXC"), "AB", colon = TRUE)
#' # 1 0
#' # keep the rows where a padded value equals "AB"
#' df <- data.frame(x = c("AB  ", "CD  "))
#' dplyr::filter(df, sas_true(sas_eq(x, "AB")))
#' @export
sas_eq <- function(x, y, colon = FALSE) {
  # two numbers (row-wise code): no argument checks
  if (is.double(x) && is.double(y) && identical(colon, FALSE)) {
    # one number each, neither missing, 0 or normal: the first branch of
    # sas_cmp() written out (one call less per comparison in the row loop)
    if (
      length(x) == 1L &&
        length(y) == 1L &&
        !is.na(x) &&
        !is.na(y) &&
        !is.object(x) &&
        !is.object(y) &&
        (x == 0 || abs(x) >= sas_double_min) &&
        (y == 0 || abs(y) >= sas_double_min)
    ) {
      return(as.numeric(as.integer(sign(x - y)) == 0L))
    }
    return(as.numeric(sas_cmp(x, y, sub0 = TRUE) == 0L))
  }
  as.numeric(cmp3(x, y, colon, "sas_eq", sub0 = TRUE) == 0L)
}

#' @rdname sas_eq
#' @export
sas_ne <- function(x, y, colon = FALSE) {
  # two numbers (row-wise code): no argument checks
  if (is.double(x) && is.double(y) && identical(colon, FALSE)) {
    # one number each, neither missing, 0 or normal: the first branch of
    # sas_cmp() written out (one call less per comparison in the row loop)
    if (
      length(x) == 1L &&
        length(y) == 1L &&
        !is.na(x) &&
        !is.na(y) &&
        !is.object(x) &&
        !is.object(y) &&
        (x == 0 || abs(x) >= sas_double_min) &&
        (y == 0 || abs(y) >= sas_double_min)
    ) {
      return(as.numeric(as.integer(sign(x - y)) != 0L))
    }
    return(as.numeric(sas_cmp(x, y, sub0 = TRUE) != 0L))
  }
  as.numeric(cmp3(x, y, colon, "sas_ne", sub0 = TRUE) != 0L)
}

#' @rdname sas_eq
#' @export
sas_lt <- function(x, y, colon = FALSE) {
  # two numbers (row-wise code): no argument checks
  if (is.double(x) && is.double(y) && identical(colon, FALSE)) {
    # one number each, neither missing, 0 or normal: the first branch of
    # sas_cmp() written out (one call less per comparison in the row loop)
    if (
      length(x) == 1L &&
        length(y) == 1L &&
        !is.na(x) &&
        !is.na(y) &&
        !is.object(x) &&
        !is.object(y) &&
        (x == 0 || abs(x) >= sas_double_min) &&
        (y == 0 || abs(y) >= sas_double_min)
    ) {
      return(as.numeric(as.integer(sign(x - y)) < 0L))
    }
    return(as.numeric(sas_cmp(x, y, sub0 = TRUE) < 0L))
  }
  as.numeric(cmp3(x, y, colon, "sas_lt", sub0 = TRUE) < 0L)
}

#' @rdname sas_eq
#' @export
sas_le <- function(x, y, colon = FALSE) {
  # two numbers (row-wise code): no argument checks
  if (is.double(x) && is.double(y) && identical(colon, FALSE)) {
    # one number each, neither missing, 0 or normal: the first branch of
    # sas_cmp() written out (one call less per comparison in the row loop)
    if (
      length(x) == 1L &&
        length(y) == 1L &&
        !is.na(x) &&
        !is.na(y) &&
        !is.object(x) &&
        !is.object(y) &&
        (x == 0 || abs(x) >= sas_double_min) &&
        (y == 0 || abs(y) >= sas_double_min)
    ) {
      return(as.numeric(as.integer(sign(x - y)) <= 0L))
    }
    return(as.numeric(sas_cmp(x, y, sub0 = TRUE) <= 0L))
  }
  as.numeric(cmp3(x, y, colon, "sas_le", sub0 = TRUE) <= 0L)
}

#' @rdname sas_eq
#' @export
sas_gt <- function(x, y, colon = FALSE) {
  # two numbers (row-wise code): no argument checks
  if (is.double(x) && is.double(y) && identical(colon, FALSE)) {
    # one number each, neither missing, 0 or normal: the first branch of
    # sas_cmp() written out (one call less per comparison in the row loop)
    if (
      length(x) == 1L &&
        length(y) == 1L &&
        !is.na(x) &&
        !is.na(y) &&
        !is.object(x) &&
        !is.object(y) &&
        (x == 0 || abs(x) >= sas_double_min) &&
        (y == 0 || abs(y) >= sas_double_min)
    ) {
      return(as.numeric(as.integer(sign(x - y)) > 0L))
    }
    return(as.numeric(sas_cmp(x, y, sub0 = TRUE) > 0L))
  }
  as.numeric(cmp3(x, y, colon, "sas_gt", sub0 = TRUE) > 0L)
}

#' @rdname sas_eq
#' @export
sas_ge <- function(x, y, colon = FALSE) {
  # two numbers (row-wise code): no argument checks
  if (is.double(x) && is.double(y) && identical(colon, FALSE)) {
    # one number each, neither missing, 0 or normal: the first branch of
    # sas_cmp() written out (one call less per comparison in the row loop)
    if (
      length(x) == 1L &&
        length(y) == 1L &&
        !is.na(x) &&
        !is.na(y) &&
        !is.object(x) &&
        !is.object(y) &&
        (x == 0 || abs(x) >= sas_double_min) &&
        (y == 0 || abs(y) >= sas_double_min)
    ) {
      return(as.numeric(as.integer(sign(x - y)) >= 0L))
    }
    return(as.numeric(sas_cmp(x, y, sub0 = TRUE) >= 0L))
  }
  as.numeric(cmp3(x, y, colon, "sas_ge", sub0 = TRUE) >= 0L)
}

#' SAS IN and BETWEEN-AND operators
#'
#' `sas_in(x, set)` is the SAS operator `x in (...)`: 1 where `x` equals one
#' of the values of `set`, 0 elsewhere. Values compare as [sas_eq()] compares
#' them (trailing blanks do not count, missing values of the same kind are
#' equal). `colon = TRUE` is `IN:`, which compares prefixes: `x in: ('A',
#' 'B')` is `(x =: 'A') or (x =: 'B')`.
#'
#' `sas_between(x, lo, hi)` is `x between lo and hi`: 1 where `x` lies in the
#' range from the smaller bound to the larger one, bounds included, so the
#' bounds may come in either order. Missing values sort lowest, as in
#' [sas_lt()]; special missing values sort among themselves, below every
#' number.
#'
#' @param x A character or numeric vector.
#' @param set The values of the list: a vector or a list of values of the
#'   type of `x`.
#' @param colon `TRUE` for `IN:` (character values only).
#' @param lo,hi The bounds, of the type of `x`; recycled.
#' @return A numeric vector of 1 and 0.
#' @family SAS operators and values
#' @examples
#' sas_in(c("A  ", "C"), c("A", "B"))
#' # 1 0
#' # IN: compares prefixes
#' sas_in(c("AB1", "C"), c("AB", "X"), colon = TRUE)
#' # 1 0
#' # missing values sort lowest; the bounds may come in either order
#' sas_between(c(NA, 2, 5), 3, 1)
#' # 0 1 0
#' @export
sas_in <- function(x, set, colon = FALSE) {
  x <- val_arg(x, "x", "sas_in")
  colon <- colon_arg(colon, "sas_in")
  if (!is.atomic(set) && !is.list(set)) {
    rlang::abort(
      "`set` of `sas_in()` must be a vector or a list of values.",
      class = "sasonr_error"
    )
  }
  res <- rep(FALSE, length(x))
  for (v in set) {
    v <- val_arg(v, "set", "sas_in")
    res <- res | cmp3(x, v, colon, "sas_in") == 0L
  }
  as.numeric(res)
}

#' @rdname sas_in
#' @export
sas_between <- function(x, lo, hi) {
  x <- val_arg(x, "x", "sas_between")
  lo <- val_arg(lo, "lo", "sas_between")
  hi <- val_arg(hi, "hi", "sas_between")
  n <- if (length(x) == 0 || length(lo) == 0 || length(hi) == 0) {
    0L
  } else {
    max(length(x), length(lo), length(hi))
  }
  x <- rep_len(x, n)
  lo <- rep_len(lo, n)
  hi <- rep_len(hi, n)
  sw <- sas_cmp(lo, hi) > 0L
  l <- lo
  h <- hi
  l[sw] <- hi[sw]
  h[sw] <- lo[sw]
  as.numeric(sas_cmp(x, l) >= 0L & sas_cmp(x, h) <= 0L)
}

# Logic --------------------------------------------------------------------------

#' SAS logical operators and truth values
#'
#' `sas_true(x)` is the truth value of a SAS expression, as an IF statement
#' sees it: a missing value and 0 are false, every other number is true. It
#' returns `TRUE`/`FALSE`, for `filter()`, `if_else()` or `if`.
#'
#' `sas_and(x, y)`, `sas_or(x, y)` and `sas_not(x)` are the operators `AND`
#' (`&`), `OR` (`|`) and `NOT` (`^`). They take truth values as `sas_true()`
#' does and give the number 1 or 0, never missing: `. and 1` is 0, `not .`
#' is 1. Both operands are evaluated.
#' Like the comparisons, they give numbers: subset rows with
#' `sas_true(sas_and(x, y))`, not with the 1/0 result itself.
#'
#' A character value used as a condition fails (in a SAS program it is
#' converted to a number, with a NOTE).
#'
#' @param x,y Numeric vectors (a logical vector is taken as it is: `NA` is
#'   false); a value of length 1 is recycled.
#' @return `sas_true()`: a logical vector without `NA`. The operators: a
#'   numeric vector of 1 and 0.
#' @family SAS operators and values
#' @examples
#' # a missing value and 0 are false
#' sas_true(c(1, 0, NA, -2))
#' # TRUE FALSE FALSE TRUE
#' sas_and(c(1, NA), 1)
#' # 1 0
#' sas_or(NA, 0)
#' # 0
#' sas_not(c(0, NA, 3))
#' # 1 1 0
#' @export
sas_true <- function(x) {
  # one number without attributes, not missing, 0 or normal (row-wise code)
  if (is.double(x) && length(x) == 1L && is.null(attributes(x)) && !is.na(x)) {
    if (x == 0) {
      return(FALSE)
    }
    if (abs(x) >= sas_double_min) {
      return(TRUE)
    }
  }
  truth(x, substitute(x))
}

# Calls whose value is 0 or 1 (never missing, never a subnormal number): the
# comparisons and logic operators.  Their operands were checked inside them.
true01_calls <- c(
  "sas_eq",
  "sas_ne",
  "sas_lt",
  "sas_le",
  "sas_gt",
  "sas_ge",
  "sas_in",
  "sas_between",
  "sas_and",
  "sas_or",
  "sas_not",
  "sas_true",
  "sas_fn_missing",
  "sas_rt_chain"
)

# Whether the expression `e` (unevaluated) is a call of true01_calls, also
# the body of a function `function(.i) <call>` (the masked form).
is_true01_expr <- function(e) {
  if (is.function(e)) {
    e <- body(e)
  }
  is.call(e) && is.symbol(e[[1]]) && as.character(e[[1]]) %in% true01_calls
}

# The truth value of `x`, a vector; `e`: the expression that gave it (its
# subnormal scan is skipped for a value of 0 or 1 by construction).
truth <- function(x, e = NULL) {
  if (is.logical(x)) {
    # (without NA and attributes: the vector itself)
    if (!anyNA(x) && is.null(attributes(x))) {
      return(x)
    }
    return(!is.na(x) & x)
  }
  if (is.double(x) && !is.object(x) && is_true01_expr(e)) {
    return(!is.na(x) & x != 0)
  }
  if (is.character(x)) {
    abort_unsupported_construct("character value used as a condition")
  }
  if (!is.double(x) && !is.integer(x)) {
    rlang::abort("`x` of `sas_true()` must be a numeric or logical vector.", class = "sasonr_error")
  }
  if (has_subnormal(x)) {
    abort_subnormal("a condition")
  }
  !is.na(x) & x != 0
}

#' @rdname sas_true
#' @export
sas_not <- function(x) as.numeric(!truth1(x, substitute(x)))

#' @rdname sas_true
#' @param pre The values of the LAG / DIF calls of `y` when `y` is a function.
#' @export
sas_and <- function(x, y, pre = NULL) {
  if (is.function(y)) {
    return(sc_logic(truth1(x, substitute(x)), y, pre, decide = FALSE))
  }
  as.numeric(truth1(x, substitute(x)) & truth1(y, substitute(y)))
}

#' @rdname sas_true
#' @export
sas_or <- function(x, y, pre = NULL) {
  if (is.function(y)) {
    return(sc_logic(truth1(x, substitute(x)), y, pre, decide = TRUE))
  }
  as.numeric(truth1(x, substitute(x)) | truth1(y, substitute(y)))
}

# sas_true() of `x` given the expression `e` that gave it.
truth1 <- function(x, e) {
  if (is.double(x) && length(x) == 1L && is.null(attributes(x)) && !is.na(x)) {
    if (x == 0) {
      return(FALSE)
    }
    if (abs(x) >= sas_double_min) {
      return(TRUE)
    }
  }
  truth(x, e)
}

# Arithmetic ---------------------------------------------------------------------

# The kernels.  `.at`: c(line, column) of the operator (the place of its
# missing-value NOTE), NULL without a place; `.exact`: FALSE when vectorised
# code may over-count (the step is re-run row by row); `.gen_a`, `.gen_b`: the
# operand is the missing result of an earlier operation, whose place was
# already recorded.

# + - * (`op`): a missing operand gives a missing result (counted for the
# NOTE); special missing values and overflow give `.`.
# Length of the result of a vectorised binary operation: a zero-length operand
# gives zero rows (rep_len(x, 1) on a zero-length x would give NA).
recycled_n <- function(a, b) {
  if (length(a) == 0L || length(b) == 0L) 0L else max(length(a), length(b))
}

op_arith <- function(a, b, op, .at = NULL, .exact = TRUE, .gen_a = FALSE, .gen_b = FALSE) {
  r <- switch(op, "+" = a + b, "-" = a - b, "*" = a * b)
  # two numbers, neither missing, and a finite result that is 0 or normal
  # (row-wise code)
  if (
    is.double(r) &&
      length(r) == 1L &&
      !is.object(r) &&
      is.finite(r) &&
      (r == 0 || abs(r) >= sas_double_min) &&
      !is.na(a) &&
      !is.na(b) &&
      (a == 0 || abs(a) >= sas_double_min) &&
      (b == 0 || abs(b) >= sas_double_min)
  ) {
    return(r)
  }
  # one number each, one or both missing, the other 0, normal or missing
  # (row-wise code): a missing result, its place counted (mv_count1())
  if (
    length(r) == 1L &&
      is.double(a) &&
      is.double(b) &&
      length(a) == 1L &&
      length(b) == 1L &&
      !is.object(a) &&
      !is.object(b) &&
      (is.na(a) || is.na(b)) &&
      (is.na(a) || a == 0 || abs(a) >= sas_double_min) &&
      (is.na(b) || b == 0 || abs(b) >= sas_double_min) &&
      is.logical(.gen_a) &&
      length(.gen_a) == 1L &&
      is.logical(.gen_b) &&
      length(.gen_b) == 1L &&
      mv_at_ok(.at)
  ) {
    ma <- is.na(a)
    mb <- is.na(b)
    if (!(.gen_a && ma) && !(.gen_b && mb)) {
      .fn_sink$mv_count1(.at, .exact)
    }
    return(NA_real_)
  }
  if (anyNA(a) || anyNA(b)) {
    n <- recycled_n(a, b)
    ma <- rep_len(is.na(a), n)
    mb <- rep_len(is.na(b), n)
    # rows where a missing operand is the missing result of an earlier operation are not counted
    cnt <- (ma | mb) & !(.gen_a & ma) & !(.gen_b & mb)
    if (any(cnt)) .fn_sink$mv_count(.at, ifelse(cnt, NA_real_, 0), .exact = .exact)
  }
  r <- subnormal_arith(a, b, r, op, .at)
  sas_rt_num(r, .at)
}

# Operands and results of + - * / ** below the smallest normal number
# (has_subnormal(), operators.R).  Supported: a positive subnormal number plus
# +0 is +0 (HEX16. input + 0), and a result of * or / below it from normal
# operands is a zero of its sign (CONSTANT('SMALL') * 0.25, / 4).  Any other
# subnormal operand or result fails loud.  `r` is the raw result.
subnormal_arith <- function(a, b, r, op, .at) {
  sa <- has_subnormal(a)
  sb <- has_subnormal(b)
  if (sa || sb) {
    n <- length(r)
    aa <- rep_len(as.numeric(a), n)
    bb <- rep_len(as.numeric(b), n)
    sub_a <- !is.na(aa) & aa != 0 & abs(aa) < sas_double_min
    sub_b <- !is.na(bb) & bb != 0 & abs(bb) < sas_double_min
    pzero <- function(v) !is.na(v) & v == 0 & 1 / v > 0
    plus0 <- op == "+" & ((sub_a & aa > 0 & pzero(bb)) | (sub_b & bb > 0 & pzero(aa)))
    if (any((sub_a | sub_b) & !plus0)) {
      abort_subnormal(paste("the operator", op), .at)
    }
    r[plus0] <- 0
  }
  if (has_subnormal(r)) {
    if (!op %in% c("*", "/")) {
      abort_subnormal(paste("a result of the operator", op), .at)
    }
    r <- flush_subnormal(r)
  }
  r
}

# /: division by 0 is a data error (NOTE, _ERROR_) with a missing result.
op_div <- function(a, b, .at = NULL, .exact = TRUE, .gen_a = FALSE, .gen_b = FALSE) {
  # two numbers, neither missing, operands 0 or normal, a divisor other than
  # 0 and a finite result that is 0 or normal (row-wise code): the quotient
  if (
    is.double(a) &&
      is.double(b) &&
      length(a) == 1L &&
      length(b) == 1L &&
      !is.na(a) &&
      is.finite(a) &&
      is.finite(b) &&
      b != 0 &&
      (a == 0 || abs(a) >= sas_double_min) &&
      abs(b) >= sas_double_min
  ) {
    r <- a / b
    if (!is.object(r) && is.finite(r) && (r == 0 || abs(r) >= sas_double_min)) {
      return(r)
    }
  }
  if (anyNA(a) || anyNA(b)) {
    n <- recycled_n(a, b)
    ma <- rep_len(is.na(a), n)
    mb <- rep_len(is.na(b), n)
    # rows where a missing operand is the missing result of an earlier operation
    # are not counted (the place of that operation was already recorded)
    cnt <- (ma | mb) & !(.gen_a & ma) & !(.gen_b & mb)
    if (any(cnt)) .fn_sink$mv_count(.at, ifelse(cnt, NA_real_, 0), .exact = .exact)
  }
  zero <- !is.na(b) & b == 0
  dz <- zero & !is.na(a)
  if (any(dz)) {
    .fn_sink$event("op.div_zero", at = .at)
    # the place is also listed in the step's "Mathematical operations could
    # not be performed" NOTE
    if (length(.at) >= 2L && !anyNA(.at)) .fn_sink$place("math.failed", at = .at, n = sum(dz))
  }
  bb <- rep_len(b, recycled_n(a, b))
  bb[rep_len(zero, length(bb))] <- NA_real_
  sas_rt_num(subnormal_arith(a, bb, a / bb, "/", .at), .at)
}

# **: 0**0, 0**-n and a negative base with a non-integer exponent are invalid
# (NOTE, _ERROR_, a missing result).
op_pow <- function(a, b, .at = NULL, .exact = TRUE, .count = TRUE) {
  # ** records its place also when an operand is a generated missing value
  # ((a + b) ** 2); `.count = FALSE`: counted by the caller (sas_rt_zop())
  if (.count && (anyNA(a) || anyNA(b))) {
    .fn_sink$mv_count(.at, a, b, .exact = .exact)
  }
  # 0**0, 0**-n and a negative base with a non-integer exponent: an invalid
  # argument (NOTE, _ERROR_) and a mathematical operation that could not be
  # performed at the place of the operator
  bad <- !is.na(a) & !is.na(b) & ((a == 0 & b <= 0) | (a < 0 & b != trunc(b)))
  if (any(bad)) {
    .fn_sink$event("op.pow_invalid", at = .at)
    note_math(.at, sum(bad))
  }
  x <- a^b
  x[rep_len(bad, length(x))] <- NA_real_
  out <- sas_rt_num(subnormal_arith(a, b, x, "**", .at), .at)
  out[is.na(a) | is.na(b)] <- NA_real_
  out
}

# Unary minus: SAS records the place at the operand's position, and only when
# the operand is missing but not the missing result of an earlier operation
# (-(a + b) records the "+", not the minus).
op_neg <- function(x, .at = NULL, .exact = TRUE, .gen_a = FALSE) {
  if (anyNA(x)) {
    cnt <- is.na(x) & !.gen_a
    if (any(cnt)) .fn_sink$mv_count(.at, ifelse(cnt, NA_real_, 0), .exact = .exact)
  }
  if (has_subnormal(x)) {
    abort_subnormal("the unary minus", .at)
  }
  sas_rt_num(-x, .at)
}

#' SAS arithmetic operators
#'
#' `sas_add(x, y)`, `sas_sub()`, `sas_mul()`, `sas_div()` and `sas_pow()` are
#' the SAS operators `+`, `-`, `*`, `/` and `**`; `sas_neg(x)` is the prefix
#' minus `-x`. They differ from R's operators where sasonr values differ:
#'
#' * A missing operand gives a missing result. A special missing value
#'   (`.A`) gives the ordinary missing value `.`.
#' * Division by 0 gives a missing value and is a data error ("Division by
#'   zero detected").
#' * `0 ** 0`, `0` to a negative power and a negative number to a
#'   non-integer power give a missing value and are data errors.
#' * A result too large for a number (overflow) gives a missing value and
#'   is a data error ("A number has become too large").
#'
#' A data error is a warning of class `sasonr_data_error` that carries the
#' text of the NOTE; inside a submission or a DATA step function it is written to
#' the log of the step instead.
#'
#' @param x,y Numeric vectors; a value of length 1 is recycled. A logical
#'   vector counts as numeric (`NA` is the missing value).
#' @param .at,.exact,.gen_a,.gen_b Used by translated code: the place
#'   `c(line, column)` of the operator for the NOTEs of the step, `FALSE` when
#'   vectorised code may over-count, and whether an operand is the missing
#'   result of an earlier operation (not counted again). Leave them out in
#'   your own code.
#' @return A numeric vector.
#' @family SAS operators and values
#' @examples
#' sas_add(c(1, NA), 2)
#' # 3 NA
#' # a special missing value gives the ordinary missing value
#' sas_mul(sas_na(".A"), 2)
#' # NA (.)
#' # division by 0: a missing value and a data error
#' tryCatch(sas_div(1, 0), sasonr_data_error = function(e) conditionMessage(e))
#' # "NOTE: Division by zero detected."
#' sas_pow(-8, 1 / 3) |> suppressWarnings()
#' # NA
#' sas_neg(c(2, NA))
#' # -2 NA
#' @export
sas_add <- function(x, y, .at = NULL, .exact = TRUE, .gen_a = FALSE, .gen_b = FALSE) {
  if (!is.double(x) || !is.double(y)) {
    x <- num_arg(x, "x", "sas_add")
    y <- num_arg(y, "y", "sas_add")
  }
  op_arith(x, y, "+", .at, .exact, .gen_a, .gen_b)
}

#' @rdname sas_add
#' @export
sas_sub <- function(x, y, .at = NULL, .exact = TRUE, .gen_a = FALSE, .gen_b = FALSE) {
  if (!is.double(x) || !is.double(y)) {
    x <- num_arg(x, "x", "sas_sub")
    y <- num_arg(y, "y", "sas_sub")
  }
  op_arith(x, y, "-", .at, .exact, .gen_a, .gen_b)
}

#' @rdname sas_add
#' @export
sas_mul <- function(x, y, .at = NULL, .exact = TRUE, .gen_a = FALSE, .gen_b = FALSE) {
  if (!is.double(x) || !is.double(y)) {
    x <- num_arg(x, "x", "sas_mul")
    y <- num_arg(y, "y", "sas_mul")
  }
  op_arith(x, y, "*", .at, .exact, .gen_a, .gen_b)
}

#' @rdname sas_add
#' @export
sas_div <- function(x, y, .at = NULL, .exact = TRUE, .gen_a = FALSE, .gen_b = FALSE) {
  if (!is.double(x) || !is.double(y)) {
    x <- num_arg(x, "x", "sas_div")
    y <- num_arg(y, "y", "sas_div")
  }
  op_div(x, y, .at, .exact, .gen_a, .gen_b)
}

#' @rdname sas_add
#' @export
sas_pow <- function(x, y, .at = NULL, .exact = TRUE) {
  if (!is.double(x) || !is.double(y)) {
    x <- num_arg(x, "x", "sas_pow")
    y <- num_arg(y, "y", "sas_pow")
  }
  op_pow(x, y, .at, .exact)
}

#' @rdname sas_add
#' @export
sas_neg <- function(x, .at = NULL, .exact = TRUE, .gen_a = FALSE) {
  op_neg(num_arg(x, "x", "sas_neg"), .at, .exact, .gen_a)
}

# Concatenation, MIN and MAX operators ----------------------------------------------

#' SAS concatenation, MIN and MAX operators
#'
#' `sas_concat(x, y)` is the SAS operator `x || y`: the values joined as they
#' are, trailing blanks included. A number is first written with the format
#' BEST12., right-aligned in 12 characters (the documented conversion). A
#' character `NA` is the blank value `" "`: `sas_concat(NA_character_, "a")`
#' is `" a"`.
#'
#' There is no infix form: sasonr's `||` binds more loosely than arithmetic
#' (`a || b + 1` is `a || (b + 1)`), while an R operator `%...%` binds more
#' tightly than `+`, which would silently change results.
#'
#' `sas_max_op(x, y)` and `sas_min_op(x, y)` are the operators `<>` (MAX) and
#' `><` (MIN). Unlike the functions MAX and MIN, they do not skip missing
#' values: a missing value is smaller than every number, so `. >< 1` is `.`
#' and `. <> 1` is 1. Character values compare as [sas_eq()] compares them.
#'
#' @param x,y Two character vectors or two numeric vectors (`sas_concat()`
#'   also takes numbers); a value of length 1 is recycled.
#' @return `sas_concat()`: a character vector. `sas_max_op()` and
#'   `sas_min_op()`: a vector of the type of `x`.
#' @family SAS operators and values
#' @examples
#' sas_concat("AB  ", "C")
#' # "AB  C"
#' sas_concat("n=", 5)
#' # "n=           5"
#' sas_min_op(c(NA, 3), 1)
#' # NA 1
#' sas_max_op(c(NA, 3), 1)
#' # 1 3
#' @export
sas_concat <- function(x, y) {
  x <- val_arg(x, "x", "sas_concat")
  y <- val_arg(y, "y", "sas_concat")
  if (!length(x) || !length(y)) {
    return(character())
  }
  paste0(as_concat_chr(x), as_concat_chr(y))
}

# An operand of ||: a number written with BEST12., a missing character value
# (NA from R) as the blank value (chr_blank_na()).
as_concat_chr <- function(x) {
  if (is.numeric(x)) {
    return(fmt_best(x, 12L))
  }
  chr_blank_na(x)
}

#' @rdname sas_concat
#' @export
sas_max_op <- function(x, y) {
  ab <- recycle2(val_arg(x, "x", "sas_max_op"), val_arg(y, "y", "sas_max_op"))
  ifelse(sas_cmp(ab[[1]], ab[[2]]) >= 0L, ab[[1]], ab[[2]])
}

#' @rdname sas_concat
#' @export
sas_min_op <- function(x, y) {
  ab <- recycle2(val_arg(x, "x", "sas_min_op"), val_arg(y, "y", "sas_min_op"))
  ifelse(sas_cmp(ab[[1]], ab[[2]]) <= 0L, ab[[1]], ab[[2]])
}

# A result too large for a number (overflow of an operator or of DIF), `n`
# values at place `.at`: per value the NOTE "A number has become too large"
# (at most 1000 are kept, as by the sink), the place in the step's
# "Mathematical operations could not be performed" NOTE, and `_ERROR_`.
note_too_large <- function(.at, n) {
  for (k in seq_len(n)) {
    if (!.fn_sink$event("num.too_large", at = .at)) {
      break
    }
  }
  note_math(.at, n)
}

# Comparisons -------------------------------------------------------------

recycle2 <- function(a, b) {
  n <- if (length(a) == 0 || length(b) == 0) 0L else max(length(a), length(b))
  list(rep_len(a, n), rep_len(b, n))
}

chr_cmp <- function(a, b) {
  # two plain ASCII values (row-wise code): the bytes, the shorter value
  # padded with blanks
  if (length(a) == 1L && length(b) == 1L && chr_ascii1(a) && chr_ascii1(b)) {
    return(chr_cmp1(a, b))
  }
  # many values against one: once per distinct value
  if (length(b) == 1L && !is.null(d <- chr_distinct(a)) && d$rep) {
    return(chr_distinct_map(d, chr_cmp_vec(d$u, b)))
  }
  if (length(a) == 1L && !is.null(d <- chr_distinct(b)) && d$rep) {
    return(chr_distinct_map(d, chr_cmp_vec(a, d$u)))
  }
  chr_cmp_vec(a, b)
}

chr_cmp1 <- function(a, b) {
  # the same bytes (two plain ASCII values)
  if (a == b) {
    return(0L)
  }
  ra <- charToRaw(a)
  rb <- charToRaw(b)
  na <- length(ra)
  nb <- length(rb)
  if (na < nb) {
    ra <- append(ra, rep(chr_blank_raw, nb - na))
  } else if (nb < na) {
    rb <- append(rb, rep(chr_blank_raw, na - nb))
  }
  k <- which(ra != rb)
  if (!length(k)) {
    return(0L)
  }
  k <- k[1L]
  if (ra[k] < rb[k]) -1L else 1L
}

chr_cmp_vec <- function(a, b) {
  # NA is the blank value
  ab <- recycle2(chr_rtrim(chr_blank_na(a)), chr_rtrim(chr_blank_na(b)))
  a <- ab[[1]]
  b <- ab[[2]]
  n <- length(a)
  out <- integer(n)
  neq <- which(a != b)
  if (length(neq) > 0) {
    x <- chr_order_key(c(a[neq], b[neq]))
    r <- integer(length(x))
    r[order(x, method = "radix")] <- seq_along(x)
    k <- length(neq)
    out[neq] <- ifelse(r[seq_len(k)] < r[k + seq_len(k)], -1L, 1L)
  }
  out
}

#' Three-way SAS comparison (missing sorts lowest)
#'
#' `sub0 = TRUE` (the comparison operators): a number below the smallest
#' normal number compared with a number that is not compares as a zero; two
#' such numbers compared with each other fail loud (not known).  Otherwise any
#' such number fails loud.
#' @keywords internal
sas_cmp <- function(a, b, sub0 = FALSE) {
  # two numbers, neither missing (row-wise code)
  if (
    is.double(a) &&
      is.double(b) &&
      length(a) == 1L &&
      length(b) == 1L &&
      !is.object(a) &&
      !is.object(b) &&
      !is.na(a) &&
      !is.na(b) &&
      (a == 0 || abs(a) >= sas_double_min) &&
      (b == 0 || abs(b) >= sas_double_min)
  ) {
    return(as.integer(sign(a - b)))
  }
  if (has_subnormal(a) || has_subnormal(b)) {
    if (!isTRUE(sub0)) {
      abort_subnormal("a comparison")
    }
    ab <- recycle2(a, b)
    a <- ab[[1]]
    b <- ab[[2]]
    sa <- !is.na(a) & a != 0 & abs(a) < sas_double_min
    sb <- !is.na(b) & b != 0 & abs(b) < sas_double_min
    if (any(sa & sb)) {
      abort_subnormal("a comparison")
    }
    a[sa] <- 0
    b[sb] <- 0
  }
  if (is.character(a) || is.character(b)) {
    if (!(is.character(a) && is.character(b))) {
      abort_unsupported_construct("comparison between character and numeric values")
    }
    return(chr_cmp(a, b))
  }
  ab <- recycle2(as.numeric(a), as.numeric(b))
  a <- ab[[1]]
  b <- ab[[2]]
  out <- as.integer(sign(a - b))
  ma <- is.na(a)
  mb <- is.na(b)
  if (any(ma | mb)) {
    ca <- sas_miss_code(a)
    cb <- sas_miss_code(b)
    out[ma & !mb] <- -1L
    out[!ma & mb] <- 1L
    both <- ma & mb
    out[both] <- as.integer(sign(ca[both] - cb[both]))
  }
  out
}

#' Comparison chain `a < b < c`: every operand is evaluated once
#'
#' An op ending in `:` is a colon (truncated) comparison.
#' @export
#' @keywords internal
sas_rt_chain <- function(args, ops) {
  res <- TRUE
  for (k in seq_along(ops)) {
    op <- ops[k]
    colon <- endsWith(op, ":")
    v <- cmp_value(sub(":", "", op, fixed = TRUE), args[[k]], args[[k + 1L]], colon, "sas_rt_chain")
    res <- res & sas_true(v)
  }
  as.numeric(res)
}

# AND / OR with a short circuit --------------------------------------------------

# AND / OR in a DATA step whose right operand can have an effect (a NOTE,
# _ERROR_, a missing-value place): the right operand is evaluated only where
# the left one does not decide the result (AND: where it is true; OR: where it
# is false).  `b`: function(i) or function(i, pre) giving the right operand on
# the rows `i` (TRUE: all rows; in the row loop one value); `pre`: the values
# of the LAG / DIF calls of the right operand, evaluated on every row (their
# queues are updated also where the operand is skipped).

sc_logic <- function(ta, b, pre, decide) {
  # the left operand first, then the LAG / DIF calls, also where the right
  # operand is skipped
  force(ta)
  force(pre)
  call_b <- function(i) truth1(if (is.null(pre)) b(i) else b(i, pre), b)
  if (length(ta) == 1L) {
    if (ta == decide) {
      return(as.numeric(decide))
    }
    return(as.numeric(call_b(TRUE)))
  }
  out <- as.numeric(ta)
  i <- which(ta != decide)
  if (length(i)) {
    out[i] <- as.numeric(call_b(i))
  }
  out
}

#' Normalise an arithmetic result: special missing values and overflow
#' (infinite results) become the ordinary missing value; each overflow is a
#' data error ("A number has become too large").
#' @export
#' @keywords internal
sas_rt_num <- function(x, .at = NULL) {
  # one finite number that is 0 or normal (row-wise code): unchanged
  if (
    is.double(x) &&
      length(x) == 1L &&
      !is.object(x) &&
      is.finite(x) &&
      (x == 0 || abs(x) >= sas_double_min)
  ) {
    return(x)
  }
  inf <- is.infinite(x)
  if (any(inf)) {
    note_too_large(.at, sum(inf))
  }
  x[is.na(x) | inf] <- NA_real_
  # a number below the smallest normal number: the operators flush the
  # results that are known (op_arith(), op_div()) before they get here
  if (has_subnormal(x)) {
    abort_subnormal("an arithmetic result", .at)
  }
  x
}

# The smallest normal double (CONSTANT('SMALL')).
sas_double_min <- 2.2250738585072014e-308

# Numbers below the smallest normal number (subnormal numbers, 0 < |x| <
# 2^-1022).  Only an informat that reads the bits (HEX16.) produces one.
# Supported: the results of *, / and SUM that fall below it are a zero of
# their sign, HEX16. keeps the bits, BESTw. and w.d write 0, and such a number
# plus +0 is +0.  Everything else with a subnormal operand,
# argument or result fails loud, at these choke points: the operators
# (operators.R), the comparisons (sas_cmp(), sas_true()), the function layer
# (fn_layer_check(), fn_layer_result(), fn_call()), the sum statement
# (sas_rt_sum_incr(), sas_rt_sum_total()) and the PROC SQL summary functions.

# Whether `x` holds a subnormal number.
has_subnormal <- function(x) {
  if (!is.double(x) || !length(x)) {
    return(FALSE)
  }
  if (length(x) == 1L) {
    return(!is.na(x) && x != 0 && abs(x) < sas_double_min)
  }
  a <- abs(x)
  # (one pass in C: most vectors have no number below the smallest normal
  # one, zeros apart; only then is each value tested.  Base min(), not
  # collapse::fmin(): a step that needs nothing from collapse does not load
  # it; `Inf` keeps an all-missing vector quiet)
  mn <- min(a, Inf, na.rm = TRUE)
  if (is.na(mn) || mn >= sas_double_min) {
    return(FALSE)
  }
  any(a < sas_double_min & a > 0, na.rm = TRUE)
}

# Fail loud for a subnormal number in `what`.
abort_subnormal <- function(what, .at = NULL) {
  abort_unsupported(
    paste0(what, " of a number below the smallest normal number (not known)"),
    .at[1] %||% NULL
  )
}

# Numbers below the smallest normal number become a zero of their sign (the
# results of *, / and SUM).
flush_subnormal <- function(x) {
  if (!has_subnormal(x)) {
    return(x)
  }
  sub <- which(!is.na(x) & x != 0 & abs(x) < sas_double_min)
  x[sub] <- x[sub] * 0
  x
}
