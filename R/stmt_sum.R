# The sum statement (`var + expr;`): running totals ---------------------------

#' Running total for a vectorised sum statement (`n + x;`)
#'
#' The accumulator after each row: the additions in row order in double
#' precision (as SUM(acc, x): a missing value counts as +0, both missing stay
#' missing); never cumsum(), which accumulates in extended precision.  With
#' `first` (the FIRST. flag of a reset `if first.g then n = init;`) the total
#' starts again at `init` on every row where the flag is set.  The additions
#' are those of [collapse::fcumsum()] over [sas_rt_sum_incr()].  An addition
#' that overflows (a data error in a SAS program) fails loud.
#' @param x,init,n,first,run,.at See [sas_rt_sum_incr()] and [sas_rt_sum_total()].
#' @export
#' @keywords internal
sas_rt_cumsum <- function(x, init, n, first = NULL, run = NULL, .at = NULL) {
  inc <- sas_rt_sum_incr(x, init, first, n, run = run, init = init, .at = .at)
  g <- if (!is.null(first)) sas_rt_runs(first)
  sas_rt_sum_total(collapse::fcumsum(inc, g = g, na.rm = TRUE), .at = .at)
}

#' Increments of a sum statement for collapse::fcumsum()
#'
#' `collapse::fcumsum(sas_rt_sum_incr(x, start, first), g = sas_rt_runs(first))`
#' is the running total of the sum statement `v + x;` whose accumulator is
#' `start` on the first row and on every row where `first` is set: the
#' (grouped) cumulative sum adds the increments in row order in double
#' precision, one addition per row, as the sum statement does.  A missing `x`
#' adds 0; the first row of each run carries `start + x` (the first addition
#' of the sum statement).  A missing `start` (`.`, reset with `v = .`) stays
#' missing while the values of the run are missing: those rows keep their
#' missing value (fcumsum with `na.rm = TRUE` leaves them and skips them), the
#' first value that is not missing starts the total at `0 + x`.  `start` must
#' not be -0 (fcumsum begins at +0).
#' @param x The values added (numeric, as long as the data).
#' @param start The accumulator before the first addition of a run.
#' @param first NULL or the FIRST. flag that starts a new run.
#' @param n The number of rows (`x` is recycled to it).
#' @param run NULL (the statement runs on every row) or a logical vector: the
#'   rows where it runs (inside IF/SELECT); the other rows add nothing.
#' @param init The accumulator before the first row when `first` is not set
#'   there (a reset under conditions, `if c then v = 0;`): the RETAIN value
#'   (not missing, not -0).
#' @param .at Source position `c(line, column)` of the sum statement.
#' @export
#' @keywords internal
sas_rt_sum_incr <- function(
  x,
  start,
  first = NULL,
  n = length(first %||% x),
  run = NULL,
  init = start,
  .at = NULL
) {
  x <- rep_len(as.numeric(x), n)
  start <- as.numeric(start)
  if (n == 0L) {
    return(x)
  }
  if (has_subnormal(x) || has_subnormal(start)) {
    abort_subnormal("a sum statement", .at)
  }
  # rows where the sum statement does not run (`run` not TRUE) add nothing
  skip <- if (is.null(run)) rep(FALSE, n) else !(rep_len(as.logical(run), n) %in% TRUE)
  if (is.na(start)) {
    # per run: the leading missing values keep the missing total (their kind
    # must be the total's), the first value that is not missing starts it;
    # a row where the statement does not run keeps the total as it is
    miss <- is.na(x) | skip
    g <- if (!is.null(first)) sas_rt_runs(first)
    seen <- collapse::fcumsum(as.integer(!miss), g = g) > 0L
    lead <- which(!seen & !skip)
    if (length(lead) && any(sas_miss_code(x[lead]) != sas_miss_code(start))) {
      abort_unsupported(
        "a sum statement adding a missing value of another kind to a missing total",
        .at[1] %||% NULL
      )
    }
    x[!seen & skip] <- start
    prev <- c(FALSE, seen[-n])
    if (!is.null(first)) {
      prev[as.logical(first)] <- FALSE
    }
    x[seen & miss] <- 0
    on <- which(seen & !prev)
    x[on] <- 0 + x[on]
    return(x)
  }
  if (start == 0 && 1 / start < 0) {
    abort_unsupported("a sum statement whose total starts at -0", .at[1] %||% NULL)
  }
  x[is.na(x) | skip] <- 0
  if (is.null(first)) {
    x[1L] <- start + x[1L]
    return(x)
  }
  first <- rep_len(as.logical(first), n)
  init <- as.numeric(init)
  if (!first[1L]) {
    if (is.na(init) || (init == 0 && 1 / init < 0)) {
      abort_unsupported(
        "a sum statement whose total starts at a missing value or -0",
        .at[1] %||% NULL
      )
    }
    x[1L] <- init + x[1L]
  }
  starts <- which(first)
  x[starts] <- start + x[starts]
  x
}

#' Run numbers of a FIRST. flag (the groups of collapse::fcumsum())
#'
#' 1 on the first row, one more on every row where `first` is set, as a
#' collapse `qG` grouping vector.
#' @param first A FIRST. flag (numeric 0/1 or logical).
#' @export
#' @keywords internal
sas_rt_runs <- function(first) {
  f <- as.logical(first)
  if (length(f)) {
    f[1L] <- TRUE
  }
  id <- cumsum(f)
  structure(id, N.groups = if (length(id)) id[length(id)] else 0L, class = c("qG", "na.included"))
}

#' The running total of a vectorised sum statement, checked
#'
#' An addition that overflows (a data error in a SAS program: its NOTE,
#' `_ERROR_`, a missing result) is not supported and fails loud.
#' @param x The result of collapse::fcumsum() over [sas_rt_sum_incr()].
#' @param .at Source position `c(line, column)` of the sum statement.
#' @export
#' @keywords internal
sas_rt_sum_total <- function(x, .at = NULL) {
  if (any(is.infinite(x))) {
    abort_unsupported("a sum statement whose addition overflows", .at[1] %||% NULL)
  }
  # a running total below the smallest normal number: not known
  if (has_subnormal(x)) {
    abort_subnormal("a sum statement", .at)
  }
  x
}

#' A retained running value over the rows: `t = t + e;`
#'
#' Row by row `t[r] = t[r - 1] + e[r]` with the + operator of the step
#' (missing when an operand is missing, its place counted for the NOTE),
#' starting from `start` on the first row, or on every row of the FIRST. flag
#' `first` (the reset `if first.g then t = c;`). The additions run in row order
#' in double precision (collapse::fcumsum()); the result is checked against
#' the operator applied to the previous values, and anything else (a total
#' that overflows, a difference in the last bit) is not supported here (the
#' step then runs row by row).
#' @param e The values added (numeric, one per row).
#' @param start The value before the first row (of each run of `first`).
#' @param first NULL or the FIRST. flag of the reset.
#' @param n The number of rows (`e` is recycled to it).
#' @param side `"lhs"` for `t + e`, `"rhs"` for `e + t`.
#' @param .at,.exact,.gen_a,.gen_b As for the + operator ([sas_add()]).
#' @export
#' @keywords internal
sas_rt_recur_add <- function(
  e,
  start,
  first = NULL,
  n = length(first %||% e),
  side = "lhs",
  .at = NULL,
  .exact = TRUE,
  .gen_a = FALSE,
  .gen_b = FALSE
) {
  if (!is.double(e) && !is.logical(e) && !is.integer(e) || is.object(e)) {
    abort_unsupported("a running value of a value that is not a plain number")
  }
  e <- rep_len(as.numeric(e), n)
  start <- as.numeric(start)
  if (n == 0L) {
    return(e)
  }
  if (is.null(first)) {
    starts <- 1L
    g <- NULL
  } else {
    f <- as.logical(first)
    if (!isTRUE(f[1L])) {
      abort_unsupported("a running value whose first row is not a FIRST. row")
    }
    starts <- which(f)
    g <- sas_rt_runs(first)
  }
  x <- e
  x[starts] <- start + e[starts]
  miss <- is.na(x)
  any_miss <- any(miss)
  if (any_miss) {
    # missing from the first missing value of a run on
    after <- collapse::fcumsum(as.integer(miss), g = g) > 0L
    x[miss] <- 0
  }
  tot <- collapse::fcumsum(x, g = g)
  attributes(tot) <- NULL
  if (any_miss) {
    tot[after] <- NA_real_
  }
  if (any(is.infinite(tot))) {
    abort_unsupported("a running value whose addition overflows")
  }
  prev <- c(start, tot[-n])
  prev[starts] <- start
  raw <- if (side == "lhs") prev + e else e + prev
  raw[is.na(raw)] <- NA_real_
  if (!identical(raw, tot, num.eq = FALSE)) {
    abort_unsupported("a running value that differs from the addition row by row")
  }
  if (side == "lhs") {
    op_arith(prev, e, "+", .at = .at, .exact = .exact, .gen_a = .gen_a, .gen_b = .gen_b)
  } else {
    op_arith(e, prev, "+", .at = .at, .exact = .exact, .gen_a = .gen_a, .gen_b = .gen_b)
  }
}

#' Running total of a sum statement
#'
#' `sas_cumsum(x)` is the value of the accumulator of the SAS sum statement
#' `total + x;` after each row:
#'
#' * The accumulator starts at `init` (0, its documented initial value,
#'   unless a RETAIN statement gives another one or a run start resets it)
#'   and keeps its value from row to row.
#' * A missing value of `x` adds 0. With `init` missing, the total stays
#'   missing until the first non-missing `x`, as the documented equivalent
#'   `retain total .; total = sum(total, x);` does.
#' * With `.by`, every run start (and the first row) resets the total to
#'   `init`; `.by` is the FIRST. flag or another run-start flag of
#'   `length(x)`. With `.when`, the sum statement runs only on the rows where
#'   the condition is TRUE; the other rows add nothing and keep the total. A
#'   run start still resets the total when `.when` is FALSE there.
#' * The additions are made one row after the other in double precision, as
#'   the sum statement makes them ([collapse::fcumsum()]); R's `cumsum()` adds
#'   in extended precision and can differ in the last bits.
#' * A total too large for a number (overflow) fails.
#'
#' @param x A numeric vector: the values added, in row order.
#' @param init The value of the accumulator before the first row (one
#'   number); it may be missing (`NA`), like a RETAIN with a missing initial
#'   value.
#' @param .by `NULL` or a run-start flag with one value per row: a logical
#'   vector or numeric 0/1. The first row is always a run start, and every
#'   run start resets the total to `init`. A missing flag or a vector of the
#'   wrong length fails with an error (no recycling).
#' @param .when `NULL` or a logical vector: the rows where the sum statement
#'   runs, with the same meaning as `.when` of [sas_fn_lag()]. Only `TRUE`
#'   counts; on the other rows the total is kept. A shorter vector is
#'   recycled to the length of `x`, as for `sas_fn_lag()`.
#' @template fn-at
#' @return A numeric vector as long as `x`.
#' @family SAS operators and values
#' @examples
#' # a missing value adds 0
#' sas_cumsum(c(1, NA, 2))
#' # 1 1 3
#' # RETAIN total 10;
#' sas_cumsum(c(1, 2), init = 10)
#' # 11 13
#' # RETAIN total .; total = sum(total, x);
#' sas_cumsum(c(NA, 2, NA), init = NA)
#' # NA 2 2
#' # first.g is the FIRST. flag of a BY group
#' sas_cumsum(c(1, 2), init = 10, .by = c(TRUE, FALSE))
#' # 11 13
#' # if c then total + x;
#' sas_cumsum(c(1, 2, 3), .when = c(TRUE, FALSE, TRUE))
#' # 1 1 4
#' # one addition per row in double precision
#' sas_cumsum(c(1e16, 1, -1e16))
#' # 1e16 1e16 0
#' @export
sas_cumsum <- function(x, init = 0, .by = NULL, .when = NULL, .at = NULL) {
  if (!is.numeric(x) && !(is.logical(x) && all(is.na(x)))) {
    rlang::abort("`x` of `sas_cumsum()` must be numeric.", class = "sasonr_error")
  }
  if (
    length(init) != 1L ||
      (!is.numeric(init) && !(is.logical(init) && is.na(init)))
  ) {
    rlang::abort(
      "`init` of `sas_cumsum()` must be one number (it may be missing).",
      class = "sasonr_error"
    )
  }
  init <- if (is.logical(init)) NA_real_ else as.numeric(init)
  n <- length(x)
  first <- cumsum_by_arg(.by, n)
  run <- cumsum_when_arg(.when, n)
  if (n == 0L) {
    return(numeric())
  }
  # the running total of the sum statement of translated code
  sas_rt_cumsum(
    as.numeric(x),
    init,
    n,
    first = first,
    run = run,
    .at = .at
  )
}

cumsum_by_arg <- function(.by, n) {
  if (is.null(.by)) {
    return(NULL)
  }
  if (length(.by) != n) {
    rlang::abort(
      "`.by` of `sas_cumsum()` must have the same length as `x` (no recycling).",
      class = "sasonr_error"
    )
  }
  if (is.logical(.by)) {
    if (anyNA(.by)) {
      rlang::abort(
        "`.by` of `sas_cumsum()` must not contain missing flags.",
        class = "sasonr_error"
      )
    }
    first <- .by
  } else if (is.numeric(.by)) {
    if (anyNA(.by) || any(!.by %in% c(0, 1))) {
      rlang::abort(
        "`.by` of `sas_cumsum()` must be logical or numeric 0/1, without missing flags.",
        class = "sasonr_error"
      )
    }
    first <- as.logical(.by)
  } else {
    rlang::abort(
      "`.by` of `sas_cumsum()` must be logical or numeric 0/1.",
      class = "sasonr_error"
    )
  }
  if (n > 0L) {
    first[1L] <- TRUE
  }
  first
}

cumsum_when_arg <- function(.when, n) {
  if (is.null(.when)) {
    return(NULL)
  }
  if (n == 0L) {
    return(logical())
  }
  rep_len(.when %in% TRUE, n)
}
