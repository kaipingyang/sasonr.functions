# Arrays ------------------------------------------------------------------------

#' SAS array
#'
#' Holds the element vectors of a SAS array (columns of a data set or scalar
#' values), its dimensions and its lower bounds. `x[i]` or `x[i, j]` takes one
#' subscript per dimension; each subscript is a scalar or a per-row vector. The
#' subscripts are truncated toward zero, and a missing or out-of-range subscript
#' is an error. The result is the value of the element selected on each row.
#'
#' @param ... The element vectors: columns of one length or scalars, all numeric
#'   or all character.
#' @param .dim The size of each dimension. `NULL` is a one-dimensional array with
#'   one element per argument.
#' @param .lower The lower bound of each dimension: one value for every
#'   dimension, or a single value for all of them.
#' @return An object of class `sas_array`.
#' @examples
#' a <- sas_array(10, 20, 30)
#' a[c(1, 3)]
#' b <- sas_array(c(1, 2), c(3, 4), c(5, 6), c(7, 8), .dim = c(2, 2))
#' b[c(1, 2), c(2, 1)]
#' @export
sas_array <- function(..., .dim = NULL, .lower = 1L) {
  elems <- list(...)
  if (!length(elems)) {
    abort_runtime("an array needs at least one element")
  }
  if (any(vapply(elems, function(e) !is.atomic(e) || is.object(e) || is.factor(e), NA))) {
    abort_runtime("array elements must be numeric or character vectors")
  }
  char <- vapply(elems, is.character, NA)
  if (any(char) && !all(char)) {
    abort_runtime("array elements must all be numeric or all be character")
  }
  elems <- lapply(elems, function(e) unname(val_arg(e, "element", "sas_array")))
  m <- length(elems)
  if (is.null(.dim)) {
    dims <- as.integer(m)
  } else {
    if (
      !is.numeric(.dim) ||
        !length(.dim) ||
        anyNA(.dim) ||
        any(!is.finite(.dim)) ||
        any(.dim != trunc(.dim)) ||
        any(.dim < 1) ||
        any(.dim > .Machine$integer.max)
    ) {
      abort_runtime("array dimensions must be positive whole numbers")
    }
    dims <- as.integer(.dim)
  }
  if (prod(as.double(dims)) != m) {
    abort_runtime("array dimensions do not match the elements")
  }
  nd <- length(dims)
  if (
    !is.numeric(.lower) ||
      !length(.lower) ||
      anyNA(.lower) ||
      any(!is.finite(.lower)) ||
      any(.lower != trunc(.lower)) ||
      any(abs(.lower) > .Machine$integer.max)
  ) {
    abort_runtime("array lower bounds must be whole numbers")
  }
  if (length(.lower) == 1L) {
    lower <- rep(as.integer(.lower), nd)
  } else if (length(.lower) == nd) {
    lower <- as.integer(.lower)
  } else {
    abort_runtime("array lower bounds must have one value per dimension")
  }
  if (any(as.double(lower) + dims - 1 > .Machine$integer.max)) {
    abort_runtime("array bounds are too large")
  }
  structure(elems, class = "sas_array", dims = dims, lower = lower)
}

#' @rdname sas_array
#' @param x A `sas_array`.
#' @export
`[.sas_array` <- function(x, ...) {
  dims <- attr(x, "dims")
  lower <- attr(x, "lower")
  if (...length() != length(dims)) {
    abort_runtime("wrong number of array subscripts")
  }
  vals <- tryCatch(
    rlang::dots_list(..., .ignore_empty = "none"),
    error = function(e) {
      if (grepl("^Argument [0-9]+ can't be empty\\.$", conditionMessage(e))) {
        abort_runtime("array subscript is missing")
      }
      rlang::cnd_signal(e)
    }
  )
  for (j in seq_along(vals)) {
    v <- vals[[j]]
    if (is.logical(v) || is.integer(v)) {
      v <- as.numeric(v)
    }
    if (!is.double(v)) {
      abort_runtime("array subscript must be numeric")
    }
    v <- trunc(v)
    if (anyNA(v) || any(v < lower[j] | v >= lower[j] + dims[j])) {
      abort_runtime("array subscript out of range")
    }
    vals[[j]] <- v
  }
  elems <- unclass(x)
  lens <- c(lengths(elems), lengths(vals))
  n <- if (length(lens)) max(lens) else 1L
  if (n == 1L && any(lens == 0L)) {
    n <- 0L
  }
  if (any(lens != 1L & lens != n)) {
    abort_runtime("array elements and subscripts must have length 1 or a common length")
  }
  # the element selected on each row (row-major, as the ARRAY statement)
  k <- numeric(n)
  for (j in seq_along(dims)) {
    k <- k * dims[j] + (rep_len(vals[[j]], n) - lower[j])
  }
  pos <- as.integer(k) + 1L
  # scalar elements: one vector and a direct look-up
  if (all(lengths(elems) == 1L)) {
    return(unlist(elems, use.names = FALSE)[pos])
  }
  expanded <- lapply(elems, function(e) if (length(e) == n) e else rep_len(e, n))
  do.call(cbind, expanded)[cbind(seq_len(n), pos)]
}
