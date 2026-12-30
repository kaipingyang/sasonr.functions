# CALL SORTN / SORTC / MISSING on whole columns: a tibble whose columns are
# the arguments (named as the arguments; unnamed: ..1, ..2, ...), used as
# `df |> dplyr::mutate(sas_call_sortn(a = a, b = b))`.
# SORTN sorts each row in the numeric SAS order (._ < . < .A < ... < .Z <
# numbers); SORTC in the character order (trailing blanks ignored, byte
# order); MISSING sets every cell to missing (blank for character columns).
# The work is one long vector over all cells: order(row, missing code, value).
call_col_names <- function(xs) {
  nms <- names(xs) %||% rep("", length(xs))
  nms[!nzchar(nms)] <- paste0("..", which(!nzchar(nms)))
  nms
}

call_col_check <- function(xs, nms, what) {
  if (!length(xs)) {
    rlang::abort(paste0("sas_call_", what, "() needs at least one column"), class = "sasonr_error")
  }
  n <- length(xs[[1]])
  if (any(vapply(xs, length, 1L) != n)) {
    rlang::abort(
      paste0("sas_call_", what, "() columns must have the same length"),
      class = "sasonr_error"
    )
  }
  n
}

# The sorted cell values of a row-major cell vector `v` (n rows x k columns):
# `row` is the row number of each cell, `kind` "n" (numeric SAS order: ._ < .
# < .A < ... < .Z < numbers) or "c" (character order: trailing blanks ignored,
# byte order; wide characters fail loud).  The core of sas_call_sortn(),
# sas_call_sortc() and of the row-by-row (L3) generator (one call per row, no
# tibble).
call_sort_cells <- function(v, row, kind) {
  if (kind == "c") {
    if (any(chr_wide(v))) {
      chr_wide_gate("sortc")
    }
    ord <- order(row, chr_order_key(v), method = "radix")
  } else {
    codes <- sas_miss_code(v)
    key <- codes
    key[is.na(key)] <- 99L
    val <- v
    val[is.na(val)] <- 0
    ord <- order(row, key, val, method = "radix")
  }
  v[ord]
}

# The sorted cells of a masked call: only the rows where `.rows` is TRUE are
# computed (the rows outside the mask are never looked at: a wide character
# there does not fail loud); the other rows keep their values.
call_sort_masked <- function(v, row, kind, .rows, k) {
  if (is.null(.rows)) {
    return(call_sort_cells(v, row, kind))
  }
  sel <- rep(.rows %in% TRUE, each = k)
  out <- v
  if (any(sel)) {
    out[sel] <- call_sort_cells(v[sel], row[sel], kind)
  }
  out
}

call_rows_check <- function(.rows, n) {
  if (!is.null(.rows) && (!is.logical(.rows) || length(.rows) != n)) {
    rlang::abort(
      ".rows must be NULL or a logical vector of the columns' length",
      class = "sasonr_error"
    )
  }
  invisible()
}

#' CALL SORTN / SORTC / MISSING on whole columns
#'
#' `sas_call_sortn()` sorts the columns `...` per row in the numeric SAS order
#' (`._ < . < .A < ... < .Z < numbers`; missing values first).
#' `sas_call_sortc()` sorts them per row in the character order (trailing
#' blanks ignored, byte order); all-numeric columns are sorted in the numeric
#' order; a mix of numeric and character columns is an error.
#' `sas_call_missing()` sets them to missing (`NA_real_` or `""`).
#' The columns of the result are named as the arguments (unnamed arguments are
#' `..1`, `..2`, ...), for use inside `dplyr::mutate()`.
#' @param ... the columns; all of the same length
#' @param .at the SAS place of the call (unused)
#' @param .rows optional logical mask: only the rows where it is `TRUE` are
#'   sorted (or set to missing); the other rows keep their values
#' @return A tibble with one column per argument
#' @example examples/sas_call_sortn.R
#' @export
sas_call_sortn <- function(..., .at = NULL, .rows = NULL) {
  xs <- list(...)
  nms <- call_col_names(xs)
  n <- call_col_check(xs, nms, "sortn")
  call_rows_check(.rows, n)
  if (!all(vapply(xs, is.numeric, TRUE))) {
    rlang::abort("sas_call_sortn() takes numeric columns", class = "sasonr_error")
  }
  k <- length(xs)
  if (n == 0L) {
    return(tibble::as_tibble(
      stats::setNames(rep(list(numeric()), k), nms),
      .name_repair = "minimal"
    ))
  }
  v <- as.vector(t(do.call(cbind, xs)))
  row <- rep(seq_len(n), each = k)
  sorted <- call_sort_masked(v, row, "n", .rows, k)
  out <- tibble::as_tibble(
    matrix(sorted, nrow = n, ncol = k, byrow = TRUE),
    .name_repair = "minimal"
  )
  names(out) <- nms
  out
}

#' @rdname sas_call_sortn
#' @export
sas_call_sortc <- function(..., .at = NULL, .rows = NULL) {
  xs <- list(...)
  nms <- call_col_names(xs)
  n <- call_col_check(xs, nms, "sortc")
  call_rows_check(.rows, n)
  # all-numeric arguments sort too (the numeric order); a mix of numeric and
  # character arguments is an ERROR (sasonr refuses it: fail loud)
  is_chr <- all(vapply(xs, is.character, TRUE))
  is_num <- all(vapply(xs, is.numeric, TRUE))
  if (!is_chr && !is_num) {
    rlang::abort(
      "sas_call_sortc() takes character columns, or numeric columns",
      class = "sasonr_error"
    )
  }
  k <- length(xs)
  if (n == 0L) {
    return(tibble::as_tibble(
      stats::setNames(rep(list(if (is_num) numeric() else character()), k), nms),
      .name_repair = "minimal"
    ))
  }
  v <- as.vector(t(do.call(cbind, xs)))
  row <- rep(seq_len(n), each = k)
  sorted <- call_sort_masked(v, row, if (is_num) "n" else "c", .rows, k)
  out <- tibble::as_tibble(
    matrix(sorted, nrow = n, ncol = k, byrow = TRUE),
    .name_repair = "minimal"
  )
  names(out) <- nms
  out
}

#' @rdname sas_call_sortn
#' @export
sas_call_missing <- function(..., .at = NULL, .rows = NULL) {
  xs <- list(...)
  nms <- call_col_names(xs)
  n <- call_col_check(xs, nms, "missing")
  call_rows_check(.rows, n)
  keep <- if (is.null(.rows)) NULL else !(.rows %in% TRUE)
  out <- lapply(xs, function(x) {
    m <- if (is.character(x)) rep("", n) else rep(NA_real_, n)
    if (!is.null(keep)) {
      m[keep] <- x[keep]
    }
    m
  })
  names(out) <- nms
  tibble::as_tibble(out, .name_repair = "minimal")
}
