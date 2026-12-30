# The RETAIN statement: carry a value forward over the rows ------------------

#' A RETAIN variable carried forward over the rows
#'
#' `sas_retain(values, .when, .init)` is a variable named on a RETAIN
#' statement (or a variable kept by a sum statement) whose assignments run
#' under conditions. On each row the variable takes the value of the last
#' assignment that runs on that row; on a row where none runs it keeps the
#' value of the row before (the first rows: `.init`, the initial value of
#' RETAIN).
#'
#' @param values The values of the assignments in program order: one
#'   vector, or a list of vectors (each as long as the data or of length 1).
#' @param .when The rows where each assignment runs: a logical vector, or a
#'   list of them parallel to `values` (only `TRUE` counts).
#' @param .init The initial value: `NA` (numeric missing) by default, a
#'   string for a character variable.
#' @return A vector as long as `.when`.
#' @family SAS operators and values
#' @examples
#' # retain last; if x > 0 then last = x;
#' x <- c(3, -1, 5, -2)
#' sas_retain(x, .when = x > 0)
#' # 3 3 5 5
#' # two assignments: the later one wins on rows where both apply
#' sas_retain(list(1, 2), .when = list(c(TRUE, FALSE, TRUE), c(FALSE, FALSE, TRUE)))
#' # 1 1 2
#' @export
sas_retain <- function(values, .when, .init = NA_real_) {
  if (!is.list(values)) {
    values <- list(values)
  }
  if (!is.list(.when)) {
    .when <- list(.when)
  }
  if (length(values) != length(.when) || !length(values)) {
    rlang::abort(
      "`values` and `.when` of `sas_retain()` must have the same, non-zero length.",
      class = "sasonr_error"
    )
  }
  retain_fill(values, .when, .init)
}

# Forward fill for a retained variable, the kernel of sas_retain(): row r
# takes the value of the last assignment k whose flag `sets[[k]]` is true on
# that row, otherwise the result of row r - 1 (or `init`).
retain_fill <- function(values, sets, init) {
  n <- length(sets[[1]])
  src <- integer(n)
  for (k in seq_along(sets)) {
    src[sets[[k]] %in% TRUE] <- k
  }
  cur <- rep(init, length.out = n)
  for (k in seq_along(values)) {
    on <- src == k
    cur[on] <- rep_len(values[[k]], n)[on]
  }
  pos <- cummax(ifelse(src > 0L, seq_len(n), 0L))
  out <- rep(init, length.out = n)
  out[pos > 0L] <- cur[pos[pos > 0L]]
  out
}
