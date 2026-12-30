# Internal utilities: classed conditions and small helpers shared with sasonr.

#' Internal helpers shared with sasonr
#'
#' These functions are the internal API the core package imports. They are
#' exported only because \pkg{sasonr} imports them; they are not a stable user
#' interface.
#'
#' @param msg The message text.
#' @param class Additional condition classes.
#' @param line The SAS line, or `NULL`.
#' @param col The column, or `NULL`.
#' @param token The token text, or `NULL`.
#' @param syserr The SYSERR value, or `NULL`.
#' @param ... Further fields of the condition.
#' @param cnd A condition to signal again.
#' @param s The format name text.
#' @param pkg The package name.
#' @param env The environment holding a list.
#' @param name The list element name.
#' @param value The value to append or the second operand.
#' @param x,y The two operands.
#' @return The helper's result: a condition, a value, or `invisible()`.
#' @name sasonr.functions-internal
#' @keywords internal
NULL

#' @rdname sasonr.functions-internal
#' @export
signal_error <- function(msg, class, ...) {
  stop(rlang::error_cnd(class, ..., message = msg, call = NULL, use_cli_format = FALSE))
}

#' @rdname sasonr.functions-internal
#' @export
resignal <- function(cnd) {
  if (inherits(cnd, "sasonr_error") && is.null(cnd$trace)) {
    stop(cnd)
  }
  rlang::cnd_signal(cnd)
}

#' @rdname sasonr.functions-internal
#' @export
sasonr_abort <- function(msg, class, line = NULL, col = NULL, token = NULL, ...) {
  if (!is.null(line) && length(line) == 1 && !is.na(line)) {
    msg <- sprintf("%s (SAS line %s)", msg, line)
  }
  err_class <- c(class, "sasonr_error")
  signal_error(
    msg,
    class = err_class,
    sas_line = line,
    sas_col = col,
    sas_token = token,
    ...
  )
}

#' @rdname sasonr.functions-internal
#' @export
abort_unsupported <- function(msg, line = NULL) {
  sasonr_abort(paste("Unsupported:", msg), "sasonr_unsupported", line)
}

#' @rdname sasonr.functions-internal
#' @export
abort_unsupported_construct <- function(msg, line = NULL) {
  sasonr_abort(
    paste("Unsupported:", msg),
    c("sasonr_unsupported_construct", "sasonr_unsupported"),
    line
  )
}

#' @rdname sasonr.functions-internal
#' @export
abort_syntax <- function(msg, line = NULL, col = NULL, token = NULL) {
  sasonr_abort(paste("Syntax error:", msg), "sasonr_syntax_error", line, col, token)
}

#' @rdname sasonr.functions-internal
#' @export
abort_runtime <- function(msg, line = NULL, syserr = NULL) {
  sasonr_abort(paste("Runtime error:", msg), "sasonr_runtime_error", line, sas_syserr = syserr)
}

#' @rdname sasonr.functions-internal
#' @export
`%||%` <- function(x, y) if (is.null(x)) y else x

# Split "date9" into list(base = "date", width = 9L); no regex needed.
#' @rdname sasonr.functions-internal
#' @export
split_trailing_digits <- function(s) {
  cp <- utf8ToInt(s)
  is_digit <- cp >= 48L & cp <= 57L
  k <- length(cp)
  while (k > 0 && is_digit[k]) {
    k <- k - 1L
  }
  base <- if (k > 0) intToUtf8(cp[seq_len(k)]) else ""
  digits <- if (k < length(cp)) intToUtf8(cp[(k + 1L):length(cp)]) else ""
  list(base = base, width = if (nzchar(digits)) as.integer(digits) else NA_integer_)
}

# R code helpers ----------------------------------------------------------

r_str <- function(x) {
  vapply(x, function(s) encodeString(s, quote = "\""), character(1), USE.NAMES = FALSE)
}

#' @rdname sasonr.functions-internal
#' @export
`%|NA|%` <- function(x, y) if (length(x) == 0 || is.na(x)) y else unname(x)

# Whether package `pkg` is installed (its namespace is then loaded, as
# rlang::is_installed() loads it).  Called per column and per submission:
# requireNamespace() answers in microseconds once the namespace is loaded,
# rlang::is_installed() took about 7 ms per call.
#' @rdname sasonr.functions-internal
#' @export
pkg_installed <- function(pkg) requireNamespace(pkg, quietly = TRUE)

# Appends `value` to the list `env[[name]]`.  `env$x[[n + 1]] <- value` from a
# function copies the whole list every time (time n^2 in its length: the log
# events of a submission, the reads of a step); taking the list out of the
# environment first leaves it unshared, so it grows in place.
#' @rdname sasonr.functions-internal
#' @export
env_append <- function(env, name, value) {
  x <- env[[name]]
  env[[name]] <- NULL
  x[length(x) + 1L] <- list(value)
  env[[name]] <- x
  invisible()
}

recycle_n <- function(...) {
  args <- list(...)
  n <- if (any(lengths(args) == 0)) 0L else max(lengths(args))
  lapply(args, rep_len, n)
}
