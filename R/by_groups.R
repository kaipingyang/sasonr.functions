# BY groups ------------------------------------------------------------------------

#' FIRST. and LAST. flags of BY groups
#'
#' `sas_first(a, b)` is the SAS variable `FIRST.b` of a step with
#' `BY a b;`: 1 on the first row of each BY group of `b`, 0 elsewhere.
#' `sas_last()` is `LAST.b`: 1 on the last row of each group. Pass the BY
#' variables up to the one whose flag you want, in BY order: a group of `b`
#' also starts where `a` changes.
#'
#' Values compare as [sas_eq()] compares them: trailing blanks do not count,
#' special missing values form groups of their own. The rows are taken in
#' the order given (BY groups are consecutive rows, as after PROC SORT or
#' with `BY NOTSORTED`).
#'
#' @param ... The BY variables, numeric or character vectors of one length.
#' @return A numeric vector of 1 and 0.
#' @family SAS operators and values
#' @examples
#' g <- c("a", "a ", "b")
#' sas_first(g)
#' # 1 0 1
#' sas_last(g)
#' # 0 1 1
#' # FIRST.v of BY g v
#' sas_first(c(1, 1, 2), c(5, 6, 6))
#' # 1 1 1
#' @export
sas_first <- function(...) as.numeric(by_keys_change(...))

#' @rdname sas_first
#' @export
sas_last <- function(...) {
  chg <- by_keys_change(...)
  as.numeric(c(chg[-1L], length(chg) > 0))[seq_along(chg)]
}

by_keys_change <- function(...) {
  keys <- list(...)
  if (!length(keys)) {
    rlang::abort("Give at least one BY variable.", class = "sasonr_error")
  }
  keys <- lapply(keys, val_arg, arg = "...", fn = "sas_first")
  if (length(unique(lengths(keys))) != 1L) {
    rlang::abort("The BY variables must have one length.", class = "sasonr_error")
  }
  rlang::exec(key_change, !!!unname(keys))
}

# Data sets ---------------------------------------------------------------

sort_keys <- function(df, by) {
  keys <- vector("list", 2L * length(by))
  n <- 0L
  for (v in by) {
    x <- df[[v]]
    if (is.character(x)) {
      n <- n + 1L
      keys[[n]] <- chr_order_key(x)
    } else {
      code <- sas_miss_code(x)
      n <- n + 1L
      keys[[n]] <- ifelse(is.na(code), 99L, code)
      n <- n + 1L
      keys[[n]] <- ifelse(is.na(x), 0, x)
    }
  }
  keys[seq_len(n)]
}

sas_order <- function(df, by, descending = rep(FALSE, length(by))) {
  if (nrow(df) == 0) {
    return(integer())
  }
  keys <- sort_keys(df, by)
  dec <- vctrs::list_unchop(
    lapply(seq_along(by), function(k) {
      rep(descending[k], if (is.character(df[[by[k]]])) 1L else 2L)
    }),
    ptype = logical(),
    name_spec = rlang::zap()
  )
  rlang::exec(order, !!!unname(keys), decreasing = dec, method = "radix")
}

same_value <- function(a, b) {
  if (is.character(a)) {
    return(chr_rtrim(a) == chr_rtrim(b))
  }
  sas_cmp(a, b) == 0L
}

key_change <- function(...) {
  keys <- list(...)
  n <- length(keys[[1]])
  chg <- rep(FALSE, n)
  if (n == 0) {
    return(chg)
  }
  chg[1] <- TRUE
  if (n > 1) {
    for (v in keys) {
      # a character key is trimmed once (not once for each shifted copy)
      if (is.character(v)) {
        v <- chr_rtrim(v)
        chg[-1] <- chg[-1] | v[-1] != v[-n]
      } else {
        chg[-1] <- chg[-1] | !same_value(v[-1], v[-n])
      }
    }
  }
  chg
}
