user_fmt <- function(name, char, kind = "value") {
  if (!nzchar(name)) {
    return(NULL)
  }
  cat <- fmt_catalog()
  key <- paste0(if (char) "$", name)
  f <- cat[[paste0(kind, ":", key)]]
  f
}

# The user format catalog the format engine reads.  A procedure installs the
# catalog of its settings for its computation (with_fmt_catalog(),
# proc_compute()): the format engine is shared with the DATA step and the
# function layer, so the catalog reaches it by dynamic scope, not by an
# argument of every formatting function.  Otherwise the catalog of the bound
# session; outside a submission there is none.
.fmt_scope <- new.env(parent = emptyenv())
.fmt_scope$set <- FALSE

fmt_catalog <- function() if (.fmt_scope$set) .fmt_scope$catalog else fn_cfg()$formats

with_fmt_catalog <- function(catalog, code) {
  old_set <- .fmt_scope$set
  old <- .fmt_scope$catalog
  on.exit(
    {
      .fmt_scope$set <- old_set
      .fmt_scope$catalog <- old
    },
    add = TRUE
  )
  .fmt_scope$set <- TRUE
  .fmt_scope$catalog <- catalog
  code
}
# User-defined formats (PROC FORMAT) ------------------------------------------

# The entries of a user format with the bounds of character ranges without
# their trailing blanks (`lo_t`, `hi_t`), trimmed once per call of
# apply_user_fmt() instead of once per value.
user_fmt_trimmed <- function(ents) {
  lapply(ents, function(e) {
    if (!is.null(e[["lo"]])) {
      e$lo_t <- chr_rtrim(e[["lo"]])
    }
    if (!is.null(e[["hi"]])) {
      e$hi_t <- chr_rtrim(e[["hi"]])
    }
    e
  })
}

# The entry of `uf` each value matches (its position in `ents`, NA when none
# does), for all values at once: the entries in order, each taking the values
# that no earlier entry took (the first matching entry wins), then OTHER.
# `ents`: the entries of `uf`, through user_fmt_trimmed() for character values.
user_fmt_match <- function(x, uf, ents) {
  n <- length(x)
  hit <- rep(NA_integer_, n)
  chr <- is.character(x)
  if (chr) {
    s <- chr_rtrim(x)
    if (isTRUE(uf$upcase)) {
      s <- toupper(s)
    }
  } else {
    code <- sas_miss_code(x)
    miss <- !is.na(code)
    fz <- 1e-12 * pmax(1, abs(x))
  }
  open <- rep(TRUE, n)
  for (k in seq_along(ents)) {
    e <- ents[[k]]
    if (isTRUE(e$other) || !any(open)) {
      next
    }
    i <- which(open)
    if (chr) {
      si <- s[i]
      if (is.null(e[["hi"]])) {
        lo <- e[["lo_t"]]
        m <- if (is.null(lo)) rep(FALSE, length(i)) else (si == lo) %in% TRUE
      } else {
        lo_ok <- if (isTRUE(e$lo_low)) {
          TRUE
        } else if (e$lo_excl) {
          chr_cmp(si, e[["lo_t"]]) > 0
        } else {
          chr_cmp(si, e[["lo_t"]]) >= 0
        }
        hi_ok <- if (isTRUE(e$hi_high)) {
          TRUE
        } else if (e$hi_excl) {
          chr_cmp(si, e[["hi_t"]]) < 0
        } else {
          chr_cmp(si, e[["hi_t"]]) <= 0
        }
        m <- (lo_ok & hi_ok) %in% TRUE
      }
    } else if (!is.null(e$miss)) {
      ci <- code[i]
      m <- (ci >= e$miss & ci <= (e$miss_hi %||% e$miss)) %in% TRUE
    } else {
      v <- x[i]
      f <- fz[i]
      lo_ok <- if (isTRUE(e$lo_low)) {
        TRUE
      } else if (e$lo_excl) {
        v > e[["lo"]] + f
      } else {
        v >= e[["lo"]] - f
      }
      hi_ok <- if (isTRUE(e$hi_high)) {
        TRUE
      } else if (e$hi_excl) {
        v < e[["hi"]] - f
      } else {
        v <= e[["hi"]] + f
      }
      m <- !miss[i] & (lo_ok & hi_ok) %in% TRUE
    }
    hit[i[m]] <- k
    open[i[m]] <- FALSE
  }
  other <- which(vapply(ents, function(e) isTRUE(e$other), NA))
  if (length(other)) {
    hit[open] <- other[1L]
  }
  hit
}

# Values through a PICTURE template: |x| times the multiplier (by default 10
# to the number of digit selectors after the decimal point), truncated; its
# last n digits fill the n digit selectors from the right; everything before
# the first significant position (a nonzero digit or a selector 1-9) is
# dropped; message characters stay in place; the sign is not written (a range
# of negative values carries it in its PREFIX=). Missing values are written as
# their code. NOEDIT writes the template as it is.  A value that cannot be
# written fails loud, the first such value in order.
picture_text <- function(v, tpl, po) {
  n <- length(v)
  out <- character(n)
  code <- sas_miss_code(v)
  mi <- !is.na(code)
  out[mi] <- miss_text(code[mi])
  i <- which(!mi)
  if (!length(i)) {
    return(out)
  }
  if (isTRUE(po$noedit)) {
    out[i] <- tpl
    return(out)
  }
  ch <- strsplit(tpl, "", fixed = TRUE)[[1]]
  sel <- ch %in% as.character(0:9)
  if (!any(sel)) {
    abort_unsupported(paste0("a PICTURE template without digit selectors ('", tpl, "')"))
  }
  dot <- which(ch == ".")
  ndec <- if (length(dot) == 1L) sum(sel[seq_along(ch) > dot]) else 0L
  if (length(dot) > 1L) {
    abort_unsupported(paste0("a PICTURE template with several decimal points ('", tpl, "')"))
  }
  mult <- po$mult %||% 10^ndec
  y <- abs(v[i]) * mult
  k <- floor(y)
  ns <- sum(sel)
  # one message per value, the checks in the order a value meets them: a
  # product just below an integer (its truncation depends on fuzz rules not
  # supported), too many digit selectors, a prefix that does not fit
  err <- rep(NA_character_, length(i))
  near <- !((y - k > 1 - 1e-9) %in% FALSE)
  ok <- !near & ns <= 15L
  s <- character(length(i))
  if (any(ok)) {
    dg <- formatC(k[ok] %% 10^ns, width = ns, format = "f", digits = 0, flag = "0")
    tm <- matrix(ch, nrow = length(ch), ncol = sum(ok))
    tm <- `[<-`(tm, sel, , matrix(unlist(strsplit(dg, "", fixed = TRUE)), nrow = ns))
    # the first significant position of each value
    sig <- which(sel & (ch %in% as.character(1:9) | tm != "0"), arr.ind = TRUE)
    sig <- sig[!duplicated(sig[, 2L]), , drop = FALSE]
    first <- rep(NA_integer_, sum(ok))
    first[sig[, 2L]] <- sig[, 1L]
    full <- do.call(paste0, lapply(seq_along(ch), function(r) tm[r, ]))
    so <- ifelse(is.na(first), "", substring(full, first))
    if (!is.null(po$prefix)) {
      so <- paste0(po$prefix, so)
      err[ok][nchar(so) > length(ch)] <- "a PICTURE prefix and value longer than the template"
    }
    s[ok] <- so
  }
  err[!near & ns > 15L] <- "a PICTURE template with more than 15 digit selectors"
  err[near] <- paste0(
    "a PICTURE value whose scaled product ",
    fmt17(y[near]),
    " is just below an integer"
  )
  raise_first(err)
  out[i] <- s
  out
}

# The text of a value depends on the value alone, so each distinct value is
# written once and the texts are spread back to all values: the work grows with
# the number of values plus distinct values times entries, not values times
# entries.
apply_user_fmt <- function(x, uf, fmt) {
  if (length(x) < 2L) {
    return(apply_user_fmt_each(x, uf, fmt))
  }
  id <- value_group_id(x)
  if (is.null(id)) {
    return(apply_user_fmt_each(x, uf, fmt))
  }
  first <- which(!duplicated(id))
  if (length(first) == length(x)) {
    return(apply_user_fmt_each(x, uf, fmt))
  }
  apply_user_fmt_each(x[first], uf, fmt)[id]
}

# Group ids (1, 2, ... in order of first appearance) of values that are the
# same, keyed as fn_dd_key() keys them: numeric values by their bits (so
# special missing values .A-.Z and ._ and negative zero stay apart),
# character values by their text and their declared encoding (a latin1 and a
# UTF-8 value of the same text stay apart, each written with its own bytes).
# NULL for character values marked "bytes": they are written one by one.
value_group_id <- function(x) {
  if (!is.character(x)) {
    x <- as.double(x)
  }
  attributes(x) <- NULL
  key <- fn_dd_key(x)
  if (is.null(key)) {
    return(NULL)
  }
  names(key) <- paste0("k", seq_along(key))
  id <- vctrs::vec_group_id(vctrs::new_data_frame(key, n = length(x)))
  attributes(id) <- NULL
  id
}

apply_user_fmt_each <- function(x, uf, fmt) {
  w <- if (is.na(fmt$w)) uf$default_w else fmt$w
  ents <- if (is.character(x)) user_fmt_trimmed(uf$entries) else uf$entries
  hit <- user_fmt_match(x, uf, ents)
  out <- character(length(x))
  # the values of each entry (and those of no entry) written together; when
  # one fails, the first failing value in order is the one reported
  rows_group_apply(vctrs::vec_group_loc(hit)$loc, function(i) {
    k <- hit[i[1L]]
    out[i] <<- if (is.na(k)) {
      user_fmt_none_text(x[i], w)
    } else {
      user_fmt_entry_text(x[i], ents[[k]], w)
    }
  })
  out
}

# The text of values that no entry matches: character values as they are,
# missing values as their code, numbers in BESTw.
user_fmt_none_text <- function(v, w) {
  if (is.character(v)) {
    return(just_left(chr_rtrim(v), w))
  }
  out <- character(length(v))
  code <- sas_miss_code(v)
  mi <- !is.na(code)
  if (any(mi)) {
    out[mi] <- just_right_each(miss_text(code[mi]), w)
  }
  if (!all(mi)) {
    out[!mi] <- fmt_best(v[!mi], w)
  }
  out
}

# The text of values that entry `e` matches.
user_fmt_entry_text <- function(v, e, w) {
  if (!is.null(e$nested)) {
    nf <- e$nested
    if (is.character(v) && isTRUE(nf$char) && identical(nf$name, "quote") && is.na(nf$w)) {
      # $QUOTE. without a width takes its width from the value
      out <- character(length(v))
      nb <- nchar(v, type = "bytes")
      for (b in unique(nb)) {
        j <- nb == b
        nf$w <- b + 2L
        out[j] <- sas_fmt_apply(v[j], nf)
      }
    } else {
      out <- sas_fmt_apply(v, nf)
    }
    # a nested user format writes its label on the left
    if (!is.character(v) && !is.null(user_fmt(nf$name, FALSE))) {
      return(just_left(trimws(out), w))
    }
    if (is.character(v)) {
      return(just_left(out, w))
    }
    # a numeric text as wide as the width or narrower keeps its place in the
    # nested format's own width (8 columns of BEST8. on the left of 10); a
    # wider one is right-aligned in the width
    wide <- nchar(out) > w
    if (any(wide)) {
      out[wide] <- just_right_each(trimws(out[wide]), w)
    }
    if (!all(wide)) {
      out[!wide] <- just_left(out[!wide], w)
    }
    return(out)
  }
  if (!is.null(e$picture)) {
    return(just_right_each(picture_text(v, e$label, e$picture), w))
  }
  rep(just_left(e$label, w), length(v))
}
