# Missing values ---------------------------------------------------------

#' SAS missing-value literal
#'
#' `.` is `NA_real_`; special missing values `.A`-`.Z` and `._` are encoded as
#' NaN payloads so that they keep the SAS sort order `._ < . < .A < ... < .Z`.
#' @param code A single SAS missing-value literal: `"."`, `"._"`, or `".A"`-`".Z"`.
#'   The leading dot is required; `sas_na("A")` is refused.
#' @return A numeric missing value, `NA_real_` for `.`.
#' @examples
#' sas_na() # .  (NA_real_)
#' a <- sas_na(".A")
#' is.na(a)
#' sas_fn_missing(a) # SAS MISSING(.A) is 1
#' sas_fn_max(a, 1) # missing values are ignored by MAX
#' @export
sas_na <- function(code = ".") {
  if (
    !is.character(code) ||
      length(code) != 1L ||
      is.na(code) ||
      !grepl("^\\.[A-Za-z_]?$", code)
  ) {
    rlang::abort(
      'sas_na() takes a SAS missing-value literal: ".", ".A" to ".Z", or "._".',
      class = c("sasonr_na_error", "sasonr_error")
    )
  }
  code <- toupper(substring(code, 2L))
  if (!nzchar(code)) {
    return(NA_real_)
  }
  idx <- if (code == "_") 0L else utf8ToInt(code) - 64L
  bytes <- as.raw(c(idx, 0x5A, 0x5A, 0, 0, 0, 0xF8, 0x7F))
  if (.Platform$endian == "big") {
    bytes <- rev(bytes)
  }
  readBin(bytes, "double", n = 1L)
}

# sas_missing_vec() for a vector of codes (".A", "._", "." ...), all at once.
sas_missing_vec <- function(code) {
  code <- toupper(sub(".", "", code, fixed = TRUE))
  out <- rep(NA_real_, length(code))
  sp <- which(nzchar(code))
  if (length(sp)) {
    idx <- ifelse(code[sp] == "_", 0L, utf8ToInt(paste(code[sp], collapse = "")) - 64L)
    bytes <- rbind(
      as.raw(idx),
      as.raw(0x5A),
      as.raw(0x5A),
      as.raw(0),
      as.raw(0),
      as.raw(0),
      as.raw(0xF8),
      as.raw(0x7F)
    )
    if (.Platform$endian == "big") {
      bytes <- bytes[8:1, , drop = FALSE]
    }
    out[sp] <- readBin(as.vector(bytes), "double", n = length(sp))
  }
  out
}

# The special missing values (.A-.Z, ._) that haven gives as tagged NA,
# as sasonr's special missing values (sas_na()); every other value and
# the attributes of `x` unchanged.  Used wherever haven reads a member.
haven_tagged_missing <- function(x) {
  if (!is.double(x) || !pkg_installed("haven")) {
    return(x)
  }
  tag <- haven::na_tag(x)
  at <- which(!is.na(tag))
  if (length(at)) {
    u <- unique(tag[at])
    vals <- vapply(u, function(t) sas_na(paste0(".", t)), 1, USE.NAMES = FALSE)
    x[at] <- vals[match(tag[at], u)]
  }
  x
}

# Whether two values (data frames, lists, vectors) hold the same bytes:
# identical() treats 0 and -0 as equal and every NaN as the same value, so a
# member whose only change is .A to .B or 0 to -0 would look unchanged. Here
# doubles compare by their bits, special missing values by their codes.
bits_identical <- function(x, y) {
  identical(x, y, num.eq = FALSE) && nan_bits_identical(x, y)
}

# (x and y are identical() apart from NaN payloads)
nan_bits_identical <- function(x, y) {
  if (is.double(x)) {
    w <- which(is.nan(x))
    return(!length(w) || identical(writeBin(x[w], raw()), writeBin(y[w], raw())))
  }
  if (is.list(x)) {
    for (k in seq_along(x)) {
      if (!nan_bits_identical(x[[k]], y[[k]])) {
        return(FALSE)
      }
    }
  }
  TRUE
}

#' Rank of SAS missing values
#'
#' @return Integer vector: `NA` for non-missing, 0 for `._`, 1 for `.`,
#'   2-27 for `.A`-`.Z`.
#' @keywords internal
sas_miss_code <- function(x) {
  out <- rep(NA_integer_, length(x))
  if (!is.numeric(x)) {
    return(out)
  }
  na <- is.na(x)
  out[na] <- 1L
  nan <- which(is.nan(x))
  if (length(nan) > 0) {
    raw <- matrix(writeBin(x[nan], raw()), nrow = 8L)
    if (.Platform$endian == "big") {
      raw <- raw[8:1, , drop = FALSE]
    }
    special <- raw[2, ] == as.raw(0x5A) & raw[3, ] == as.raw(0x5A)
    idx <- as.integer(raw[1, ])
    out[nan[special]] <- ifelse(idx[special] == 0L, 0L, idx[special] + 1L)
  }
  out
}

sas_is_missing <- function(x) {
  if (is.character(x)) !nzchar(chr_rtrim(x)) else is.na(x)
}

miss_label <- function(code) {
  ifelse(code == 0L, "_", ifelse(code == 1L, ".", LETTERS[pmax(code - 1L, 1L)]))
}

# The text a format writes for missing values: OPTIONS MISSING= replaces the
# period of the ordinary missing value (not .A-.Z or ._) in the submission
# being run (a blank for MISSING='').
miss_text <- function(code) {
  lab <- miss_label(code)
  m <- fn_cfg()$options$missing
  if (!is.null(m) && !identical(m, ".")) {
    lab[lab == "."] <- m
  }
  lab
}
