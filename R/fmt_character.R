just_left <- function(s, w) {
  if (is.na(w)) {
    return(s)
  }
  # the width counts bytes: text with bytes outside ASCII (a user format
  # label, an aligned PUT result) is not supported
  if (!isTRUE(.fn_state$chr_bytes) && any(chr_wide(s), na.rm = TRUE)) {
    chr_wide_gate("put")
  }
  s <- substr(s, 1L, w)
  paste0(s, strrep(" ", pmax(0L, w - nchar(s))))
}
# just_left() with a width per value (NA: the value as it is)
just_left_each <- function(s, w) {
  ok <- !is.na(w)
  if (any(ok)) {
    if (!isTRUE(.fn_state$chr_bytes) && any(chr_wide(s[ok]), na.rm = TRUE)) {
      chr_wide_gate("put")
    }
    t <- substr(s[ok], 1L, w[ok])
    s[ok] <- paste0(t, strrep(" ", pmax(0L, w[ok] - nchar(t))))
  }
  s
}
# Listing texts padded to w columns of display width, as formatC() pads them,
# but with a control character U+0080-U+009F one column wide (formatC() and
# nchar(type = "width") give it none, and formatC() then pads nothing).
text_width <- function(s) {
  w <- nchar(s, type = "width")
  # (only a value outside ASCII can hold such a character)
  i <- which(!stringi::stri_enc_isascii(s))
  w[i] <- w[i] + nchar(gsub("[^\u0080-\u009f]", "", s[i], perl = TRUE))
  w
}
text_pad_left <- function(s, w) {
  k <- w - text_width(s)
  k[is.na(k) | k < 0L] <- 0L
  paste0(strrep(" ", k), s)
}
text_pad_right <- function(s, w) {
  k <- w - text_width(s)
  k[is.na(k) | k < 0L] <- 0L
  paste0(s, strrep(" ", k))
}
# $HEXw.: two hex digits per byte of the value padded with blanks to w/2 bytes
fmt_hex_char <- function(x, w) {
  if (!length(x)) {
    return(character())
  }
  n <- (w + 1L) %/% 2L
  # the bytes of all values at once (writeBin() ends each value with a nul
  # byte); a width beyond the value: only the bytes of the value are written
  # (blank-padded text)
  b <- writeBin(enc2native(x), raw())
  z <- which(b == as.raw(0L))
  len <- diff(c(0L, z)) - 1L
  keep <- sequence(len) <= n
  hex <- toupper(as.character(b[-z][keep]))
  nk <- 2L * pmin(len, n)
  end <- cumsum(nk)
  substr(substring(paste(hex, collapse = ""), end - nk + 1L, end), 1L, w)
}
