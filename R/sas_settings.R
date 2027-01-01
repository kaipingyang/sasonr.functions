# The settings value object of a procedure (S7 class `sas_settings`) and
# condition rendering helpers shared with the core (spec 29 section 6.1 A7).

err_message_lines <- function(e) {
  msg <- conditionMessage(e)
  msg <- sub("^(Syntax error|Runtime error): ", "", msg)
  msg <- sub(" \\(SAS line [0-9]+\\)$", "", msg)
  code <- regmatches(msg, regexpr("\\(ERROR [0-9]+-[0-9]+\\)$", msg))
  if (length(code) == 1L) {
    msg <- trimws(sub("\\(ERROR [0-9]+-[0-9]+\\)$", "", msg))
    return(paste0("ERROR ", gsub("[^0-9-]", "", code), ": ", msg))
  }
  paste0("ERROR: ", msg)
}

# Break a log message into lines of at most LINESIZE columns at blanks (SAS
# continues on lines indented by `indent`, the width of the message prefix).
# Each word but the last is written with the blank after it, so a line that
# goes on holds at most LINESIZE - 1 columns of text; the last word may end
# in column LINESIZE.
log_wrap <- function(text, indent = 6L, ls = 132L) {
  words <- strsplit(text, " ", fixed = TRUE)[[1]]
  n <- length(words)
  lines <- character(n)
  n_out <- 0L
  cur <- ""
  for (k in seq_len(n)) {
    w <- words[k]
    cand <- if (nzchar(cur)) paste(cur, w) else w
    if (nchar(cand) + (k < n) > ls && nzchar(cur)) {
      n_out <- n_out + 1L
      lines[n_out] <- cur
      cur <- paste0(strrep(" ", indent), w)
    } else {
      cur <- cand
    }
  }
  lines[n_out + 1L] <- cur
  lines[seq_len(n_out + 1L)]
}

# The CENTER default of a new session.
settings_default_center <- function() {
  isTRUE(getOption("sasonr.center", identical(toupper(Sys.getenv("SASONR_CENTER")), "TRUE")))
}

# The TITLE lines of a new session: TITLE1 "The sasonr System".
settings_default_titles <- function() {
  t <- as.character(getOption(
    "sasonr.default_title",
    Sys.getenv("SASONR_DEFAULT_TITLE", unset = "The sasonr System")
  ))
  if (length(t) && !is.na(t[1L]) && nzchar(t[1L])) t[1L] else character()
}

# The FORMDLIM= default of a new session: '' (form feed between pages).
settings_default_formdlim <- function() {
  as.character(getOption("sasonr.formdlim", Sys.getenv("SASONR_FORMDLIM", "")))
}

# Validate the nine field values of a settings list; returns NULL or the
# error message without prefix. Field checks cover shape and option value
# domains; renderer layout limits (such as FORMDLIM width) stay with the
# listing renderer so the value object never rejects a session value early.
sas_settings_fields_msg <- function(v) {
  ls <- v$linesize
  if (!is.integer(ls) || length(ls) != 1L || is.na(ls) || ls < 64L || ls > 256L) {
    return("`linesize` must be one whole number from 64 to 256")
  }
  ps <- v$pagesize
  if (
    !is.numeric(ps) ||
      length(ps) != 1L ||
      is.na(ps) ||
      ps < 15 ||
      (is.finite(ps) && ps != round(ps))
  ) {
    return("`pagesize` must be Inf or one whole number of at least 15")
  }
  if (!rlang::is_bool(v$center)) {
    return("`center` must be TRUE or FALSE")
  }
  if (!rlang::is_string(v$formdlim)) {
    return("`formdlim` must be one string")
  }
  if (!rlang::is_bool(v$ods_trace)) {
    return("`ods_trace` must be TRUE or FALSE")
  }
  f <- v$formats
  if (
    !is.list(f) || is.object(f) || (length(f) > 0L && (is.null(names(f)) || any(!nzchar(names(f)))))
  ) {
    return("`formats` must be a named list of format definitions")
  }
  if (!all(grepl("^(value|invalue):", names(f)))) {
    return("the keys of `formats` must start with value: or invalue:")
  }
  if (!all(vapply(f, is.list, NA))) {
    return("each format definition must be a list")
  }
  if (!is.list(v$ods_output) || is.object(v$ods_output)) {
    return("`ods_output` must be a list of requests")
  }
  if (!is.character(v$titles) || anyNA(v$titles)) {
    return("`titles` must be a character vector")
  }
  if (!is.character(v$footnotes) || anyNA(v$footnotes)) {
    return("`footnotes` must be a character vector")
  }
  NULL
}

sas_settings_values <- function(self) {
  list(
    linesize = self@linesize,
    pagesize = self@pagesize,
    center = self@center,
    formdlim = self@formdlim,
    formats = self@formats,
    ods_output = self@ods_output,
    ods_trace = self@ods_trace,
    titles = self@titles,
    footnotes = self@footnotes
  )
}

sas_settings <- S7::new_class(
  "sas_settings",
  package = "sasonr.functions",
  properties = list(
    linesize = S7::class_integer,
    pagesize = S7::class_double,
    center = S7::class_logical,
    formdlim = S7::class_character,
    formats = S7::class_list,
    ods_output = S7::class_list,
    ods_trace = S7::class_logical,
    titles = S7::class_character,
    footnotes = S7::class_character
  ),
  validator = function(self) {
    sas_settings_fields_msg(sas_settings_values(self))
  },
  constructor = function(
    linesize = 132L,
    pagesize = Inf,
    center = settings_default_center(),
    formdlim = settings_default_formdlim(),
    formats = list(),
    ods_output = list(),
    ods_trace = FALSE,
    titles = settings_default_titles(),
    footnotes = character()
  ) {
    if (
      is.numeric(linesize) &&
        length(linesize) == 1L &&
        !is.na(linesize) &&
        linesize == round(linesize)
    ) {
      linesize <- as.integer(linesize)
    }
    if (is.numeric(pagesize) && length(pagesize) == 1L) {
      pagesize <- as.numeric(pagesize)
    }
    # a catalog of sas_proc_format() is the list of its definitions
    if (inherits(formats, "sasonr_format_catalog")) {
      formats <- unclass(formats)
    }
    S7::new_object(
      S7::S7_object(),
      linesize = linesize,
      pagesize = pagesize,
      center = center,
      formdlim = formdlim,
      formats = formats,
      ods_output = ods_output,
      ods_trace = ods_trace,
      titles = titles,
      footnotes = footnotes
    )
  }
)

sas_settings_format_lines <- function(x) {
  c(
    "<sasonr settings>",
    paste0("  linesize: ", x@linesize, "  pagesize: ", format(x@pagesize), "  center: ", x@center),
    paste0(
      "  user formats: ",
      length(x@formats),
      "  ODS OUTPUT requests: ",
      length(x@ods_output),
      "  ODS TRACE: ",
      x@ods_trace
    ),
    paste0("  titles: ", length(x@titles))
  )
}

#' @export
#' @noRd
`format.sasonr.functions::sas_settings` <- function(x, ...) {
  sas_settings_format_lines(x)
}

#' @export
#' @noRd
`print.sasonr.functions::sas_settings` <- function(x, ...) {
  cat(sas_settings_format_lines(x), sep = "\n")
  invisible(x)
}
