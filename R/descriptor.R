# Data set descriptors -----------------------------------------------------
#
# A descriptor is the shape of a data set without its rows: the variables in
# order, with their types, lengths, formats, informats, labels and the sort
# information.  The class and the pure helpers that convert it to and from
# session metadata and a data frame live here; helpers that read a library
# or WORK stay in the core.

descriptor_types <- c("num", "char")

sas_descriptor <- S7::new_class(
  "sas_descriptor",
  package = "sasonr.functions",
  properties = list(
    # variable names (lower case) and the names as written
    names = S7::class_character,
    disp = S7::class_character,
    # "num" or "char"
    types = S7::class_character,
    # bytes: 3 to 8 for numbers, 1 to 32767 for characters
    lengths = S7::class_integer,
    # one entry per variable: a format (informat) spec, or NULL
    formats = S7::class_list,
    informats = S7::class_list,
    # one entry per variable: the label, or NULL
    labels = S7::class_list,
    # the sort information (vars, descending, nodupkey, noduprec), or NULL
    sortedby = NULL | S7::class_list
  ),
  validator = function(self) {
    n <- length(self@names)
    sizes <- c(
      length(self@disp),
      length(self@types),
      length(self@lengths),
      length(self@formats),
      length(self@informats),
      length(self@labels)
    )
    if (any(sizes != n)) {
      return("every property must have one entry per variable")
    }
    if (anyDuplicated(self@names)) {
      return("variable names must be unique")
    }
    if (!all(self@types %in% descriptor_types)) {
      return("@types must be \"num\" or \"char\"")
    }
    if (anyNA(self@lengths)) {
      return("@lengths must not be missing")
    }
    num <- self@types == "num"
    if (any(self@lengths[num] < 3L | self@lengths[num] > 8L)) {
      return("a numeric variable has a length of 3 to 8 bytes")
    }
    if (any(self@lengths[!num] < 1L | self@lengths[!num] > 32767L)) {
      return("a character variable has a length of 1 to 32767 bytes")
    }
    NULL
  }
)

descriptor_abort <- function(msg, line = NULL) {
  rlang::abort(
    paste0(
      "internal error: ",
      msg,
      if (!is.null(line)) paste0(" (SAS line ", line, ")")
    ),
    class = c("sasonr_layout_mismatch", "sasonr_internal_error")
  )
}

# The descriptor of session metadata `m` (meta lists of out_meta(),
# proc_out_meta()).
descriptor_from_meta <- function(m) {
  vars <- as.character(m$vars)
  per <- function(x) unname(lapply(vars, function(v) x[[v]]))
  sas_descriptor(
    names = vars,
    disp = vapply(vars, function(v) as.character(m$disp[[v]] %||% v), "", USE.NAMES = FALSE),
    types = vapply(vars, function(v) as.character(m$type[[v]]), "", USE.NAMES = FALSE),
    lengths = vapply(
      vars,
      function(v) vctrs::vec_cast(m$len[[v]] %||% 8L, integer()),
      1L,
      USE.NAMES = FALSE
    ),
    formats = per(m$formats),
    informats = per(m$informats),
    labels = per(m$labels),
    sortedby = m[["sortedby", exact = TRUE]]
  )
}

# The session metadata of descriptor `l` (the form of proc_out_meta()).
descriptor_meta <- function(l) {
  vars <- l@names
  named <- function(x) stats::setNames(x, vars)
  m <- list(
    vars = vars,
    type = named(as.list(l@types)),
    len = named(as.list(l@lengths)),
    formats = Filter(Negate(is.null), named(l@formats)),
    informats = Filter(Negate(is.null), named(l@informats)),
    labels = Filter(Negate(is.null), named(l@labels)),
    disp = named(as.list(l@disp))
  )
  if (!is.null(l@sortedby)) {
    m$sortedby <- l@sortedby
  }
  m
}

# Whether `x` is a determined descriptor.
descriptor_known <- function(x) S7::S7_inherits(x, sas_descriptor)

# Fail loud unless data set `df` with metadata `m` (named `name`) has the
# descriptor `planned`: the same variables in order, types, lengths, formats,
# informats and labels.
descriptor_assert <- function(planned, df, m, name, line = NULL) {
  if (!descriptor_known(planned)) {
    return(invisible(TRUE))
  }
  got <- descriptor_from_meta(m)
  types <- vapply(df, function(x) if (is.character(x)) "char" else "num", "", USE.NAMES = FALSE)
  bad <- c(
    if (!identical(names(df), planned@names) || !identical(types, planned@types)) "data",
    vapply(
      c("names", "types", "lengths", "formats", "informats", "labels", "disp", "sortedby"),
      function(p) if (identical(S7::prop(planned, p), S7::prop(got, p))) "" else p,
      ""
    )
  )
  bad <- bad[nzchar(bad)]
  if (length(bad)) {
    descriptor_abort(
      paste0(
        "the data set ",
        toupper(name),
        " differs from its planned layout (",
        paste(bad, collapse = ", "),
        ")"
      ),
      line
    )
  }
  invisible(TRUE)
}

# The default length of a column that carries none: character, the longest
# value in bytes (UTF-8), missing values ignored, at least 1 (zero rows or all
# missing give 1); numbers, 8.
descriptor_default <- function(x) {
  if (is.character(x)) max(1L, chr_bytes_set(x), na.rm = TRUE) else 8L
}

# Metadata for a data frame without declared attributes, from its columns.
descriptor_from_df <- function(df, disp = names(df)) {
  vars <- tolower(names(df))
  type <- lapply(df, function(x) if (is.character(x)) "char" else "num")
  len <- lapply(df, descriptor_default)
  disp <- as.list(disp)
  names(type) <- names(len) <- names(disp) <- vars
  list(vars = vars, type = type, len = len, formats = list(), disp = disp)
}
