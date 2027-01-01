# Data set descriptors -----------------------------------------------------
#
# A descriptor is the shape of a data set without its rows: the variables in
# order, with their types, lengths, formats, informats, labels and the sort
# information.  The class and the pure helpers that convert it to and from
# session metadata and a data frame live here; helpers that read a library
# or WORK stay in the core.

descriptor_types <- c("num", "char")

new_descriptor <- S7::new_class(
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
    # data set attributes ([doc] PROC CONTENTS "Data Set Type" and "Label";
    # DICTIONARY.TABLES MEMLABEL/TYPE)
    memlabel = S7::new_property(S7::class_character, default = ""),
    typemem = S7::new_property(S7::class_character, default = ""),
    # the sort information (vars, descending, nodupkey, noduprec), or NULL
    # ([doc] PROC CONTENTS "Sortedby"; dataset_options.md SORTEDBY=)
    sortedby = S7::new_property(NULL | S7::class_list, default = NULL),
    # [doc] PROC CONTENTS "Sorted" and "Validated"; sort_known = FALSE is the
    # explicit unknown state (contents_sortinfo_gap.md, measured)
    sort_known = S7::new_property(S7::class_logical, default = TRUE),
    sort_validated = S7::new_property(S7::class_logical, default = FALSE)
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
    if (!rlang::is_string(self@memlabel) || is.na(self@memlabel)) {
      return("@memlabel must be one string")
    }
    if (!rlang::is_string(self@typemem) || is.na(self@typemem)) {
      return("@typemem must be one string")
    }
    if (
      !is.logical(self@sort_known) ||
        length(self@sort_known) != 1L ||
        is.na(self@sort_known) ||
        !is.logical(self@sort_validated) ||
        length(self@sort_validated) != 1L ||
        is.na(self@sort_validated)
    ) {
      return("@sort_known and @sort_validated must be one logical each")
    }
    if (!isTRUE(self@sort_known) && !is.null(self@sortedby)) {
      return("@sortedby must be NULL when @sort_known is FALSE")
    }
    if (is.null(self@sortedby) && isTRUE(self@sort_validated)) {
      return("@sort_validated cannot be TRUE without @sortedby")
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
  new_descriptor(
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
    memlabel = as.character(m$memlabel %||% ""),
    typemem = as.character(m$typemem %||% ""),
    sortedby = m[["sortedby", exact = TRUE]],
    sort_known = !isTRUE(m$sortedby_unknown),
    sort_validated = isTRUE(m$sort_trust) && !is.null(m[["sortedby", exact = TRUE]])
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
  if (nzchar(l@memlabel)) {
    m$memlabel <- l@memlabel
  }
  if (nzchar(l@typemem)) {
    m$typemem <- l@typemem
  }
  if (!is.null(l@sortedby)) {
    m$sortedby <- l@sortedby
  }
  if (!isTRUE(l@sort_known)) {
    m$sortedby_unknown <- TRUE
  }
  if (isTRUE(l@sort_validated)) {
    m$sort_trust <- TRUE
  }
  m
}

# Whether `x` is a determined descriptor.
descriptor_known <- function(x) S7::S7_inherits(x, new_descriptor)

# Fail loud unless data set `df` with metadata `m` (named `name`) has the
# descriptor `planned`: the same variables in order, types, lengths, formats,
# informats and labels.
descriptor_assert <- function(planned, df, m, name, line = NULL) {
  if (!descriptor_known(planned)) {
    return(invisible(TRUE))
  }
  got <- if (descriptor_known(m)) m else descriptor_from_meta(m)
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

# A format spec from a format attribute text, or NULL for an absent text.
descriptor_fmt_attr <- function(text, what, col) {
  if (is.null(text)) {
    return(NULL)
  }
  if (!is.character(text) || length(text) != 1L || is.na(text)) {
    rlang::abort(
      paste0("the ", what, " attribute of column ", col, " is not a single string"),
      class = "sasonr_attr_invalid"
    )
  }
  t <- toupper(strip_both(text))
  if (!nzchar(t)) {
    return(NULL)
  }
  if (!grepl(".", t, fixed = TRUE)) {
    t <- paste0(t, ".")
  }
  if (!grepl("^[$]?([A-Z_][A-Z0-9_]*)?[0-9]*[.][0-9]*$", t)) {
    rlang::abort(
      paste0("the ", what, " ", text, " of column ", col, " is not a format name"),
      class = "sasonr_attr_invalid"
    )
  }
  f <- sas_fmt(t)
  if (!identical(toupper(f$text), t)) {
    rlang::abort(
      paste0("the ", what, " ", text, " of column ", col, " is not a format name"),
      class = "sasonr_attr_invalid"
    )
  }
  f
}

descriptor_fmt_haven <- function(hm, what, col) {
  if (is.null(hm)) {
    return(NULL)
  }
  if (
    !rlang::is_installed("haven") ||
      !"meta_var_sas" %in% getNamespaceExports("haven") ||
      !S7::S7_inherits(hm, haven::meta_var_sas)
  ) {
    rlang::abort(
      paste0(
        "the haven_meta attribute of column ",
        col,
        " (metadata of another file type or a haven without meta())"
      ),
      class = "sasonr_unsupported"
    )
  }
  descriptor_fmt_attr(S7::prop(hm, what), what, col)
}

#' SAS variable metadata class
#'
#' S7 class extending `haven::meta_var_sas` for variable metadata stored in the
#' `haven_meta` attribute of a column. It adds no properties to `haven`.
#'
#' @param ... Properties of `haven::meta_var_sas` (`format`, `informat`,
#'   `width`), all optional and `NULL` by default.
#' @return An S7 object of class `sas_var_meta`.
#' @examples
#' v <- sas_var_meta(format = "DATE9.", width = 8L)
#' v@format
#' @export
sas_var_meta <- S7::new_class(
  "sas_var_meta",
  package = "sasonr.functions",
  parent = haven::meta_var_sas,
  properties = list()
)

#' SAS data frame metadata class
#'
#' S7 class extending `haven::meta_df_sas` for data set metadata stored in the
#' `haven_meta` attribute of a data frame. It adds five properties: the sort
#' state, the SAS data set type (`TYPE=`) and extended attributes. Encoding and
#' the timestamps are inherited from `haven::meta_df_sas`.
#'
#' @param ... Properties of `haven::meta_df_sas` (`created`, `modified`,
#'   `table_name`, `xpt_version`, `encoding`), all optional.
#' @param sortedby `NULL` or a sort specification list with `vars` (character
#'   sort keys) and `descending` (logical, one value per key), plus optional
#'   `nodupkey` and `noduprec`.
#' @param sort_known One non-missing logical; `FALSE` is the explicit unknown
#'   sort state and requires `sortedby` to be `NULL`.
#' @param sort_validated One non-missing logical; `TRUE` requires a non-`NULL`
#'   `sortedby` (a sort merely claimed on a frame is not validated).
#' @param typemem One non-missing character string: the SAS `TYPE=` data set
#'   type attribute (`""` when none), distinct from member type `DATA` or
#'   `VIEW`.
#' @param xattrs A data frame (or tibble) of extended attribute rows.
#' @return An S7 object of class `sas_df_meta`.
#' @examples
#' m <- sas_df_meta(typemem = "DATA", encoding = "UTF-8")
#' m@encoding
#' @export
sas_df_meta <- S7::new_class(
  "sas_df_meta",
  package = "sasonr.functions",
  parent = haven::meta_df_sas,
  properties = list(
    sortedby = S7::new_property(NULL | S7::class_list, default = NULL),
    sort_known = S7::new_property(S7::class_logical, default = TRUE),
    sort_validated = S7::new_property(S7::class_logical, default = FALSE),
    typemem = S7::new_property(S7::class_character, default = ""),
    xattrs = S7::new_property(S7::class_data.frame, default = quote(data.frame()))
  ),
  validator = function(self) {
    if (
      !is.logical(self@sort_known) ||
        length(self@sort_known) != 1L ||
        is.na(self@sort_known) ||
        !is.logical(self@sort_validated) ||
        length(self@sort_validated) != 1L ||
        is.na(self@sort_validated)
    ) {
      return("@sort_known and @sort_validated must be one logical each")
    }
    if (!rlang::is_string(self@typemem) || is.na(self@typemem)) {
      return("@typemem must be one string")
    }
    if (!isTRUE(self@sort_known) && !is.null(self@sortedby)) {
      return("@sortedby must be NULL when @sort_known is FALSE")
    }
    if (is.null(self@sortedby) && isTRUE(self@sort_validated)) {
      return("@sort_validated cannot be TRUE without @sortedby")
    }
    if (!is.null(self@sortedby)) {
      v <- self@sortedby$vars
      d <- self@sortedby$descending
      if (!is.character(v) || !is.logical(d) || length(d) != length(v)) {
        return("@sortedby needs character vars and equal-length logical descending")
      }
    }
    NULL
  }
)

#' Data set descriptor
#'
#' The shape of a data frame without its rows: the variables, types, lengths,
#' formats, informats and labels, assembled from the `haven_meta` metadata
#' (`sas_var_meta` or `haven::meta_var_sas` on each column and `sas_df_meta` or
#' `haven::meta_df_sas` on the frame) and `label` attributes. Length in bytes
#' comes from variable `width` metadata: character length is `width` (default:
#' longest value in bytes, at least 1) and numeric storage length is `width`
#' when between 3 and 8 (default: 8). Legacy `sasonr.*` and `format.sas`
#' attributes are not read.
#'
#' @param data A data frame.
#' @return A `sas_descriptor` S7 object.
#' @examples
#' df <- data.frame(USUBJID = c("01", "02"), AGE = c(30, 41))
#' sas_descriptor(df)
#' @export
sas_descriptor <- function(data) {
  if (!is.data.frame(data)) {
    rlang::abort("`data` must be a data frame.", class = "sasonr_error")
  }
  nms <- names(data)
  vars <- tolower(nms)
  if (anyDuplicated(vars)) {
    rlang::abort(
      "The column names must be unique (they are compared in lower case).",
      class = "sasonr_error"
    )
  }
  memlabel <- attr(data, "label", exact = TRUE)
  if (!is.null(memlabel)) {
    if (!is.character(memlabel) || length(memlabel) != 1L || is.na(memlabel)) {
      rlang::abort("the data set label is not a single string", class = "sasonr_attr_invalid")
    }
  } else {
    memlabel <- ""
  }
  dfm <- attr(data, "haven_meta", exact = TRUE)
  if (!is.null(dfm) && !S7::S7_inherits(dfm, haven::meta_df_sas)) {
    rlang::abort(
      "the haven_meta attribute of the data frame is not SAS data frame metadata",
      class = "sasonr_unsupported"
    )
  }
  own_df_meta <- !is.null(dfm) && S7::S7_inherits(dfm, sas_df_meta)
  if (own_df_meta) {
    typemem <- S7::prop(dfm, "typemem")
    sb <- S7::prop(dfm, "sortedby")
    sort_known <- S7::prop(dfm, "sort_known")
    sort_validated <- S7::prop(dfm, "sort_validated")
  } else {
    typemem <- ""
    sb <- NULL
    sort_known <- TRUE
    sort_validated <- FALSE
  }
  n <- length(data)
  types <- character(n)
  lengths <- integer(n)
  formats <- informats <- labels <- vector("list", n)
  for (j in seq_len(n)) {
    x <- data[[j]]
    col <- nms[j]
    type <- if (is.character(x)) {
      "char"
    } else if (is.double(x) || is.integer(x)) {
      "num"
    } else {
      NA_character_
    }
    if (is.na(type)) {
      rlang::abort(paste0("column ", col, " has no SAS type."), class = "sasonr_attr_invalid")
    }
    types[j] <- type
    hm <- attr(x, "haven_meta", exact = TRUE)
    fmt <- descriptor_fmt_haven(hm, "format", col)
    inf <- descriptor_fmt_haven(hm, "informat", col)
    w <- if (is.null(hm)) NULL else S7::prop(hm, "width")
    if (!is.null(w) && (length(w) != 1L || is.na(w))) {
      rlang::abort(
        paste0("the width metadata of column ", col, " must be one whole number"),
        class = "sasonr_attr_invalid"
      )
    }
    lengths[j] <- if (type == "char") {
      if (is.null(w)) as.integer(descriptor_default(x)) else as.integer(w)
    } else if (!is.null(w) && w %in% 3:8) {
      as.integer(w)
    } else {
      8L
    }
    lab <- attr(x, "label", exact = TRUE)
    if (!is.null(lab)) {
      if (!is.character(lab) || length(lab) != 1L || is.na(lab)) {
        rlang::abort(
          paste0("the label of column ", col, " is not a single string"),
          class = "sasonr_attr_invalid"
        )
      }
      labels[j] <- list(lab)
    }
    formats[j] <- list(fmt)
    informats[j] <- list(inf)
  }
  new_descriptor(
    names = vars,
    disp = nms,
    types = types,
    lengths = lengths,
    formats = formats,
    informats = informats,
    labels = labels,
    memlabel = memlabel,
    typemem = typemem,
    sortedby = sb,
    sort_known = sort_known,
    sort_validated = sort_validated
  )
}

descriptor_fmt_string <- function(f) {
  if (is.null(f)) {
    return(NULL)
  }
  txt <- if (is.list(f)) f[["text"]] else f
  if (is.null(txt) || length(txt) != 1L || is.na(txt) || !nzchar(txt)) {
    return(NULL)
  }
  as.character(txt)
}

descriptor_legacy_attrs <- c(
  "format.sas",
  "sasonr.length",
  "sasonr.informat",
  "sasonr.type",
  "sasonr.typemem",
  "sasonr.sortedby",
  "sasonr.sort_trust",
  "sasonr.sortedby_unknown",
  "sasonr.unordered"
)

descriptor_strip_legacy <- function(x) {
  for (a in descriptor_legacy_attrs) {
    attr(x, a) <- NULL
  }
  x
}

#' Write descriptor metadata onto a data frame
#'
#' Writes `sas_var_meta` objects into each column's `haven_meta` attribute and
#' a `sas_df_meta` object into the frame's `haven_meta` attribute, sets the
#' `label` attributes, and removes legacy descriptor attributes. Existing
#' haven timestamps, `table_name`, `xpt_version` and `encoding` on the frame's
#' `haven_meta`, and `xattrs` on `sas_df_meta`, are kept (other fields from `desc`).
#'
#' @param data A data frame whose columns correspond to the descriptor
#'   variables.
#' @param desc A `sas_descriptor` S7 object.
#' @return A data frame carrying the metadata in `haven_meta`.
#' @examples
#' df <- data.frame(A = c("x", "y"), B = c(1, 2))
#' d <- sas_descriptor(df)
#' out <- sas_set_descriptor(df, d)
#' identical(sas_descriptor(out)@lengths, d@lengths)
#' @export
sas_set_descriptor <- function(data, desc) {
  if (!is.data.frame(data)) {
    rlang::abort("`data` must be a data frame.", class = "sasonr_error")
  }
  if (!descriptor_known(desc)) {
    rlang::abort("`desc` must be a sas_descriptor object.", class = "sasonr_error")
  }
  nms <- names(data)
  if (length(data) != length(desc@names) || !identical(tolower(nms), desc@names)) {
    rlang::abort(
      "the columns of `data` must match the variables of `desc`",
      class = "sasonr_error"
    )
  }
  dfm <- attr(data, "haven_meta", exact = TRUE)
  has_dfm <- !is.null(dfm) && S7::S7_inherits(dfm, haven::meta_df_sas)
  has_own_dfm <- !is.null(dfm) && S7::S7_inherits(dfm, sas_df_meta)
  df_meta <- sas_df_meta(
    created = if (has_dfm) S7::prop(dfm, "created") else NULL,
    modified = if (has_dfm) S7::prop(dfm, "modified") else NULL,
    table_name = if (has_dfm) S7::prop(dfm, "table_name") else NULL,
    xpt_version = if (has_dfm) S7::prop(dfm, "xpt_version") else NULL,
    sortedby = desc@sortedby,
    sort_known = desc@sort_known,
    sort_validated = desc@sort_validated,
    typemem = desc@typemem,
    encoding = if (has_dfm) S7::prop(dfm, "encoding") else NULL,
    xattrs = if (has_own_dfm) S7::prop(dfm, "xattrs") else data.frame()
  )
  out <- descriptor_strip_legacy(data)
  for (j in seq_along(out)) {
    x <- out[[j]]
    x <- descriptor_strip_legacy(x)
    fmt <- descriptor_fmt_string(desc@formats[[j]])
    inf <- descriptor_fmt_string(desc@informats[[j]])
    vm <- sas_var_meta(
      format = fmt,
      informat = inf,
      width = as.integer(desc@lengths[j])
    )
    attr(x, "haven_meta") <- vm
    lab <- desc@labels[[j]]
    attr(x, "label") <- if (is.null(lab)) NULL else as.character(lab)
    out[j] <- list(x)
  }
  attr(out, "haven_meta") <- df_meta
  attr(out, "label") <- if (nzchar(desc@memlabel)) desc@memlabel else NULL
  out
}

descriptor_dict_columns_names <- c(
  "libname",
  "memname",
  "memtype",
  "name",
  "type",
  "length",
  "npos",
  "varnum",
  "label",
  "format",
  "informat",
  "idxusage",
  "sortedby",
  "xtype",
  "notnull",
  "precision",
  "scale",
  "transcode"
)

descriptor_dict_columns_num <- c(
  "length",
  "npos",
  "varnum",
  "sortedby",
  "precision",
  "scale"
)

descriptor_dict_tables_names <- c(
  "libname",
  "memname",
  "memtype",
  "dbms_memtype",
  "memlabel",
  "typemem",
  "crdate",
  "modate",
  "nobs",
  "obslen",
  "nvar",
  "protect",
  "compress",
  "encrypt",
  "npage",
  "filesize",
  "pcompress",
  "reuse",
  "bufsize",
  "delobs",
  "nlobs",
  "maxvar",
  "maxlabel",
  "maxgen",
  "gen",
  "attr",
  "indxtype",
  "datarep",
  "sortname",
  "sorttype",
  "sortchar",
  "reqvector",
  "datarepname",
  "encoding",
  "audit",
  "audit_before",
  "audit_admin",
  "audit_error",
  "audit_data",
  "num_character",
  "num_numeric"
)

descriptor_dict_tables_num <- c(
  "crdate",
  "modate",
  "nobs",
  "obslen",
  "nvar",
  "npage",
  "filesize",
  "pcompress",
  "bufsize",
  "delobs",
  "nlobs",
  "maxvar",
  "maxlabel",
  "maxgen",
  "gen",
  "num_character",
  "num_numeric"
)

descriptor_dict_fmt_text <- function(f) {
  txt <- descriptor_fmt_string(f)
  if (is.null(txt)) "" else toupper(txt)
}

descriptor_sas_datetime <- function(x) {
  if (is.null(x)) {
    return(NA_real_)
  }
  as.numeric(x) - as.numeric(sas_epoch) * 86400
}

descriptor_frame_table_name <- function(data) {
  dfm <- attr(data, "haven_meta", exact = TRUE)
  if (!is.null(dfm) && S7::S7_inherits(dfm, haven::meta_df_sas)) {
    tn <- S7::prop(dfm, "table_name")
    if (is.character(tn) && length(tn) == 1L && !is.na(tn) && nzchar(tn)) {
      return(toupper(tn))
    }
  }
  ""
}

descriptor_dict_members <- function(x) {
  if (is.data.frame(x)) {
    return(list(list(
      data = x,
      desc = sas_descriptor(x),
      libname = "WORK",
      memname = descriptor_frame_table_name(x),
      memtype = "DATA"
    )))
  }
  if (descriptor_known(x)) {
    return(list(list(
      data = NULL,
      desc = x,
      libname = "WORK",
      memname = "",
      memtype = "DATA"
    )))
  }
  if (is.list(x)) {
    if (length(x) == 0L) {
      return(list())
    }
    nms <- names(x)
    if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
      rlang::abort("`x` as a list must name every member.", class = "sasonr_error")
    }
    parts <- strsplit(nms, ".", fixed = TRUE)
    lib <- vapply(parts, function(p) if (length(p) > 1L) p[1] else "WORK", "", USE.NAMES = FALSE)
    mem <- vapply(
      parts,
      function(p) if (length(p) > 1L) paste(p[-1L], collapse = ".") else p[1],
      "",
      USE.NAMES = FALSE
    )
    ok <- vapply(
      x,
      function(el) is.data.frame(el) || descriptor_known(el),
      logical(1),
      USE.NAMES = FALSE
    )
    if (!all(ok)) {
      rlang::abort(
        "every element of `x` must be a data frame or a sas_descriptor.",
        class = "sasonr_error"
      )
    }
    return(lapply(seq_along(x), function(i) {
      el <- x[[i]]
      df <- if (is.data.frame(el)) el else NULL
      dsc <- if (is.null(df)) el else sas_descriptor(df)
      list(
        data = df,
        desc = dsc,
        libname = toupper(lib[i]),
        memname = toupper(mem[i]),
        memtype = "DATA"
      )
    }))
  }
  rlang::abort(
    "`x` must be a data frame, a named list of data frames or descriptors, or a sas_descriptor.",
    class = "sasonr_error"
  )
}

descriptor_dict_npos <- function(len, num) {
  n <- length(len)
  npos <- numeric(n)
  n_num <- sum(num)
  if (n_num > 0L) {
    npos[num] <- c(0, cumsum(len[num]))[seq_len(n_num)]
  }
  n_chr <- sum(!num)
  if (n_chr > 0L) {
    npos[!num] <- sum(len[num]) + c(0, cumsum(len[!num]))[seq_len(n_chr)]
  }
  npos
}

descriptor_dict_sort_pos <- function(desc) {
  pos <- numeric(length(desc@names))
  sb <- desc@sortedby
  if (is.list(sb) && is.character(sb$vars) && isTRUE(desc@sort_known)) {
    idx <- match(tolower(desc@disp), tolower(sb$vars))
    found <- !is.na(idx)
    pos[found] <- as.numeric(idx[found])
  }
  pos
}

descriptor_dict_columns_part <- function(m) {
  desc <- m$desc
  nv <- length(desc@names)
  types <- desc@types
  num <- types == "num"
  len <- as.numeric(desc@lengths)
  list(
    libname = rep(m$libname, nv),
    memname = rep(m$memname, nv),
    memtype = rep(m$memtype, nv),
    name = as.character(desc@disp),
    type = types,
    length = len,
    npos = descriptor_dict_npos(len, num),
    varnum = as.numeric(seq_along(desc@names)),
    label = vapply(
      desc@labels,
      function(x) if (is.null(x)) "" else as.character(x),
      "",
      USE.NAMES = FALSE
    ),
    format = vapply(desc@formats, descriptor_dict_fmt_text, "", USE.NAMES = FALSE),
    informat = vapply(desc@informats, descriptor_dict_fmt_text, "", USE.NAMES = FALSE),
    idxusage = rep("", nv),
    sortedby = descriptor_dict_sort_pos(desc),
    xtype = types,
    notnull = rep("no", nv),
    precision = rep(0, nv),
    scale = rep(NA_real_, nv),
    transcode = rep("yes", nv)
  )
}

descriptor_dict_tables_part <- function(m) {
  desc <- m$desc
  dfm <- if (!is.null(m$data)) attr(m$data, "haven_meta", exact = TRUE) else NULL
  has_dfm <- !is.null(dfm) && S7::S7_inherits(dfm, haven::meta_df_sas)
  nobs <- if (is.null(m$data)) NA_real_ else as.numeric(nrow(m$data))
  enc <- if (has_dfm) S7::prop(dfm, "encoding") else ""
  list(
    libname = m$libname,
    memname = m$memname,
    memtype = m$memtype,
    memlabel = desc@memlabel,
    typemem = desc@typemem,
    crdate = if (has_dfm) descriptor_sas_datetime(S7::prop(dfm, "created")) else NA_real_,
    modate = if (has_dfm) descriptor_sas_datetime(S7::prop(dfm, "modified")) else NA_real_,
    nobs = nobs,
    nvar = as.numeric(length(desc@names)),
    delobs = if (identical(m$memtype, "VIEW")) NA_real_ else 0,
    nlobs = nobs,
    encoding = enc,
    num_character = as.numeric(sum(desc@types == "char")),
    num_numeric = as.numeric(sum(desc@types == "num"))
  )
}

descriptor_dict_columns_tibble <- function(parts) {
  n <- sum(vapply(parts, function(p) length(p$libname), integer(1), USE.NAMES = FALSE))
  out <- stats::setNames(
    lapply(descriptor_dict_columns_names, function(nm) {
      vals <- lapply(parts, function(p) p[[nm]])
      v <- unlist(vals, use.names = FALSE)
      if (nm %in% descriptor_dict_columns_num) as.numeric(v) else as.character(v)
    }),
    descriptor_dict_columns_names
  )
  tibble::as_tibble(out, .rows = n)
}

descriptor_dict_tables_tibble <- function(parts) {
  num_cols <- descriptor_dict_tables_num
  out <- stats::setNames(
    lapply(descriptor_dict_tables_names, function(nm) {
      if (nm %in% num_cols) {
        vapply(parts, function(p) as.numeric(p[[nm]] %||% NA_real_), numeric(1), USE.NAMES = FALSE)
      } else {
        vapply(parts, function(p) as.character(p[[nm]] %||% ""), character(1), USE.NAMES = FALSE)
      }
    }),
    descriptor_dict_tables_names
  )
  tibble::as_tibble(out, .rows = length(parts))
}

#' Dictionary column rows from data frames or descriptors
#'
#' Pure function (no session) returning rows in the dictionary column schema
#' of core `R/sql_dictionary.R`. Member names come from list names (`LIB.MEM` or
#' `MEM`, with library default `WORK`) or from the frame `table_name` metadata
#' (or `""` when unknown), with library `"WORK"` for a single frame. Format and
#' informat strings are upper case as in the core rows. Character fields with
#' no stored source default to `""` and numeric fields without a known value
#' to `NA_real_`.
#'
#' @param x A data frame, a named list of data frames or descriptors, or a
#'   `sas_descriptor` object.
#' @return A tibble with one row per variable and the dictionary column names.
#' @examples
#' cols <- sas_dictionary_columns(list("WORK.A" = data.frame(x = 1:2)))
#' cols[, c("libname", "memname", "name", "type", "length", "varnum")]
#' @export
sas_dictionary_columns <- function(x) {
  members <- descriptor_dict_members(x)
  parts <- lapply(members, descriptor_dict_columns_part)
  descriptor_dict_columns_tibble(parts)
}

#' Dictionary table rows from data frames or descriptors
#'
#' Pure function (no session) returning rows in the dictionary table schema
#' of core `R/sql_dictionary.R`. Observation counts come from rows when data
#' frames are given and are missing (`NA_real_`) for a descriptor without data.
#' Host, security and file fields without a source in metadata are missing or
#' empty strings in raw rows.
#'
#' @param x A data frame, a named list of data frames or descriptors, or a
#'   `sas_descriptor` object.
#' @return A tibble with one row per member and the dictionary table columns.
#' @examples
#' tabs <- sas_dictionary_tables(list("WORK.A" = data.frame(x = 1:2)))
#' tabs[, c("libname", "memname", "memtype", "nobs", "nvar")]
#' @export
sas_dictionary_tables <- function(x) {
  members <- descriptor_dict_members(x)
  parts <- lapply(members, descriptor_dict_tables_part)
  descriptor_dict_tables_tibble(parts)
}

# Descriptor field lookups and data set KEEP/DROP/RENAME plan on variables
# (moved from core in spec 29 phase A5 beside the descriptor).

# One variable's value of descriptor property `prop` (default when the
# variable or its value is missing).
descriptor_value <- function(m, prop, v, default = NULL) {
  i <- match(v, m@names)
  if (is.na(i)) {
    return(default)
  }
  val <- S7::prop(m, prop)[[i]]
  if (is.null(val)) default else val
}

# The values of descriptor property `prop` for the variables `vars`, in that
# order, as a list (NULL where a variable or a property value is missing).
descriptor_lookup <- function(m, prop, vars = m@names) {
  vals <- S7::prop(m, prop)
  idx <- match(vars, m@names)
  lapply(idx, function(i) if (is.na(i)) NULL else vals[[i]])
}

#' KEEP=, DROP= and RENAME= on an input data set
#'
#' The input role of the data set option component (DATA step SET/MERGE,
#' PROC DATA=, PROC SQL FROM). A wrong name is an ERROR followed by
#' "ERROR: Invalid DROP, KEEP, or RENAME option on file WORK.X." and the step
#' (the PROC SQL statement) stops: KEEP=/DROP= naming a variable that is not
#' on the data set ("The variable x in the DROP, KEEP, or RENAME list has
#' never been referenced."), RENAME= of an old name that is not on it
#' ("Variable x is not on file WORK.X."), RENAME= giving two variables one
#' name ("Variable y already exists on file WORK.X."). RENAME= of a variable
#' that KEEP=/DROP= removes fails loud.
#'
#' @param vars The variables of the data set.
#' @param opts The options from `parse_ds_options()`.
#' @param file The data set name.
#' @param line SAS line for the conditions.
#' @param sql In PROC SQL: every ERROR is raised as found while the statement
#'   is read (no syntax-check mode at QUIT); a RENAME= clash fails loud.
#' @return `list(vars, names)`: the variables read (old names) and their names
#'   after RENAME=.
#' @noRd
ds_in_plan <- function(vars, opts, file, line = NULL, sql = FALSE) {
  invalid <- paste0(
    "\nERROR: Invalid DROP, KEEP, or RENAME option on file WORK.",
    toupper(file),
    "."
  )
  err <- function(msg, syntax = FALSE) {
    if (sql || syntax) {
      abort_syntax(paste0(msg, invalid), line)
    } else {
      abort_runtime(paste0(msg, invalid), line)
    }
  }
  for (opt in c("keep", "drop")) {
    if (is.null(opts[[opt]])) {
      next
    }
    miss <- setdiff(resolve_ds_items(opts[[opt]], vars, line), vars)
    if (length(miss) > 0) {
      err(paste0(
        "The variable ",
        ds_item_text(opts[[opt]], miss[1]),
        " in the DROP, KEEP, or RENAME list has never been referenced."
      ))
    }
  }
  keep <- vars
  if (!is.null(opts$keep)) {
    keep <- intersect(keep, resolve_ds_items(opts$keep, vars, line))
  }
  if (!is.null(opts$drop)) {
    keep <- setdiff(keep, resolve_ds_items(opts$drop, vars, line))
  }
  out <- keep
  if (!is.null(opts$rename)) {
    old <- names(opts$rename)
    if (any(!old %in% keep & old %in% vars)) {
      abort_unsupported("RENAME= of a variable that KEEP=/DROP= removes", line)
    }
    if (any(!old %in% vars)) {
      err(paste0("Variable ", old[!old %in% vars][1], " is not on file WORK.", toupper(file), "."))
    }
    out[match(old, keep)] <- unname(opts$rename)
  }
  if (anyDuplicated(out)) {
    if (sql) {
      abort_unsupported("RENAME= in PROC SQL giving two columns one name", line)
    }
    err(
      sprintf(
        "Variable %s already exists on file WORK.%s.",
        out[anyDuplicated(out)],
        toupper(file)
      ),
      syntax = TRUE
    )
  }
  list(vars = keep, names = out)
}

resolve_ds_items <- function(items, vars, line) {
  vctrs::list_unchop(
    lapply(items, function(it) {
      switch(
        it$kind,
        name = it$name,
        range = expand_numbered_range(it$from, it$to, line),
        prefix = vars[startsWith(vars, it$prefix)],
        abort_unsupported("this variable list form in a data set option", line)
      )
    }),
    ptype = character(),
    name_spec = rlang::zap()
  )
}

# The name of `name` as written in the variable-list items (else `name`).
ds_item_text <- function(items, name) {
  for (it in items) {
    if (identical(it$kind, "name") && identical(it$name, name)) return(it$text %||% name)
  }
  name
}

# Expand a numbered variable range such as x1-x3.
expand_numbered_range <- function(from, to, line = NULL) {
  a <- split_trailing_digits(from)
  b <- split_trailing_digits(to)
  if (is.na(a$width) || is.na(b$width) || a$base != b$base || a$width > b$width) {
    abort_syntax(paste0("invalid variable range ", from, "-", to), line)
  }
  paste0(a$base, seq(a$width, b$width))
}
