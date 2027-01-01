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

#' Data set descriptor
#'
#' The shape of a data frame without its rows: the variables, types, lengths,
#' formats, informats and labels. The length of a character column comes from
#' its `sasonr.length` attribute, or is the longest value in bytes when the
#' attribute is absent; a numeric column has length 8 unless its
#' `sasonr.length` attribute says otherwise. Labels and formats are read from
#' the column attributes (`label`, `format.sas` / `haven_meta`,
#' `sasonr.informat`). The data set attributes are read too (`label` and
#' `sasonr.typemem`); a `sasonr.sortedby` list sets `sortedby` and leaves
#' `sort_validated` FALSE (a sort claimed on a data frame is not validated),
#' `list(unknown = TRUE)` sets `sort_known = FALSE`.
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
  typemem <- attr(data, "sasonr.typemem", exact = TRUE)
  if (!is.null(typemem)) {
    if (!is.character(typemem) || length(typemem) != 1L || is.na(typemem)) {
      rlang::abort("the data set type is not a single string", class = "sasonr_attr_invalid")
    }
  } else {
    typemem <- ""
  }
  sb <- attr(data, "sasonr.sortedby", exact = TRUE)
  sortedby <- NULL
  sort_known <- TRUE
  sort_validated <- FALSE
  if (!is.null(sb)) {
    if (!is.list(sb)) {
      rlang::abort("the sort attribute is not a list", class = "sasonr_attr_invalid")
    }
    if (identical(sb, list(unknown = TRUE))) {
      sort_known <- FALSE
    } else {
      sortedby <- sb
    }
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
      attr(x, "sasonr.type", exact = TRUE) %||% "num"
    }
    if (!is.character(type) || length(type) != 1L || !type %in% descriptor_types) {
      rlang::abort(paste0("column ", col, " has no SAS type."), class = "sasonr_attr_invalid")
    }
    types[j] <- type
    len <- attr(x, "sasonr.length", exact = TRUE)
    lengths[j] <- if (is.null(len)) {
      as.integer(descriptor_default(x))
    } else {
      if (!is.numeric(len) || length(len) != 1L || is.na(len) || len != as.integer(len)) {
        rlang::abort(
          paste0("the length attribute of column ", col, " is not a whole number"),
          class = "sasonr_attr_invalid"
        )
      }
      as.integer(len)
    }
    lab <- attr(x, "label", exact = TRUE)
    if (!is.null(lab)) {
      if (!is.character(lab) || length(lab) != 1L || is.na(lab)) {
        rlang::abort(
          paste0("the label of column ", col, " is not a single string"),
          class = "sasonr_attr_invalid"
        )
      }
      labels[[j]] <- lab
    }
    fmt <- descriptor_fmt_attr(attr(x, "format.sas", exact = TRUE), "format", col)
    inf <- descriptor_fmt_attr(attr(x, "sasonr.informat", exact = TRUE), "informat", col)
    hm <- attr(x, "haven_meta", exact = TRUE)
    if (!is.null(hm)) {
      hf <- descriptor_fmt_haven(hm, "format", col)
      hi <- descriptor_fmt_haven(hm, "informat", col)
      if (
        !is.null(hf) &&
          !is.null(fmt) &&
          !identical(toupper(hf$text), toupper(fmt$text))
      ) {
        rlang::abort(
          paste0(
            "column ",
            col,
            " has the format ",
            toupper(hf$text),
            " in haven_meta and ",
            toupper(fmt$text),
            " in format.sas"
          ),
          class = "sasonr_attr_conflict"
        )
      }
      if (
        !is.null(hi) &&
          !is.null(inf) &&
          !identical(toupper(hi$text), toupper(inf$text))
      ) {
        rlang::abort(
          paste0(
            "column ",
            col,
            " has the informat ",
            toupper(hi$text),
            " in haven_meta and ",
            toupper(inf$text),
            " in sasonr.informat"
          ),
          class = "sasonr_attr_conflict"
        )
      }
      if (is.null(fmt)) {
        fmt <- hf
      }
      if (is.null(inf)) inf <- hi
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
    sortedby = sortedby,
    sort_known = sort_known,
    sort_validated = sort_validated
  )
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
