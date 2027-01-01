# S7 variable and frame metadata classes and dictionary rows -------------------

test_that("sas_var_meta and sas_df_meta extend haven SAS meta classes", {
  vm <- sas_var_meta()
  expect_true(S7::S7_inherits(vm, haven::meta_var_sas))
  expect_null(vm@format)
  expect_null(vm@informat)
  expect_null(vm@width)
  expect_identical(S7::prop_names(vm), c("format", "informat", "width"))

  dm <- sas_df_meta()
  expect_true(S7::S7_inherits(dm, haven::meta_df_sas))
  expect_null(dm@created)
  expect_null(dm@modified)
  expect_null(dm@table_name)
  expect_null(dm@xpt_version)
  expect_null(dm@sortedby)
  expect_true(dm@sort_known)
  expect_false(dm@sort_validated)
  expect_identical(dm@typemem, "")
  expect_null(dm@encoding)
  expect_true(is.data.frame(dm@xattrs))
  expect_identical(nrow(dm@xattrs), 0L)
  expect_identical(
    S7::prop_names(dm),
    c(
      "created",
      "modified",
      "table_name",
      "xpt_version",
      "encoding",
      "sortedby",
      "sort_known",
      "sort_validated",
      "typemem",
      "xattrs"
    )
  )
  # Five extra properties beyond haven::meta_df_sas (encoding is inherited).
  extras <- setdiff(S7::prop_names(dm), S7::prop_names(haven::meta_df_sas()))
  expect_identical(
    extras,
    c("sortedby", "sort_known", "sort_validated", "typemem", "xattrs")
  )
  expect_identical(sas_df_meta(encoding = "UTF-8")@encoding, "UTF-8")
})

test_that("sas_df_meta sort and scalar validators reject invalid values", {
  ok <- sas_df_meta(
    sortedby = list(
      vars = c("a", "b"),
      descending = c(FALSE, TRUE),
      nodupkey = FALSE,
      noduprec = TRUE
    ),
    sort_validated = TRUE
  )
  expect_true(S7::S7_inherits(ok, haven::meta_df_sas))

  expect_error(sas_df_meta(sort_known = NA), "sort_known")
  expect_error(sas_df_meta(sort_validated = NA), "sort_validated")
  expect_error(sas_df_meta(sort_known = c(TRUE, FALSE)), "sort_known")
  expect_error(
    sas_df_meta(sort_known = FALSE, sortedby = list(vars = "a", descending = FALSE)),
    "sortedby"
  )
  expect_error(sas_df_meta(sort_validated = TRUE), "sort_validated")
  expect_error(sas_df_meta(sortedby = list(vars = 1L, descending = FALSE)), "vars")
  expect_error(
    sas_df_meta(sortedby = list(vars = c("a", "b"), descending = FALSE)),
    "descending"
  )
  expect_error(sas_df_meta(sortedby = list(vars = "a")), "descending")
  expect_error(sas_df_meta(typemem = c("A", "B")), "typemem")
  expect_error(sas_df_meta(typemem = NA_character_), "typemem")
})

test_that("haven::meta stores and returns sas_var_meta and sas_df_meta", {
  df <- data.frame(grp = c("a", "bb"), val = c(1.5, 2.5))
  vm1 <- sas_var_meta(format = "$4.", informat = "$4.", width = 4L)
  vm2 <- sas_var_meta(format = "BEST12.3", informat = "BEST12.", width = 8L)
  dm <- sas_df_meta(
    created = as.POSIXct("2020-01-02 03:04:05", tz = "UTC"),
    modified = as.POSIXct("2021-06-07 08:09:10", tz = "UTC"),
    table_name = "ALPHA",
    typemem = "DATA",
    encoding = "UTF-8"
  )

  meta_set <- getExportedValue("haven", "meta<-")
  df$grp <- meta_set(df$grp, value = vm1)
  df$val <- meta_set(df$val, value = vm2)
  df <- meta_set(df, value = dm)

  expect_identical(attr(df$grp, "haven_meta", exact = TRUE), vm1)
  expect_identical(haven::meta(df$grp, vendor = "sas"), vm1)
  expect_identical(haven::meta(df$val), vm2)
  expect_identical(attr(df, "haven_meta", exact = TRUE), dm)
  expect_identical(haven::meta(df, vendor = "sas"), dm)

  d <- sas_descriptor(df)
  expect_identical(d@lengths, c(4L, 8L))
  expect_identical(d@formats[[1]]$text, "$4.")
  expect_identical(d@formats[[2]]$text, "best12.3")
  expect_identical(d@informats[[2]]$text, "best12.")
})

test_that("sas_descriptor reads haven_meta and ignores legacy attributes", {
  df <- data.frame(A = c("x", "éé"), B = c(1, 2), C = c("a", "b"), D = 1:2)
  attr(df$A, "label") <- "Alpha label"
  attr(df$A, "haven_meta") <- sas_var_meta(format = "$8.", informat = "$8.", width = 12L)
  attr(df$B, "haven_meta") <- haven::meta_var_sas(
    format = "DATE9.",
    informat = "DATE7.",
    width = 4L
  )
  attr(df$C, "haven_meta") <- sas_var_meta(width = NULL)
  attr(df$A, "format.sas") <- "$1."
  attr(df$A, "sasonr.length") <- 3L
  attr(df$B, "sasonr.length") <- 8L
  attr(df$B, "sasonr.informat") <- "5."
  attr(df$A, "sasonr.type") <- "num"

  dfm <- sas_df_meta(
    created = as.POSIXct("2019-05-06 07:08:09", tz = "UTC"),
    modified = as.POSIXct("2020-06-07 08:09:10", tz = "UTC"),
    sortedby = list(
      vars = c("b", "a"),
      descending = c(TRUE, FALSE),
      nodupkey = FALSE,
      noduprec = FALSE
    ),
    sort_validated = TRUE,
    typemem = "CORR",
    encoding = "UTF-8"
  )
  attr(df, "haven_meta") <- dfm
  attr(df, "label") <- "Frame label"
  attr(df, "sasonr.typemem") <- "OLDTYPE"
  attr(df, "sasonr.sortedby") <- list(unknown = TRUE)

  d <- sas_descriptor(df)
  expect_true(descriptor_known(d))
  expect_identical(d@lengths, c(12L, 4L, 1L, 8L))
  expect_identical(d@types, c("char", "num", "char", "num"))
  expect_identical(d@labels, list("Alpha label", NULL, NULL, NULL))
  expect_identical(d@formats[[1]]$text, "$8.")
  expect_identical(d@formats[[2]]$text, "date9.")
  expect_identical(d@informats[[2]]$text, "date7.")
  expect_null(d@formats[[3]])
  expect_identical(d@memlabel, "Frame label")
  expect_identical(d@typemem, "CORR")
  expect_identical(d@sortedby$vars, c("b", "a"))
  expect_true(d@sort_known)
  expect_true(d@sort_validated)

  # Inherited encoding on frame meta flows into dictionary table rows.
  expect_identical(haven::meta(df)@encoding, "UTF-8")
  tabs <- sas_dictionary_tables(df)
  expect_identical(tabs$encoding, "UTF-8")
  expect_identical(tabs$typemem, "CORR")

  # Plain haven frame metadata encoding also flows into dictionary rows.
  attr(df, "haven_meta") <- haven::meta_df_sas(encoding = "EUC-JP")
  expect_identical(sas_dictionary_tables(df)$encoding, "EUC-JP")

  # Plain haven frame metadata (without our extra properties) gets defaults.
  attr(df, "haven_meta") <- haven::meta_df_sas(table_name = "PLAIN")
  dp <- sas_descriptor(df)
  expect_identical(dp@typemem, "")
  expect_null(dp@sortedby)
  expect_true(dp@sort_known)
  expect_false(dp@sort_validated)

  # Metadata of another vendor fails loud.
  attr(df, "haven_meta") <- haven::meta_df_spss()
  expect_error(sas_descriptor(df), class = "sasonr_unsupported")
  attr(df, "haven_meta") <- NULL
  attr(df$A, "haven_meta") <- haven::meta_var_spss()
  expect_error(sas_descriptor(df), class = "sasonr_unsupported")
})

test_that("zero-row data frame length comes from width metadata", {
  df <- data.frame(ch = character(), nm = numeric())
  attr(df$ch, "haven_meta") <- sas_var_meta(width = 20L)
  attr(df$nm, "haven_meta") <- sas_var_meta(width = 5L)
  d <- sas_descriptor(df)
  expect_identical(d@lengths, c(20L, 5L))
  expect_identical(d@types, c("char", "num"))
})

test_that("numeric lengths 3 to 8 come from width metadata", {
  df <- data.frame(
    n3 = c(1, 2),
    n4 = c(1, 2),
    n5 = c(1, 2),
    n6 = c(1, 2),
    n7 = c(1, 2),
    n8 = c(1, 2)
  )
  ws <- c(3L, 4L, 5L, 6L, 7L, 8L)
  for (j in seq_along(df)) {
    attr(df[[j]], "haven_meta") <- sas_var_meta(width = ws[j])
  }
  d <- sas_descriptor(df)
  expect_identical(d@lengths, c(3L, 4L, 5L, 6L, 7L, 8L))
})

test_that("sas_set_descriptor round-trips descriptor and writes S7 meta", {
  df <- data.frame(A = c("x", "y"), B = c(1, 2))
  attr(df$A, "label") <- "Col A"
  attr(df$A, "haven_meta") <- sas_var_meta(format = "$4.", informat = "$4.", width = 10L)
  attr(df$B, "haven_meta") <- sas_var_meta(format = "BEST8.", width = 4L)
  xat <- data.frame(attr_name = "k", stringsAsFactors = FALSE)
  xat$value <- list("v")
  attr(df, "haven_meta") <- sas_df_meta(
    encoding = "LATIN1",
    xattrs = xat,
    sortedby = list(vars = "b", descending = TRUE, nodupkey = FALSE, noduprec = FALSE),
    sort_validated = TRUE,
    typemem = "DATA"
  )
  attr(df, "label") <- "Member label"
  d <- sas_descriptor(df)

  target <- data.frame(A = character(3), B = numeric(3))
  attr(target, "haven_meta") <- sas_df_meta(encoding = "LATIN1", xattrs = xat)
  attr(target$A, "format.sas") <- "$1."
  attr(target$A, "sasonr.length") <- 2L
  attr(target, "sasonr.typemem") <- "WRONG"
  out <- sas_set_descriptor(target, d)

  expect_identical(sas_descriptor(out), d)
  expect_true(S7::S7_inherits(haven::meta(out$A), sas_var_meta))
  expect_true(S7::S7_inherits(haven::meta(out$B), sas_var_meta))
  expect_true(S7::S7_inherits(haven::meta(out), sas_df_meta))
  expect_identical(haven::meta(out)@encoding, "LATIN1")
  expect_identical(haven::meta(out)@xattrs, xat)
  expect_identical(attr(out$A, "label"), "Col A")
  expect_identical(attr(out, "label"), "Member label")
  expect_null(attr(out$A, "format.sas"))
  expect_null(attr(out$A, "sasonr.length"))
  expect_null(attr(out, "sasonr.typemem"))
  expect_identical(as.vector(out$A), as.vector(target$A))
  expect_identical(as.vector(out$B), as.vector(target$B))

  expect_error(sas_set_descriptor("no", d), "data frame")
  expect_error(sas_set_descriptor(data.frame(A = "x", B = 1), "no"), "sas_descriptor")
  expect_error(sas_set_descriptor(data.frame(Z = "x", Y = 1), d), "columns")
})

test_that("sas_dictionary_columns returns core schema and values", {
  cols_names <- c(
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
  cols_num <- c("length", "npos", "varnum", "sortedby", "precision", "scale")

  df1 <- data.frame(S = c("a", "b", "c"), N = c(1, 2, 3), stringsAsFactors = FALSE)
  attr(df1$S, "haven_meta") <- sas_var_meta(format = "$3.", width = 3L)
  attr(df1$N, "haven_meta") <- sas_var_meta(format = "date9.", informat = "date7.", width = 4L)
  attr(df1$S, "label") <- "String"
  attr(df1, "haven_meta") <- sas_df_meta(
    typemem = "",
    encoding = "UTF-8",
    sortedby = list(vars = "S", descending = FALSE, nodupkey = FALSE, noduprec = FALSE)
  )
  df2 <- data.frame(Q = c("x", "y"), stringsAsFactors = FALSE)
  attr(df2, "haven_meta") <- sas_df_meta(table_name = "OTHER")

  cols <- sas_dictionary_columns(list("work.alpha" = df1, beta = df2))
  expect_true(is.data.frame(cols))
  expect_identical(names(cols), cols_names)
  for (nm in cols_names) {
    if (nm %in% cols_num) {
      expect_type(cols[[nm]], "double")
    } else {
      expect_type(cols[[nm]], "character")
    }
  }
  expect_identical(cols$libname, c("WORK", "WORK", "WORK"))
  expect_identical(cols$memname, c("ALPHA", "ALPHA", "BETA"))
  expect_identical(cols$memtype, c("DATA", "DATA", "DATA"))
  expect_identical(cols$name, c("S", "N", "Q"))
  expect_identical(cols$type, c("char", "num", "char"))
  expect_identical(cols$length, c(3, 4, 1))
  expect_identical(cols$npos, c(4, 0, 0))
  expect_identical(cols$varnum, c(1, 2, 1))
  expect_identical(cols$label, c("String", "", ""))
  expect_identical(cols$format, c("$3.", "DATE9.", ""))
  expect_identical(cols$informat, c("", "DATE7.", ""))
  expect_identical(cols$sortedby, c(1, 0, 0))
  expect_identical(cols$xtype, cols$type)
  expect_identical(cols$notnull, c("no", "no", "no"))
  expect_identical(cols$precision, c(0, 0, 0))
  expect_true(all(is.na(cols$scale)))
  expect_identical(cols$transcode, c("yes", "yes", "yes"))

  # Descriptor-only input and a single data frame with table_name fallback.
  d <- sas_descriptor(df1)
  from_desc <- sas_dictionary_columns(d)
  expect_identical(from_desc$name, c("S", "N"))
  expect_identical(from_desc$libname, c("WORK", "WORK"))

  attr(df2, "haven_meta") <- sas_df_meta(table_name = "single_name")
  single_cols <- sas_dictionary_columns(df2)
  expect_identical(single_cols$memname, "SINGLE_NAME")

  empty_cols <- sas_dictionary_columns(list())
  expect_identical(names(empty_cols), cols_names)
  expect_identical(nrow(empty_cols), 0L)
  expect_error(sas_dictionary_columns(list(df2)), "name every member")
})

test_that("sas_dictionary_tables returns core schema and values", {
  tabs_names <- c(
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
  tabs_num <- c(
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

  df1 <- data.frame(S = c("a", "b", "c"), N = c(1, 2, 3), stringsAsFactors = FALSE)
  attr(df1, "haven_meta") <- sas_df_meta(
    created = as.POSIXct("1960-01-02 00:00:00", tz = "UTC"),
    modified = as.POSIXct("1960-01-03 00:00:00", tz = "UTC"),
    typemem = "",
    encoding = "UTF-8"
  )
  attr(df1, "label") <- "First member"
  df2 <- data.frame(Q = c("x", "y"), stringsAsFactors = FALSE)

  tabs <- sas_dictionary_tables(list("work.alpha" = df1, beta = df2))
  expect_true(is.data.frame(tabs))
  expect_identical(names(tabs), tabs_names)
  for (nm in tabs_names) {
    if (nm %in% tabs_num) {
      expect_type(tabs[[nm]], "double")
    } else {
      expect_type(tabs[[nm]], "character")
    }
  }
  expect_identical(tabs$libname, c("WORK", "WORK"))
  expect_identical(tabs$memname, c("ALPHA", "BETA"))
  expect_identical(tabs$memtype, c("DATA", "DATA"))
  expect_identical(tabs$memlabel, c("First member", ""))
  expect_identical(tabs$encoding, c("UTF-8", ""))
  expect_identical(tabs$nobs, c(3, 2))
  expect_identical(tabs$nlobs, c(3, 2))
  expect_identical(tabs$nvar, c(2, 1))
  expect_identical(tabs$num_character, c(1, 1))
  expect_identical(tabs$num_numeric, c(1, 0))
  expect_identical(tabs$delobs, c(0, 0))
  expect_identical(tabs$crdate, c(86400, NA_real_))
  expect_identical(tabs$modate, c(172800, NA_real_))
  expect_true(all(is.na(tabs$filesize)))

  # A bare descriptor has no observation count (missing, not zero).
  desc_tabs <- sas_dictionary_tables(sas_descriptor(df1))
  expect_identical(nrow(desc_tabs), 1L)
  expect_true(is.na(desc_tabs$nobs))

  empty_tabs <- sas_dictionary_tables(list())
  expect_identical(names(empty_tabs), tabs_names)
  expect_identical(nrow(empty_tabs), 0L)
})

test_that("pure new_descriptor and core helpers keep their contracts", {
  nd <- new_descriptor(
    names = c("a", "b"),
    disp = c("A", "b"),
    types = c("num", "char"),
    lengths = c(8L, 3L),
    formats = list(NULL, NULL),
    informats = list(NULL, NULL),
    labels = list(NULL, NULL)
  )
  expect_true(descriptor_known(nd))
  expect_false(descriptor_known(sas_var_meta()))
  expect_identical(length(S7::prop_names(nd)), 12L)
})
