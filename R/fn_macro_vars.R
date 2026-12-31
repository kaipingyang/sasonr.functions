#' SAS `SYMGET(argument)`
#'
#' Value of a macro variable at run time. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param name Character name of the macro variable, not case sensitive; trailing blanks are ignored. A blank or invalid name gives a blank result with a note in the log.
#' @param symtab Macro variable values: a named character vector, a list or an environment. The caller resolves the scope (local before global); the names may be any case.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Reads macro variable values the caller supplies; the caller resolves the scope.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_symget.R
#' @family macro functions
#' @name sas_fn_symget
NULL

# The value of macro variable `name` in the supplied symbol table: a named
# character vector or list (case-insensitive names), or an environment.
fn_macro_value <- function(symtab, name, sym_names = NULL) {
  if (is.environment(symtab)) {
    v <- get0(name, envir = symtab, inherits = FALSE)
    if (!is.null(v)) {
      return(v)
    }
    nms <- ls(symtab, all.names = TRUE)
    i <- match(name, tolower(nms))
    if (is.na(i)) {
      return(NULL)
    }
    return(get0(nms[i], envir = symtab, inherits = FALSE))
  }
  if (!is.character(symtab) && !is.list(symtab)) {
    return(NULL)
  }
  if (is.null(sym_names)) {
    return(NULL)
  }
  i <- match(name, sym_names)
  if (is.na(i)) NULL else symtab[[i]]
}

#' @export
sas_fn_symget <- function(name, symtab, .at = NULL) {
  rt <- .fn_sink$state()
  sym_names <- names(symtab)
  if (!is.null(sym_names)) {
    sym_names <- tolower(chr_rtrim(sym_names))
  }
  vapply(
    auto_num_to_chr(name),
    function(nm0) {
      # trailing blanks are ignored; a leading blank makes the name invalid (blank result,
      # NOTE "Invalid argument to function SYMGET(' mv ')", _ERROR_)
      nm <- chr_rtrim(nm0)
      if (!nzchar(nm)) {
        rt$stop_step <- TRUE
        .fn_sink$event("macro.blank_name")
      }
      if (nchar(nm) > 32) {
        rt$stop_step <- TRUE
        .fn_sink$event(
          "macro.name_too_long",
          name = toupper(substr(nm, 1L, 33L))
        )
      }
      v <- if (nchar(nm) > 32 || !grepl("^[A-Za-z_][A-Za-z0-9_]*$", nm)) {
        NULL
      } else {
        fn_macro_value(symtab, tolower(nm), sym_names)
      }
      if (is.null(v)) {
        note_invalid_arg(
          "symget",
          NULL,
          .at,
          args = list(if (nzchar(nm)) nm0 else " "),
          math = FALSE,
          trim = FALSE
        )
        return("")
      }
      fn_macro_unmask(v)
    },
    "",
    USE.NAMES = FALSE
  )
}
#' SAS `EXIST(member-name <, member-type>)`
#'
#' Whether a SAS library member exists (1) or not (0). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param name Name.
#' @param type Argument `type` of the SAS function.
#' @param members Existing members: a character vector of `LIB.MEMBER` names (upper case), or a function(name, type) returning TRUE/FALSE. A member name without a library is in WORK.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_exist.R
#' @family special functions
#' @name sas_fn_exist
NULL

# EXIST(member <, type>): 1 when the member exists, 0 otherwise.  The type
# argument is a member type: 'DATA' is supported, an explicit 'ANY' is not a
# valid member type and gives 0, and any other type fails loud because it is
# not supported.  The membership source is `members`: a vector of LIB.MEMBER
# names or a function(name, type) that answers for one member.
#' @export
sas_fn_exist <- function(name, type = NULL, members, .at = NULL) {
  member_fun <- if (is.function(members)) members else NULL
  member_vec <- if (is.null(member_fun)) {
    if (!is.character(members)) {
      abort_unsupported("EXIST() members must be a character vector or a function")
    }
    toupper(trimws(members))
  } else {
    NULL
  }
  n <- max(length(name), if (is.null(type)) 1L else length(type))
  nm <- rep_len(auto_num_to_chr(name), n)
  ty <- if (is.null(type)) {
    rep_len(NA_character_, n)
  } else {
    rep_len(toupper(trimws(auto_num_to_chr(type))), n)
  }
  vapply(seq_len(n), function(i) sas_exist_one(nm[i], ty[i], member_fun, member_vec, .at), 0)
}

sas_exist_one <- function(nm, type, member_fun = NULL, member_vec = NULL, .at = NULL) {
  nm <- trimws(nm)
  if (is.na(nm) || !nzchar(nm)) {
    abort_unsupported("EXIST() of a missing or blank member name (not supported)")
  }
  # an explicit TYPE='ANY' is not a valid member type: EXIST returns 0
  if (!is.na(type) && identical(type, "ANY")) {
    return(0)
  }
  if (!is.na(type) && !identical(type, "DATA")) {
    abort_unsupported(paste0("EXIST() with TYPE='", type, "' (only DATA is supported)"))
  }
  dot <- regexpr("\\.", nm)
  if (dot > 0) {
    lib <- tolower(substr(nm, 1L, dot - 1L))
    mem <- substr(nm, dot + 1L, nchar(nm))
  } else {
    lib <- "work"
    mem <- nm
  }
  mem <- tolower(trimws(mem))
  if (!nzchar(mem)) {
    abort_unsupported("EXIST() with an empty member name (not supported)")
  }
  full <- if (lib %in% c("work", "w")) {
    paste0("WORK.", toupper(mem))
  } else {
    paste0(toupper(lib), ".", toupper(mem))
  }
  found <- if (is.null(member_fun)) {
    full %in% member_vec
  } else {
    isTRUE(member_fun(full, if (is.na(type)) NULL else type))
  }
  as.numeric(found)
}
