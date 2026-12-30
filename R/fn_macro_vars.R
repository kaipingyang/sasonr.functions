#' SAS `SYMGET(argument)`
#'
#' Value of a macro variable at run time. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param symtab Macro symbol table to look the variable up in (an environment or macro session supplied by the generated code; not part of the SAS syntax).
#' @param name Character name of the macro variable, not case sensitive; trailing blanks are ignored. A blank or invalid name gives a blank result with a note in the log.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Reads the macro symbol table of the running SAS program.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_symget.R
#' @family macro functions
#' @name sas_fn_symget
NULL

#' @export
sas_fn_symget <- function(symtab, name, .at = NULL) {
  rt <- .fn_sink$state()
  vapply(
    as_sas_chr(name),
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
        fn_macro_lookup(symtab, tolower(nm))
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
#' @param .work The WORK library to look in: an environment whose objects are the WORK data sets (for example `list2env(res$work)` for a result `res` of `sas_run()`; translated code passes the one of the running program). Without it a WORK member fails loud; SASHELP members are looked up in the SASHELP directory.
#' @template fn-at
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: sasonr has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example examples/sas_fn_exist.R
#' @family special functions
#' @name sas_fn_exist
NULL

# EXIST(member <, type>): 1 when the member exists, 0 otherwise.  WORK and
# SASHELP are the libraries sasonr knows (R/sashelp.R).  The type argument is a
# member type: 'DATA' is supported, an explicit 'ANY' is not a valid member type
# and gives 0, and any other type fails loud because it is not supported.
#' @export
sas_fn_exist <- function(name, type = NULL, .work = NULL, .at = NULL) {
  n <- max(length(name), if (is.null(type)) 1L else length(type))
  nm <- rep_len(as_sas_chr(name), n)
  ty <- if (is.null(type)) {
    rep_len(NA_character_, n)
  } else {
    rep_len(toupper(trimws(as_sas_chr(type))), n)
  }
  vapply(seq_len(n), function(i) sas_exist_one(nm[i], ty[i], .work, .at), 0)
}
