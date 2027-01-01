# WORK views ------------------------------------------------------------------

# A scratch view of WORK `work` (an environment) for a step that may be run
# again: an empty environment whose parent is WORK, of class
# "sasonr_work_view".  Reads (`view[[nm]]`, `view$nm`) see the members the
# step wrote, else those of WORK; writes stay in the view; the members named
# in `empty` read with 0 observations.  WORK is neither changed nor copied:
# the caller commits the step's outputs (a copy of WORK for every step made a
# program's time grow as the square of its steps).  Code that lists the
# members uses work_view_names().
work_stage <- function(work, empty = character()) {
  out <- new.env(parent = work)
  for (nm in empty) {
    d <- get0(nm, envir = work, inherits = FALSE)
    if (!is.null(d)) {
      assign(nm, d[0, , drop = FALSE], envir = out)
    }
  }
  class(out) <- "sasonr_work_view"
  out
}

# The member names of WORK `work` or of a view of it (work_stage()).
work_view_names <- function(work) {
  if (inherits(work, "sasonr_work_view")) {
    return(union(ls(work, all.names = TRUE), ls(parent.env(work), all.names = TRUE)))
  }
  ls(work, all.names = TRUE)
}

#' @export
`[[.sasonr_work_view` <- function(x, i, ...) {
  get0(i, envir = x, inherits = TRUE)
}

#' @export
`$.sasonr_work_view` <- function(x, name) {
  get0(name, envir = x, inherits = TRUE)
}

# Member existence callback of sas_fn_exist() for WORK and SASHELP member
# names, shared by DATA step sas_rt_exist() and PROC SQL EXIST() so the rule
# has one implementation.
fn_exist_work_members <- function(work) {
  function(member, type) {
    dot <- regexpr(".", member, fixed = TRUE)
    lib <- substr(member, 1L, dot - 1L)
    mem <- substr(member, dot + 1L, nchar(member))
    if (identical(lib, "WORK")) {
      if (is.null(work)) {
        abort_unsupported("EXIST() outside a DATA step environment")
      }
      return(tolower(mem) %in% tolower(work_view_names(work)))
    }
    if (identical(lib, "SASHELP")) {
      if (fn_sashelp_has(mem)) {
        return(TRUE)
      }
      abort_unsupported(paste0(
        "EXIST('SASHELP.",
        toupper(mem),
        "'): the member is not in the SASHELP directory ",
        "(EXIST cannot tell whether it is a SASHELP member)"
      ))
    }
    abort_unsupported(paste0(
      "EXIST('",
      toupper(lib),
      ".",
      toupper(mem),
      "') for a library other than WORK or SASHELP (not supported)"
    ))
  }
}
