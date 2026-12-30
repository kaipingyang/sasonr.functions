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
