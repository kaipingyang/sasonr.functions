# The function-layer package: the base helpers and the function layer only;
# no top-level expression calls a function of a higher layer.

test_that("every R file is base or fn layer and no call goes upward", {
  rdir <- testthat::test_path("..", "..", "R")
  layers <- utils::read.csv(
    testthat::test_path("fixtures", "architecture_layers.csv"),
    comment.char = "#",
    stringsAsFactors = FALSE,
    colClasses = "character",
    check.names = FALSE
  )
  files <- list.files(rdir, pattern = "[.]R$")
  files <- files[!grepl("^doc_", files)]
  if (!length(files)) {
    skip("the R sources are not available in an installed package")
  }
  expect_identical(sort(setdiff(files, layers$file)), character())
  expect_identical(sort(setdiff(layers$file, files)), character())
  expect_true(all(layers$layer %in% c("base", "fn")))
  expect_true(any(layers$layer == "fn"))

  rank <- stats::setNames(match(layers$layer, c("base", "fn")), layers$file)
  defs <- character()
  exprs <- list()
  for (f in files) {
    ex <- parse(file.path(rdir, f), keep.source = FALSE)
    exprs[[f]] <- ex
    for (e in ex) {
      if (
        is.call(e) &&
          (identical(e[[1]], as.name("<-")) || identical(e[[1]], as.name("="))) &&
          is.call(e[[3]]) &&
          identical(e[[3]][[1]], as.name("function"))
      ) {
        defs[as.character(e[[2]])] <- f
      }
    }
  }
  called <- function(x) {
    if (!is.call(x)) {
      return(character())
    }
    h <- x[[1]]
    head <- if (is.name(h)) as.character(h) else character()
    rest <- unlist(
      lapply(as.list(x)[-1], function(a) if (!missing(a)) called(a) else character()),
      use.names = FALSE
    )
    unique(c(head, rest))
  }
  upward <- character()
  n_up <- 0L
  for (f in files) {
    for (e in exprs[[f]]) {
      for (nm in unique(called(e))) {
        target <- unname(defs[nm])
        if (!is.na(target) && target != f && rank[[target]] > rank[[f]]) {
          n_up <- n_up + 1L
          upward[n_up] <- paste0(f, " -> ", target, " (", nm, ")")
        }
      }
    }
  }
  expect_identical(sort(unique(upward[seq_len(n_up)])), character())
})
