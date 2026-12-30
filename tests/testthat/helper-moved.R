# Helpers for the function-layer tests.

lenient <- function(expr) {
  withr::with_options(
    list(sasonr.strict = FALSE),
    withCallingHandlers(
      expr,
      sasonr_strict_warning = function(w) invokeRestart("muffleWarning")
    )
  )
}

skip_if_not_perf <- function() {
  testthat::skip_if_not(
    identical(Sys.getenv("SASONR_PERF_TESTS"), "true"),
    "performance tests run only with SASONR_PERF_TESTS=true"
  )
}
