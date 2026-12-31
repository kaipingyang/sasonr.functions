test_that("the PROC statistic registry carries statuses and precision", {
  reg <- sas_proc_stat_registry()
  expect_true(all(c("proc", "statistic", "condition", "status") %in% names(reg)))
  expect_identical(proc_stat_status("MEANS", "N"), "supported")
  expect_identical(proc_stat_status("SUMMARY", "N"), "supported")
  expect_identical(proc_stat_status("MEANS", "SKEWNESS"), "approximate")
  expect_true(is.na(proc_stat_status("MEANS", "NOT_A_STAT")))
  expect_identical(proc_stat_precision("MEANS", "N"), "E0")
})

test_that("proc_stat_check gates an approximate statistic", {
  withr::local_options(sasonr.strict = TRUE)
  e <- tryCatch(proc_stat_check("MEANS", "SKEWNESS", 7L), error = identity)
  expect_s3_class(e, "sasonr_strict_error")
  expect_s3_class(e, "sasonr_unsupported")
  expect_match(conditionMessage(e), "PROC MEANS statistic SKEWNESS")
  expect_identical(e$sas_line, 7L)
  expect_no_error(proc_stat_check("MEANS", "N"))

  withr::local_options(sasonr.strict = FALSE)
  expect_no_error(suppressWarnings(proc_stat_check("MEANS", "SKEWNESS")))
})
