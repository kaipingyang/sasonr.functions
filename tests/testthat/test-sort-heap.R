test_that("sort_heap_exact accepts the small and the large byte ranges", {
  expect_identical(sort_heap_small_max, 100000)
  expect_identical(
    vapply(c(NA_real_, 100000, 100001, 401599, 401600), sort_heap_exact, logical(1)),
    c(FALSE, TRUE, FALSE, FALSE, TRUE)
  )
})

test_that("sort_heap_perm_ranks follows the in-place heapsort", {
  expect_identical(sort_heap_perm_ranks(5L), 1L)
  expect_identical(sort_heap_perm_ranks(c(1, 2, 3)), c(1L, 2L, 3L))
  expect_identical(sort_heap_perm_ranks(c(1, 1, 1, 1)), c(3L, 1L, 2L, 4L))
  expect_identical(sort_heap_perm_ranks(c(2, 1, 2, 1)), c(2L, 4L, 1L, 3L))
  expect_identical(sort_heap_perm_ranks(c(3, 3, 1, 2, 1, 1)), c(6L, 5L, 3L, 4L, 1L, 2L))
})
