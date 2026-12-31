# The order of rows of equal keys after a sort that does not keep their input
# order (PROC SQL's sort for ORDER BY, GROUP BY and the inputs of its merge
# joins; PROC SORT NOEQUALS).
#
# That sort is an in-place heapsort over the rows in their input order: the
# heap is built bottom-up (sift-down from the last parent to the root), then
# the root is swapped with the last element of the heap and sifted down, until
# one element is left.  A sift-down takes the left child unless the right one
# has a strictly greater key, and swaps with the child when the child's key is
# greater than or equal to the parent's (rows of equal keys are swapped).  The
# keys alone are compared, so the order of rows of equal keys follows from the
# positions of the rows.
#
# This holds for sorts of small and of large data (the bytes of the sorted
# rows: sort_heap_exact()); in between the sort orders rows of equal keys in
# another way, not implemented (the callers fail loud there).

# PROC SQL sorts (bytes = rows x width of the sorted columns) whose order of
# rows of equal keys is the heapsort's.
sort_heap_small_max <- 100000
sort_heap_large_min <- 401600

sort_heap_exact <- function(bytes) {
  !is.na(bytes) && (bytes <= sort_heap_small_max || bytes >= sort_heap_large_min)
}

# The heapsort of the integer keys `r` (ranks: equal rows have equal ranks):
# the positions of the rows in the sorted order.
sort_heap_perm_ranks <- function(r) {
  n <- length(r)
  a <- seq_len(n)
  if (n < 2L) {
    return(a)
  }
  k <- as.integer(r)
  build <- n %/% 2L
  # one loop for both phases: first the build (roots build..1 over the whole
  # heap), then the extraction (swap the root with the last element, sift the
  # root down over the shorter heap)
  steps <- build + n - 1L
  for (s in seq_len(steps)) {
    if (s <= build) {
      i <- build - s + 1L
      end <- n
    } else {
      e <- n - (s - build) + 1L
      t <- a[1L]
      a[1L] <- a[e]
      a[e] <- t
      t <- k[1L]
      k[1L] <- k[e]
      k[e] <- t
      i <- 1L
      end <- e - 1L
    }
    repeat {
      ch <- 2L * i
      if (ch > end) {
        break
      }
      if (ch < end && k[ch + 1L] > k[ch]) {
        ch <- ch + 1L
      }
      if (k[ch] < k[i]) {
        break
      }
      t <- a[i]
      a[i] <- a[ch]
      a[ch] <- t
      t <- k[i]
      k[i] <- k[ch]
      k[ch] <- t
      i <- ch
    }
  }
  a
}
