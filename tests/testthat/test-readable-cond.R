rc_edge_num <- function() {
  tiny <- 2.2250738585072014e-308 / 4
  c(
    NA,
    sas_na(".A"),
    sas_na(".Z"),
    sas_na("._"),
    NaN,
    0,
    -0,
    Inf,
    -Inf,
    2.2250738585072014e-308,
    -2.2250738585072014e-308,
    tiny,
    -tiny,
    1,
    -1,
    65,
    1e300,
    -1e300
  )
}

rc_rand_num <- function(n) {
  set.seed(20261216)
  x <- c(rc_edge_num(), stats::rnorm(n), round(stats::runif(n, -100, 100)))
  sample(x)
}

rc_rowwise <- function(conds, vals, default) {
  n <- length(conds[[1]])
  out <- rep(NA_real_, n)
  for (i in seq_len(n)) {
    hit <- FALSE
    for (k in seq_along(conds)) {
      if (sas_true(conds[[k]][i])) {
        out[i] <- vals[[k]][i]
        hit <- TRUE
        break
      }
    }
    if (!hit) out[i] <- default[i]
  }
  out
}

test_that("sas_if_else() equals the row-by-row IF / ELSE IF chain on random inputs", {
  set.seed(20261216)
  n <- 300
  x <- rc_rand_num(n)[seq_len(n)]
  x <- x[!(abs(x) < 2.2250738585072014e-308 & x != 0) | is.na(x)]
  n <- length(x)
  y <- sample(c(rc_edge_num()[1:9], stats::rnorm(n)))[seq_len(n)]
  y[abs(y) < 2.2250738585072014e-308 & y != 0] <- 0
  d <- tibble::tibble(x = x, y = y, g = sample(c(1, 2, 3, NA), n, TRUE))
  for (k in 1:20) {
    a <- stats::runif(1, -2, 2)
    b <- stats::runif(1, -2, 2)
    out <- dplyr::mutate(
      d,
      z = sas_if_else(
        sas_gt(x, a) ~ g,
        sas_and(sas_le(y, b), sas_ne(x, 0)) ~ x,
        sas_fn_missing(y) ~ -1,
        .else = y
      ),
      w = sas_if_else(sas_lt(x, a) ~ 0, .else = g),
      # without ELSE: the variable itself keeps its value
      g2 = g,
      g2 = sas_if_else(sas_lt(x, a) ~ 0, .else = g2)
    )
    ref <- rc_rowwise(
      list(sas_gt(x, a), sas_and(sas_le(y, b), sas_ne(x, 0)), sas_fn_missing(y)),
      list(d$g, d$x, rep(-1, n)),
      d$y
    )
    expect_identical(out$z, ref)
    expect_identical(out$w, rc_rowwise(list(sas_lt(x, a)), list(rep(0, n)), d$g))
    expect_identical(out$g2, out$w)
    # special missing values keep their kind
    expect_identical(sas_miss_code(out$z), sas_miss_code(ref))
  }
})
