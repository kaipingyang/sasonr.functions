test_that("comparisons of two numbers agree with the general branch", {
  vals <- list(0, -0, 1, -1, 0.5, 1e308, -1e308, 2.5e-308, NA_real_, sas_na(".A"))
  ops <- list(
    sas_eq = `==`,
    sas_ne = `!=`,
    sas_lt = `<`,
    sas_le = `<=`,
    sas_gt = `>`,
    sas_ge = `>=`
  )
  for (nm in names(ops)) {
    f <- get(nm, asNamespace("sasonr"))
    # every pair: the one-value form, the vector form (general branch) and the
    # sign of sas_cmp(), collected and compared once per operator
    n_pairs <- length(vals)^2L
    one <- gen <- ref <- numeric(n_pairs)
    lab <- character(n_pairs)
    i <- 0L
    for (a in vals) {
      for (b in vals) {
        i <- i + 1L
        one[[i]] <- f(a, b)
        gen[[i]] <- f(c(a, a), c(b, b))[1]
        ref[[i]] <- as.numeric(ops[[nm]](sas_cmp(c(a, a), c(b, b))[1], 0L))
        lab[[i]] <- paste(format(a), format(b))
      }
    }
    expect_identical(stats::setNames(one, lab), stats::setNames(gen, lab), info = nm)
    expect_identical(stats::setNames(one, lab), stats::setNames(ref, lab), info = nm)
  }
})

test_that("sas_true() of one number agrees with the general branch", {
  for (x in list(0, -0, 1, -2.5, 1e308, NA_real_, sas_na(".B"))) {
    expect_identical(sas_true(x), sas_true(c(x, x))[1], info = format(x))
  }
  expect_error(sas_true(4.9e-324), class = "sasonr_unsupported")
})

test_that("ROUND of one number agrees with the general branch", {
  rf <- round_family
  set.seed(20261212)
  xs <- c(
    0,
    -0,
    1,
    -1,
    0.5,
    -0.5,
    2.5,
    -2.5,
    1.005,
    0.285,
    1.0049999999999999,
    0.125,
    1234.5678,
    -1234.5678,
    123456789012.5,
    1e15 + 2,
    4503599627370495.5,
    1e300,
    -1e-320,
    5e-324,
    Inf,
    -Inf,
    round(stats::runif(150, -1e6, 1e6), sample(0:8, 150, TRUE)),
    stats::runif(50, -1, 1)
  )
  units <- c(1, 0.1, 0.01, 0.001, 1e-10, 10, 100, 1e10, 0.5, 0.25, 1 / 3, 0.07, 3)
  # every pair checked, the pairs that differ collected and reported once per
  # unit (one expectation per value made this the slowest block of the file)
  for (u in units) {
    same <- vapply(
      xs,
      function(x) {
        one <- tryCatch(rf(x, u, "round", "round"), error = function(e) class(e)[1])
        gen <- tryCatch(rf(c(x, x), u, "round", "round")[1], error = function(e) class(e)[1])
        identical(one, gen, num.eq = FALSE)
      },
      NA
    )
    expect_identical(
      format(xs[!same], digits = 17),
      character(),
      info = paste("unit", u)
    )
  }
  expect_identical(sas_fn_round(2.345, 0.01), 2.35)
})

test_that("the standard numeric read of one field agrees with the general branch", {
  rd <- read_std_num_vec
  fields <- c(
    "12345",
    "  12.5 ",
    "-1e5",
    "1d3",
    "1D-2",
    ".5",
    "5.",
    "+.5e-3",
    "-0",
    "0",
    "1e-310",
    "1e400",
    "123",
    "abc",
    ".",
    "",
    "   ",
    ".A",
    "._",
    ".a",
    "1 2",
    "1e",
    "--1",
    NA
  )
  for (d in c(NA, 0L, 2L)) {
    for (s in fields) {
      one <- rd(s, d)
      gen <- rd(c(s, s), d)
      info <- paste(s, d)
      expect_true(identical(one$v, gen$v[1], num.eq = FALSE), info = info)
      expect_identical(one$ok, gen$ok[1], info = info)
    }
  }
  expect_identical(sas_fn_input("  12.5", "8."), 12.5)
  expect_identical(sas_fn_input("125", "8.2"), 1.25)
})
