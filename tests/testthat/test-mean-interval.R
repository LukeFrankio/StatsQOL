# mean_interval() -----------------------------------------------------------

test_that("mean_interval returns a named length-2 vector", {
  r <- mean_interval(0.90)
  expect_length(r, 2L)
  expect_named(r, c("lower", "upper"))
})

test_that("mean_interval matches qnorm directly for standard Normal", {
  p <- 0.95
  r <- mean_interval(p)
  expect_equal(r[["lower"]], stats::qnorm(0.025))
  expect_equal(r[["upper"]], stats::qnorm(0.975))
})

test_that("mean_interval is symmetric about the mean", {
  r <- mean_interval(0.80, mean = 50, sd = 10)
  expect_equal((r[["lower"]] + r[["upper"]]) / 2, 50)
})

test_that("mean_interval lower < upper always", {
  expect_lt(mean_interval(0.50)[["lower"]], mean_interval(0.50)[["upper"]])
  expect_lt(mean_interval(0.99)[["lower"]], mean_interval(0.99)[["upper"]])
})

test_that("mean_interval captures the stated probability", {
  p <- 0.90
  r <- mean_interval(p, mean = 5, sd = 2)
  captured <- stats::pnorm(r[["upper"]], 5, 2) - stats::pnorm(r[["lower"]], 5, 2)
  expect_equal(captured, p, tolerance = 1e-10)
})

test_that("mean_interval errors for p outside (0, 1)", {
  expect_error(mean_interval(0), "`p` must be strictly between 0 and 1.")
  expect_error(mean_interval(1), "`p` must be strictly between 0 and 1.")
  expect_error(mean_interval(-0.1), "`p` must be strictly between 0 and 1.")
  expect_error(mean_interval(1.1), "`p` must be strictly between 0 and 1.")
})

test_that("mean_interval p validation catches each condition independently (with exact message)", {
  # non-numeric p (only !is.numeric fires)
  expect_error(mean_interval("a"), "Assertion on 'p' failed")
  # vector p (only length != 1 fires)
  expect_error(mean_interval(c(0.4, 0.6)), "Assertion on 'p' failed")
  # NA p (only is.na fires)
  expect_error(mean_interval(NA_real_), "Assertion on 'p' failed")
})

test_that("mean_interval mean/sd validation has exact messages", {
  expect_error(mean_interval(0.9, mean = "x"), "Assertion on 'mean' failed")
  expect_error(mean_interval(0.9, mean = NA_real_), "Assertion on 'mean' failed")
  expect_error(mean_interval(0.9, sd = 0), "Assertion on 'sd' failed")
  expect_error(mean_interval(0.9, sd = "x"), "Assertion on 'sd' failed")
  expect_error(mean_interval(0.9, sd = NA_real_), "Assertion on 'sd' failed")
})

test_that("mean_interval errors for non-positive sd", {
  expect_error(mean_interval(0.95, sd = 0))
  expect_error(mean_interval(0.95, sd = -1))
})

test_that("mean_interval errors for NA inputs", {
  expect_error(mean_interval(NA_real_))
  expect_error(mean_interval(0.9, mean = NA))
  expect_error(mean_interval(0.9, sd = NA))
})

# ---------------------------------------------------------------------------
# Property-based tests: mean_interval — quickcheck
# (using numeric_bounded on all parameters so the shrinker stays in-bounds)
# ---------------------------------------------------------------------------
if (requireNamespace("quickcheck", quietly = TRUE)) {
  library(quickcheck)

  test_that("[quickcheck] mean_interval: lower < upper for any valid p", {
    quickcheck::for_all(
      p = quickcheck::numeric_bounded(0.01, 0.99, len = 1L),
      property = function(p) {
        if (p <= 0 || p >= 1) {
          return(expect_true(TRUE))
        } # guard against shrinker
        r <- mean_interval(p)
        expect_lt(r[["lower"]], r[["upper"]])
      }
    )
  })

  test_that("[quickcheck] mean_interval captures exactly p probability", {
    quickcheck::for_all(
      p = quickcheck::numeric_bounded(0.05, 0.95, len = 1L),
      mu = quickcheck::numeric_bounded(-50, 50, len = 1L),
      sg = quickcheck::numeric_bounded(0.1, 50, len = 1L),
      property = function(p, mu, sg) {
        if (p <= 0 || p >= 1 || sg <= 0) {
          return(expect_true(TRUE))
        }
        r <- mean_interval(p, mean = mu, sd = sg)
        captured <- stats::pnorm(r[["upper"]], mu, sg) -
          stats::pnorm(r[["lower"]], mu, sg)
        expect_equal(captured, p, tolerance = 1e-10)
      }
    )
  })

  test_that("[quickcheck] mean_interval is symmetric about the mean", {
    quickcheck::for_all(
      p = quickcheck::numeric_bounded(0.05, 0.95, len = 1L),
      mu = quickcheck::numeric_bounded(-100, 100, len = 1L),
      sg = quickcheck::numeric_bounded(0.1, 50, len = 1L),
      property = function(p, mu, sg) {
        if (p <= 0 || p >= 1 || sg <= 0) {
          return(expect_true(TRUE))
        }
        r <- mean_interval(p, mean = mu, sd = sg)
        expect_equal((r[["lower"]] + r[["upper"]]) / 2, mu, tolerance = 1e-8)
      }
    )
  })
}

# ---------------------------------------------------------------------------
# Property-based tests: mean_interval — hedgehog
# ---------------------------------------------------------------------------
if (requireNamespace("hedgehog", quietly = TRUE)) {
  library(hedgehog)

  test_that("[hedgehog] wider p gives wider interval (monotone in p)", {
    gen_p1 <- hedgehog::gen.element(seq(0.05, 0.49, by = 0.01))
    gen_p2 <- hedgehog::gen.element(seq(0.51, 0.99, by = 0.01))
    hedgehog::forall(
      list(p1 = gen_p1, p2 = gen_p2),
      function(p1, p2) {
        w1 <- diff(mean_interval(p1))
        w2 <- diff(mean_interval(p2))
        expect_lt(w1, w2)
      }
    )
  })
}
