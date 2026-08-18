# Direct tests for the Rcpp-exported C++ helper.
# These also ensure gcov coverage data is generated for src/statsQOL.cpp.

test_that("cpp_sum_of_squares matches manual calculation", {
  x <- c(2, 4, 4, 4, 5, 5, 7, 9)
  expected <- sum((x - mean(x))^2)
  expect_equal(cpp_sum_of_squares(x), expected)
})

test_that("cpp_sum_of_squares returns a scalar double, not NULL or NA", {
  result <- cpp_sum_of_squares(c(1, 2, 3))
  expect_type(result, "double")
  expect_length(result, 1L)
  expect_false(is.null(result))
  expect_false(is.na(result))
})

test_that("cpp_sum_of_squares returns 0 for empty vector", {
  expect_equal(cpp_sum_of_squares(numeric(0)), 0)
})

test_that("cpp_sum_of_squares returns 0 for a constant vector", {
  x <- rep(7.5, 20)
  expect_equal(cpp_sum_of_squares(x), 0, tolerance = 1e-10)
})

test_that("cpp_sum_of_squares returns 0 for a single element", {
  expect_equal(cpp_sum_of_squares(42), 0)
})

test_that("cpp_sum_of_squares is non-negative for any real vector", {
  expect_gte(cpp_sum_of_squares(rnorm(100)), 0)
})

test_that("cpp_sum_of_squares equals (n-1) * var(x) for non-trivial input", {
  x <- c(1, 3, 5, 7, 9)
  expect_equal(cpp_sum_of_squares(x), (length(x) - 1) * var(x))
})

# ── New C++ functions ────────────────────────────────────────────────────────

test_that("cpp_sem matches R sem for the same input", {
  set.seed(1)
  x <- rnorm(2000, mean = 100, sd = 5)
  expect_equal(cpp_sem(x), stats::sd(x) / sqrt(length(x)), tolerance = 1e-10)
})

test_that("cpp_sem returns NA for n <= 1", {
  expect_identical(cpp_sem(numeric(0)), NA_real_)
  expect_identical(cpp_sem(42), NA_real_)
})

test_that("cpp_cv matches R cv for large positive-mean input", {
  set.seed(2)
  x <- rnorm(2000, mean = 50, sd = 4)
  expect_equal(cpp_cv(x), stats::sd(x) / mean(x), tolerance = 1e-10)
})

test_that("cpp_cv returns NaN for zero-mean input", {
  expect_true(is.nan(cpp_cv(c(-1, 0, 1))))
})

test_that("cpp_gmean matches R gmean for large positive input", {
  set.seed(3)
  x <- abs(rnorm(1000, mean = 5, sd = 1)) + 0.01
  expect_equal(cpp_gmean(x), exp(mean(log(x))), tolerance = 1e-10)
})

test_that("cpp_gmean returns 0 for zero-containing input", {
  expect_equal(cpp_gmean(c(1, 0, 4)), 0)
})

test_that("cpp_gmean returns NaN for negative input", {
  expect_true(is.nan(cpp_gmean(c(1, -1, 4))))
})

test_that("cpp_hmean matches R hmean for large positive input", {
  set.seed(4)
  x <- abs(rnorm(1000, mean = 3, sd = 1)) + 0.01
  expect_equal(cpp_hmean(x), length(x) / sum(1 / x), tolerance = 1e-10)
})

test_that("cpp_amplitude matches R amplitude", {
  set.seed(5)
  x <- rnorm(500)
  expect_equal(cpp_amplitude(x), max(x) - min(x))
})

test_that("cpp_amplitude returns NA for empty vector", {
  expect_identical(cpp_amplitude(numeric(0)), NA_real_)
})

# ── Adaptive dispatch triggers ───────────────────────────────────────────────

test_that("sem adaptive dispatch (n >= 1000) agrees with R formula", {
  set.seed(6)
  x <- rnorm(2000, mean = 20, sd = 3)
  expect_equal(sem(x), stats::sd(x) / sqrt(length(x)), tolerance = 1e-10)
})

test_that("gmean adaptive dispatch (n >= 500) agrees with exp(mean(log(x)))", {
  set.seed(7)
  x <- abs(rnorm(800, mean = 5, sd = 1)) + 0.01
  expect_equal(gmean(x), exp(mean(log(x))), tolerance = 1e-10)
})

test_that("hmean adaptive dispatch (n >= 500) agrees with n/sum(1/x)", {
  set.seed(8)
  x <- abs(rnorm(800, mean = 3, sd = 1)) + 0.01
  expect_equal(hmean(x), length(x) / sum(1 / x), tolerance = 1e-10)
})

test_that("cv adaptive dispatch (n >= 1000) agrees with sd/mean", {
  set.seed(9)
  x <- rnorm(2000, mean = 15, sd = 2)
  expect_equal(cv(x), stats::sd(x) / mean(x), tolerance = 1e-10)
})

# ---------------------------------------------------------------------------
# Property-based tests: cpp_sum_of_squares — quickcheck
# ---------------------------------------------------------------------------
if (requireNamespace("quickcheck", quietly = TRUE)) {
  library(quickcheck)

  # Invariant 1: always non-negative
  test_that("[quickcheck] cpp_sum_of_squares >= 0 for any real input", {
    quickcheck::for_all(
      x = quickcheck::numeric_(len = c(1L, 100L)),
      property = function(x) {
        expect_gte(cpp_sum_of_squares(x), 0)
      }
    )
  })

  # Invariant 2: equals (n-1) * var(x) for n >= 2
  test_that("[quickcheck] cpp_sum_of_squares == (n-1)*var(x) for n >= 2", {
    quickcheck::for_all(
      x = quickcheck::numeric_bounded(-1e4, 1e4, len = c(2L, 50L)),
      property = function(x) {
        expect_equal(cpp_sum_of_squares(x), (length(x) - 1) * var(x),
          tolerance = 1e-6
        )
      }
    )
  })

  # Invariant 3: shift-invariant  SOS(x + c) == SOS(x)
  test_that("[quickcheck] cpp_sum_of_squares is shift-invariant: SOS(x+c) == SOS(x)", {
    quickcheck::for_all(
      x = quickcheck::numeric_bounded(-100, 100, len = c(2L, 50L)),
      c = quickcheck::numeric_bounded(-1e4, 1e4, len = 1L),
      property = function(x, c) {
        expect_equal(cpp_sum_of_squares(x + c), cpp_sum_of_squares(x),
          tolerance = 1e-4
        )
      }
    )
  })

  # Invariant 4: quadratic scaling  SOS(k*x) == k^2 * SOS(x)
  test_that("[quickcheck] cpp_sum_of_squares scales quadratically: SOS(k*x) == k^2 * SOS(x)", {
    quickcheck::for_all(
      x = quickcheck::numeric_bounded(0.1, 100, len = c(2L, 30L)),
      k = quickcheck::numeric_positive(len = 1L),
      property = function(x, k) {
        expect_equal(cpp_sum_of_squares(k * x), k^2 * cpp_sum_of_squares(x),
          tolerance = 1e-4
        )
      }
    )
  })
}


# ── Targeted tests to kill adaptive-dispatch mutations ───────────────────────

test_that("cv corrected=TRUE uses R correction factor, not raw cpp_cv", {
  # Kills cv mutation !corrected -> corrected (which bypasses correction factor)
  set.seed(1)
  x <- rnorm(2000, mean = 10, sd = 2)
  n <- length(x)
  uncorrected <- stats::sd(x) / mean(x)
  expect_equal(cv(x, corrected = TRUE),
    uncorrected * (1 + 1 / (4 * n)),
    tolerance = 1e-10
  )
  # Corrected must differ from uncorrected
  expect_false(isTRUE(all.equal(
    cv(x, corrected = TRUE),
    cv(x, corrected = FALSE)
  )))
})

test_that("amplitude large-input path returns double, not NULL", {
  # Kills mutation cpp_amplitude(x) -> NULL in adaptive dispatch
  set.seed(2)
  x <- rnorm(15000)
  result <- amplitude(x)
  expect_type(result, "double")
  expect_gte(result, 0)
  expect_equal(result, max(x) - min(x))
})

test_that("sem large-input path returns double, not NULL", {
  set.seed(3)
  x <- rnorm(2000, mean = 10, sd = 2)
  result <- sem(x)
  expect_type(result, "double")
  expect_gte(result, 0)
})

test_that("gmean large-input path returns double, not NULL", {
  set.seed(4)
  x <- abs(rnorm(800, mean = 5, sd = 1)) + 0.01
  result <- gmean(x)
  expect_type(result, "double")
  expect_gt(result, 0)
})

test_that("hmean large-input path returns double, not NULL", {
  set.seed(5)
  x <- abs(rnorm(800, mean = 3, sd = 1)) + 0.01
  result <- hmean(x)
  expect_type(result, "double")
  expect_gt(result, 0)
})
