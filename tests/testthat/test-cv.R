test_that("cv returns the correct value for a known dataset", {
  x <- c(2, 4, 4, 4, 5, 5, 7, 9)
  expect_equal(cv(x), sd(x) / mean(x))
})

test_that("cv returns NA for an empty vector", {
  expect_true(is.na(cv(numeric(0))))
})

test_that("cv returns NA when all values are NA and na.rm = TRUE", {
  expect_true(is.na(cv(c(NA_real_, NA_real_), na.rm = TRUE)))
})

test_that("cv propagates NA without na.rm", {
  expect_true(is.na(cv(c(1, 2, NA))))
})

test_that("cv strips NAs and computes correctly with na.rm = TRUE", {
  x_full <- c(2, 4, 5)
  expect_equal(cv(c(2, 4, NA, 5), na.rm = TRUE), cv(x_full))
})

test_that("cv returns NaN when the mean is exactly zero", {
  expect_true(is.nan(cv(c(-1, 0, 1))))
})

test_that("cv errors on non-numeric input", {
  expect_error(cv(c("a", "b")), "Assertion on 'x' failed")
})

test_that("corrected CV is strictly greater than uncorrected for n > 1", {
  x <- c(1, 2, 3, 4, 5)
  expect_gt(cv(x, corrected = TRUE), cv(x, corrected = FALSE))
})

test_that("corrected CV converges to uncorrected as n grows large", {
  x <- rnorm(1e5, mean = 10, sd = 2)
  expect_equal(cv(x, corrected = TRUE), cv(x, corrected = FALSE),
    tolerance = 1e-4
  )
})

test_that("cv is positive for all-positive input", {
  expect_gt(cv(c(1, 2, 3, 4, 5)), 0)
})

# ---------------------------------------------------------------------------
# Property-based tests: hedgehog
# ---------------------------------------------------------------------------
if (requireNamespace("hedgehog", quietly = TRUE)) {
  library(hedgehog)

  test_that("[hedgehog] cv is scale-invariant: cv(k * x) == cv(x) for k > 0", {
    # Generate strictly-positive vectors (guarantees mean > 0, so CV defined).
    gen_pos_vec <- hedgehog::gen.c(
      hedgehog::gen.element(seq(0.1, 20, by = 0.1)),
      from = 3L, to = 40L
    )
    gen_scalar <- hedgehog::gen.element(seq(0.05, 20, by = 0.05))

    hedgehog::forall(
      list(x = gen_pos_vec, k = gen_scalar),
      function(x, k) {
        expect_equal(cv(k * x), cv(x), tolerance = 1e-10)
      }
    )
  })

  test_that("[hedgehog] cv(x) == cv(x + c) is FALSE in general (shift changes CV)", {
    # Shifting a distribution changes its mean but not its SD, so CV changes.
    gen_pos_vec <- hedgehog::gen.c(
      hedgehog::gen.element(seq(1, 10, by = 1)),
      from = 5L, to = 30L
    )
    gen_shift <- hedgehog::gen.element(seq(1, 100, by = 1))

    hedgehog::forall(
      list(x = gen_pos_vec, c = gen_shift),
      function(x, c) {
        # After shifting, CV must change (SD stays equal, mean increases).
        expect_false(isTRUE(all.equal(cv(x), cv(x + c))))
      }
    )
  })
}
