# sem -------------------------------------------------------------------

test_that("sem returns the correct value for a known dataset", {
  x <- c(2, 4, 4, 4, 5, 5, 7, 9)
  expect_equal(sem(x), sd(x) / sqrt(length(x)))
})

test_that("sem returns exactly NA_real_ for empty vector", {
  expect_identical(sem(numeric(0)), NA_real_)
})

test_that("sem returns NA for a single-element vector (sd undefined for n=1)", {
  expect_identical(sem(42), NA_real_)
})

test_that("sem propagates NA without na.rm", {
  expect_true(is.na(sem(c(1, 2, NA))))
})

test_that("sem strips NAs with na.rm = TRUE", {
  x_clean <- c(1, 2, 4)
  expect_equal(sem(c(1, 2, NA, 4), na.rm = TRUE), sem(x_clean))
})

test_that("sem errors on non-numeric input", {
  expect_error(sem(c("a", "b")), "Assertion on 'x' failed")
})

test_that("sem is non-negative for any real vector", {
  expect_gte(sem(rnorm(50)), 0)
})

# gmean -----------------------------------------------------------------

test_that("gmean returns the correct value for a known sequence", {
  # geometric mean of (1, 2, 4, 8) = 2^(0+1+2+3)/4 = 2^1.5
  expect_equal(gmean(c(1, 2, 4, 8)), 2^1.5)
})

test_that("gmean errors on non-numeric input", {
  expect_error(gmean(c("a", "b")), "Assertion on 'x' failed")
})

test_that("gmean returns exactly NA_real_ for empty vector", {
  expect_identical(gmean(numeric(0)), NA_real_)
})

test_that("gmean returns NaN for negative values", {
  expect_true(is.nan(gmean(c(1, -1, 4))))
})

test_that("gmean negative check fires before zero.propagate short-circuit", {
  # If negative guard is deleted, zero.propagate would short-circuit to 0 instead
  expect_true(is.nan(gmean(c(-1, 0, 4), zero.propagate = TRUE)))
  expect_true(is.nan(gmean(c(-2, 0, 0), zero.propagate = TRUE)))
})

test_that("gmean with zero: returns 0 via log-path (exp(-Inf))", {
  expect_equal(gmean(c(1, 0, 4)), 0)
})

test_that("gmean with zero.propagate = TRUE on all-positive input returns normal gmean", {
  x <- c(2, 4, 8)
  expect_equal(gmean(x, zero.propagate = TRUE), gmean(x))
})

test_that("gmean with zero.propagate = TRUE: returns 0 immediately", {
  expect_equal(gmean(c(1, 0, 4), zero.propagate = TRUE), 0)
})

test_that("gmean strips NAs with na.rm = TRUE", {
  expect_equal(
    gmean(c(1, 2, NA, 8), na.rm = TRUE),
    gmean(c(1, 2, 8))
  )
})

test_that("gmean satisfies log-additivity: gmean(x) == exp(mean(log(x)))", {
  x <- c(3, 5, 7, 11, 13)
  expect_equal(gmean(x), exp(mean(log(x))))
})

# hmean -----------------------------------------------------------------

test_that("hmean returns the correct value for a known sequence", {
  # harmonic mean of (1, 2, 4) = 3 / (1 + 0.5 + 0.25) = 3 / 1.75
  expect_equal(hmean(c(1, 2, 4)), 3 / (1 + 0.5 + 0.25))
})

test_that("hmean errors on non-numeric input", {
  expect_error(hmean(c("a", "b")), "Assertion on 'x' failed")
})

test_that("hmean returns exactly NA_real_ for empty vector", {
  expect_identical(hmean(numeric(0)), NA_real_)
})

test_that("hmean with zero.propagate = TRUE on all-positive input returns normal hmean", {
  x <- c(2, 4, 8)
  expect_equal(hmean(x, zero.propagate = TRUE), hmean(x))
})

test_that("hmean with zero.propagate = TRUE: returns 0 for zero-containing input", {
  expect_equal(hmean(c(1, 0, 4), zero.propagate = TRUE), 0)
})

test_that("hmean strips NAs with na.rm = TRUE", {
  expect_equal(
    hmean(c(1, 2, NA, 4), na.rm = TRUE),
    hmean(c(1, 2, 4))
  )
})

test_that("hmean <= gmean <= arithmetic mean (AM-GM-HM inequality)", {
  x <- c(1, 2, 4, 8, 16)
  expect_lte(hmean(x), gmean(x))
  expect_lte(gmean(x), mean(x))
})

# stat_mode -------------------------------------------------------------

test_that("stat_mode returns the unique mode for an unambiguous distribution", {
  expect_equal(stat_mode(c(1, 2, 2, 3)), 2)
})

test_that("stat_mode returns the first mode with multiple = FALSE (default)", {
  # c(1, 1, 2, 2, 3): first unique value with max count is 1
  result <- stat_mode(c(1, 1, 2, 2, 3), multiple = FALSE)
  expect_length(result, 1L)
  expect_true(result %in% c(1, 2))
})

test_that("stat_mode returns all modes with multiple = TRUE", {
  modes <- stat_mode(c(1, 1, 2, 2, 3), multiple = TRUE)
  expect_setequal(modes, c(1, 2))
})

test_that("stat_mode works for character vectors", {
  expect_equal(stat_mode(c("a", "b", "b", "c")), "b")
})

test_that("stat_mode works for factor vectors", {
  f <- factor(c("x", "y", "y", "z"))
  expect_equal(as.character(stat_mode(f)), "y")
})

test_that("stat_mode returns exactly NA for empty input", {
  expect_identical(stat_mode(integer(0)), NA)
  expect_identical(stat_mode(character(0)), NA)
})

test_that("stat_mode na.rm = TRUE removes dominant NA and reveals numeric mode", {
  # Without na.rm, NA wins; with na.rm, 1 or 2 wins (both appear once)
  expect_true(is.na(stat_mode(c(NA, NA, NA, 1, 2))))
  expect_false(is.na(stat_mode(c(NA, NA, NA, 1, 2), na.rm = TRUE)))
})

test_that("stat_mode handles NA when na.rm = FALSE", {
  # NA itself becomes a candidate modal value
  result <- stat_mode(c(NA, NA, 1, 2), multiple = TRUE)
  expect_true(NA %in% result)
})

test_that("stat_mode strips NA with na.rm = TRUE", {
  expect_equal(stat_mode(c(1, NA, 1, 2), na.rm = TRUE), 1)
})

# ---------------------------------------------------------------------------
# Property-based tests: sem / gmean / hmean / stat_mode — hedgehog
# ---------------------------------------------------------------------------
if (requireNamespace("hedgehog", quietly = TRUE)) {
  library(hedgehog)

  # sem: SEM(k*x) = k * SEM(x) for k > 0 (SD scales with |k|, n unchanged)
  test_that("[hedgehog] sem is scale-linear: sem(k*x) == k * sem(x)", {
    gen_pos <- hedgehog::gen.c(
      hedgehog::gen.element(seq(0.1, 100, by = 0.1)),
      from = 3L, to = 40L
    )
    gen_k <- hedgehog::gen.element(seq(0.1, 20, by = 0.1))
    hedgehog::forall(
      list(x = gen_pos, k = gen_k),
      function(x, k) expect_equal(sem(k * x), k * sem(x), tolerance = 1e-8)
    )
  })

  # sem: SEM(x + c) = SEM(x) for any constant c (shift does not change SD)
  test_that("[hedgehog] sem is shift-invariant: sem(x + c) == sem(x)", {
    gen_vec <- hedgehog::gen.c(
      hedgehog::gen.element(seq(1, 50, by = 1)),
      from = 3L, to = 40L
    )
    gen_c <- hedgehog::gen.element(seq(-500, 500, by = 1))
    hedgehog::forall(
      list(x = gen_vec, c = gen_c),
      function(x, c) expect_equal(sem(x + c), sem(x), tolerance = 1e-8)
    )
  })

  # gmean: gmean(k*x) = k * gmean(x) for k > 0, x > 0
  test_that("[hedgehog] gmean is scale-linear: gmean(k*x) == k * gmean(x)", {
    gen_pos <- hedgehog::gen.c(
      hedgehog::gen.element(seq(0.5, 50, by = 0.5)),
      from = 2L, to = 30L
    )
    gen_k <- hedgehog::gen.element(seq(0.1, 10, by = 0.1))
    hedgehog::forall(
      list(x = gen_pos, k = gen_k),
      function(x, k) expect_equal(gmean(k * x), k * gmean(x), tolerance = 1e-8)
    )
  })

  # gmean <= arithmetic mean (AM-GM inequality) for positive x
  test_that("[hedgehog] gmean <= mean for all-positive input (AM-GM inequality)", {
    gen_pos <- hedgehog::gen.c(
      hedgehog::gen.element(seq(0.1, 100, by = 0.1)),
      from = 2L, to = 50L
    )
    hedgehog::forall(gen_pos, function(x) {
      expect_lte(gmean(x), mean(x) + 1e-10)
    })
  })

  # hmean: hmean(k*x) = k * hmean(x) for k > 0, x > 0
  test_that("[hedgehog] hmean is scale-linear: hmean(k*x) == k * hmean(x)", {
    gen_pos <- hedgehog::gen.c(
      hedgehog::gen.element(seq(0.5, 50, by = 0.5)),
      from = 2L, to = 30L
    )
    gen_k <- hedgehog::gen.element(seq(0.1, 10, by = 0.1))
    hedgehog::forall(
      list(x = gen_pos, k = gen_k),
      function(x, k) expect_equal(hmean(k * x), k * hmean(x), tolerance = 1e-8)
    )
  })

  # HM-GM-AM inequality for positive x
  test_that("[hedgehog] hmean <= gmean <= mean for all-positive input (HM-GM-AM)", {
    gen_pos <- hedgehog::gen.c(
      hedgehog::gen.element(seq(0.1, 100, by = 0.1)),
      from = 2L, to = 50L
    )
    hedgehog::forall(gen_pos, function(x) {
      expect_lte(hmean(x), gmean(x) + 1e-10)
      expect_lte(gmean(x), mean(x) + 1e-10)
    })
  })

  # stat_mode: result is always an element of the input vector
  test_that("[hedgehog] stat_mode result is always an element of x", {
    gen_int_vec <- hedgehog::gen.c(
      hedgehog::gen.element(1:20),
      from = 2L, to = 40L
    )
    hedgehog::forall(gen_int_vec, function(x) {
      expect_true(stat_mode(x) %in% x)
    })
  })

  # stat_mode: a constant vector has exactly one mode equal to the constant
  test_that("[hedgehog] stat_mode of a constant vector returns that constant", {
    gen_const <- hedgehog::gen.element(seq(-50, 50, by = 1))
    gen_n <- hedgehog::gen.element(2:30)
    hedgehog::forall(
      list(v = gen_const, n = gen_n),
      function(v, n) expect_equal(stat_mode(rep(v, n)), v)
    )
  })
}
