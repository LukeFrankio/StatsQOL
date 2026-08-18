# amplitude() -----------------------------------------------------------

test_that("amplitude returns the correct scalar difference", {
  expect_equal(amplitude(c(3, 7, 2, 9, 5)), 7L)
})

test_that("amplitude returns 0 for a constant vector", {
  expect_equal(amplitude(rep(4.2, 10)), 0)
})

test_that("amplitude returns NA for empty vector", {
  expect_identical(amplitude(numeric(0)), NA_real_)
})

test_that("amplitude returns NA when all values are NA_real_ and na.rm = FALSE", {
  expect_true(is.na(amplitude(c(NA_real_, NA_real_))))
})

test_that("amplitude strips NAs with na.rm = TRUE", {
  expect_equal(amplitude(c(1, NA, 9), na.rm = TRUE), 8)
})

test_that("amplitude errors on non-numeric input", {
  expect_error(amplitude(c("a", "b")), "Assertion on 'x' failed")
})

test_that("amplitude equals max(x) - min(x)", {
  x <- c(5, 1, 8, 3, 7)
  expect_equal(amplitude(x), max(x) - min(x))
})

# ---------------------------------------------------------------------------
# Property-based tests: amplitude — hedgehog
# ---------------------------------------------------------------------------
if (requireNamespace("hedgehog", quietly = TRUE)) {
  library(hedgehog)

  test_that("[hedgehog] amplitude is always non-negative", {
    gen_vec <- hedgehog::gen.c(
      hedgehog::gen.element(seq(-200, 200, by = 0.5)),
      from = 1L, to = 50L
    )
    hedgehog::forall(gen_vec, function(x) {
      expect_gte(amplitude(x), 0)
    })
  })

  test_that("[hedgehog] amplitude is shift-invariant: amplitude(x+c) == amplitude(x)", {
    gen_vec <- hedgehog::gen.c(
      hedgehog::gen.element(seq(-100, 100, by = 1)),
      from = 2L, to = 40L
    )
    gen_c <- hedgehog::gen.element(seq(-500, 500, by = 1))
    hedgehog::forall(
      list(x = gen_vec, c = gen_c),
      function(x, c) expect_equal(amplitude(x + c), amplitude(x), tolerance = 1e-10)
    )
  })

  test_that("[hedgehog] amplitude scales with |k|: amplitude(k*x) == |k| * amplitude(x)", {
    gen_vec <- hedgehog::gen.c(
      hedgehog::gen.element(seq(1, 50, by = 0.5)),
      from = 2L, to = 30L
    )
    gen_k <- hedgehog::gen.element(seq(0.1, 10, by = 0.1))
    hedgehog::forall(
      list(x = gen_vec, k = gen_k),
      function(x, k) {
        expect_equal(amplitude(k * x), abs(k) * amplitude(x), tolerance = 1e-8)
      }
    )
  })
}

# ---------------------------------------------------------------------------
# Property-based tests: amplitude — quickcheck
# ---------------------------------------------------------------------------
if (requireNamespace("quickcheck", quietly = TRUE)) {
  library(quickcheck)

  test_that("[quickcheck] amplitude >= 0 for any real vector", {
    quickcheck::for_all(
      x = quickcheck::numeric_(len = c(1L, 100L)),
      property = function(x) {
        expect_gte(amplitude(x), 0)
      }
    )
  })

  test_that("[quickcheck] amplitude equals max-min for any real vector", {
    quickcheck::for_all(
      x = quickcheck::numeric_(len = c(1L, 50L)),
      property = function(x) {
        expect_equal(amplitude(x), max(x) - min(x))
      }
    )
  })
}
