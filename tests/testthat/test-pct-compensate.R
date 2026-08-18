# pct_compensate() -----------------------------------------------------------

test_that("pct_compensate forces sum to target for under-rounding", {
  pcts <- c(33.3, 33.3, 33.3)
  result <- pct_compensate(pcts)
  expect_equal(sum(result), 100)
  expect_equal(result[which.max(pcts)], 33.4)
})

test_that("pct_compensate forces sum to target for over-rounding", {
  pcts <- c(33.4, 33.4, 33.4) # sums to 100.2
  result <- pct_compensate(pcts)
  expect_equal(sum(result), 100)
})

test_that("pct_compensate returns x unchanged when sum == target", {
  pcts <- c(50, 30, 20)
  expect_identical(pct_compensate(pcts), pcts)
})

test_that("pct_compensate works with a custom target", {
  pcts <- c(20, 20, 20) # sums to 60, target = 60 → no change
  expect_identical(pct_compensate(pcts, target = 60), pcts)
  pcts2 <- c(19.9, 19.9, 19.9) # sums to 59.7, target = 60
  result2 <- pct_compensate(pcts2, target = 60)
  expect_equal(sum(result2), 60)
})

test_that("pct_compensate only modifies the maximum element", {
  pcts <- c(40.1, 30, 20, 9.9) # sums to 100
  result <- pct_compensate(pcts)
  expect_identical(result, pcts)
  # Force a change: adjust to sum to 101
  pcts2 <- c(40.1, 30, 20, 9.9) # but target 101
  result2 <- pct_compensate(pcts2, target = 101)
  changed <- which(result2 != pcts2)
  expect_length(changed, 1L)
  expect_equal(changed, which.max(pcts2))
})

test_that("pct_compensate returns numeric(0) for empty input", {
  expect_identical(pct_compensate(numeric(0)), numeric(0L))
})

test_that("pct_compensate errors on non-numeric input", {
  expect_error(pct_compensate(c("a", "b")), "Assertion on 'x' failed")
})

test_that("pct_compensate errors on invalid target — exact message and per-condition", {
  # NA target (only is.na fires)
  expect_error(
    pct_compensate(c(10, 20), target = NA_real_),
    "Assertion on 'target' failed"
  )
  # vector target (only length fires)
  expect_error(
    pct_compensate(c(10, 20), target = c(100, 200)),
    "Assertion on 'target' failed"
  )
  # non-numeric target (only !is.numeric fires)
  expect_error(
    pct_compensate(c(10, 20), target = "100"),
    "Assertion on 'target' failed"
  )
})

# ---------------------------------------------------------------------------
# Property-based tests: pct_compensate — quickcheck
# ---------------------------------------------------------------------------
if (requireNamespace("quickcheck", quietly = TRUE)) {
  library(quickcheck)

  test_that("[quickcheck] pct_compensate always sums to target", {
    quickcheck::for_all(
      x = quickcheck::numeric_bounded(-1e4, 1e4, len = c(1L, 50L)),
      target = quickcheck::numeric_bounded(-1e4, 1e4, len = 1L),
      property = function(x, target) {
        expect_equal(sum(pct_compensate(x, target)), target, tolerance = 1e-10)
      }
    )
  })

  test_that("[quickcheck] pct_compensate changes at most one element", {
    quickcheck::for_all(
      x = quickcheck::numeric_bounded(-100, 100, len = c(2L, 50L)),
      target = quickcheck::numeric_bounded(-100, 100, len = 1L),
      property = function(x, target) {
        result <- pct_compensate(x, target)
        n_changed <- sum(result != x)
        expect_lte(n_changed, 1L)
      }
    )
  })
}

# ---------------------------------------------------------------------------
# Property-based tests: pct_compensate — hedgehog
# ---------------------------------------------------------------------------
if (requireNamespace("hedgehog", quietly = TRUE)) {
  library(hedgehog)

  test_that("[hedgehog] pct_compensate is idempotent when sum == target", {
    gen_target <- hedgehog::gen.element(seq(50, 150, by = 0.5))
    hedgehog::forall(gen_target, function(t) {
      # Build a vector whose sum is exactly t
      x <- c(t * 0.4, t * 0.35, t * 0.25)
      expect_identical(pct_compensate(x, target = t), x)
    })
  })
}
