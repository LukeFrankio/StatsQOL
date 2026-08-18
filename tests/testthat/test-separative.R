test_that("nth_tile rejects non-numeric x", {
  expect_error(nth_tile(c("a", "b"), n = 4), "Assertion on 'x' failed")
})

test_that("nth_tile rejects invalid n — exact message and each condition independently", {
  # n < 2 (only this condition fires)
  expect_error(nth_tile(1:10, n = 1L), "Assertion on 'n' failed")
  # non-integer double
  expect_error(nth_tile(1:10, n = 1.5), "Assertion on 'n' failed")
  # NA
  expect_error(nth_tile(1:10, n = NA_integer_), "Assertion on 'n' failed")
  # vector length > 1 (only length condition fires)
  expect_error(nth_tile(1:10, n = c(4L, 5L)), "Assertion on 'n' failed")
  # non-numeric n
  expect_error(nth_tile(1:10, n = "4"), "Assertion on 'n' failed")
})

test_that("nth_tile with n = 4 matches stats::quantile quartiles", {
  x <- c(7, 15, 36, 39, 40, 41)
  probs <- c(0.25, 0.50, 0.75)
  expect_equal(unname(nth_tile(x, 4)), unname(stats::quantile(x, probs)))
})

test_that("quartiles returns a length-3 vector with correct names", {
  q <- quartiles(1:100)
  expect_length(q, 3L)
  expect_named(q, c("1/4", "2/4", "3/4"))
})

test_that("quartiles matches nth_tile(x, n = 4)", {
  x <- rnorm(200)
  expect_equal(quartiles(x), nth_tile(x, 4L))
})

test_that("deciles returns a length-9 vector with correct names", {
  d <- deciles(1:100)
  expect_length(d, 9L)
  expect_named(d, paste0(1:9, "/10"))
})

test_that("deciles matches nth_tile(x, n = 10)", {
  x <- rnorm(500)
  expect_equal(deciles(x), nth_tile(x, 10L))
})

test_that("percentiles returns a length-99 vector with correct names", {
  p <- percentiles(1:1000)
  expect_length(p, 99L)
  expect_named(p, paste0(1:99, "/100"))
})

test_that("percentiles matches nth_tile(x, n = 100)", {
  x <- rnorm(1000)
  expect_equal(percentiles(x), nth_tile(x, 100L))
})

test_that("na.rm = TRUE is forwarded correctly in quartiles", {
  x_na <- c(1, 2, NA, 4, 5, 6, 7, 8)
  x_clean <- c(1, 2, 4, 5, 6, 7, 8)
  expect_equal(quartiles(x_na, na.rm = TRUE), quartiles(x_clean))
})

test_that("... type argument forwarded to stats::quantile", {
  x <- 1:10
  q1 <- nth_tile(x, 4, type = 1)
  q7 <- nth_tile(x, 4, type = 7)
  # type 1 and type 7 differ on non-symmetric distributions
  expect_false(identical(q1, q7))
})

# ---------------------------------------------------------------------------
# Property-based tests: quickcheck
# ---------------------------------------------------------------------------
if (requireNamespace("quickcheck", quietly = TRUE)) {
  library(quickcheck)

  test_that("[quickcheck] nth_tile values lie within [min(x), max(x)]", {
    quickcheck::for_all(
      x = quickcheck::numeric_(len = c(10L, 100L)),
      n = quickcheck::integer_bounded(left = 2L, right = 20L, len = 1L),
      property = function(x, n) {
        tiles <- nth_tile(x, n = n)
        expect_true(all(tiles >= min(x)))
        expect_true(all(tiles <= max(x)))
      }
    )
  })

  test_that("[quickcheck] quartile tiles are non-decreasing", {
    quickcheck::for_all(
      x = quickcheck::numeric_(len = c(10L, 200L)),
      property = function(x) {
        expect_true(all(diff(quartiles(x)) >= 0))
      }
    )
  })

  test_that("[quickcheck] decile tiles are non-decreasing", {
    quickcheck::for_all(
      x = quickcheck::numeric_(len = c(20L, 200L)),
      property = function(x) {
        expect_true(all(diff(deciles(x)) >= 0))
      }
    )
  })

  test_that("[quickcheck] nth_tile returns n-1 values for any valid n", {
    quickcheck::for_all(
      x = quickcheck::numeric_(len = c(5L, 100L)),
      n = quickcheck::integer_bounded(left = 2L, right = 50L, len = 1L),
      property = function(x, n) {
        expect_length(nth_tile(x, n = n), n - 1L)
      }
    )
  })
} else {
  # Fallback: run the same invariant properties using base R replication
  # so the CI suite is not silent on missing quickcheck.
  test_that("[fallback] nth_tile values lie within [min(x), max(x)]", {
    for (i in seq_len(50L)) {
      x <- rnorm(sample(10:100, 1))
      n <- sample(2:20, 1)
      tiles <- nth_tile(x, n = n)
      expect_true(all(tiles >= min(x) & tiles <= max(x)))
    }
  })

  test_that("[fallback] quartile tiles are non-decreasing", {
    for (i in seq_len(50L)) {
      x <- rnorm(sample(10:200, 1))
      expect_true(all(diff(quartiles(x)) >= 0))
    }
  })
}
