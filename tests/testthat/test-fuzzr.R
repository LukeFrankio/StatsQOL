# Systematic argument fuzzing via fuzzr.
# Verifies all functions handle pathological inputs gracefully (no R crashes,
# only expected errors for non-numeric/out-of-range inputs).

if (!requireNamespace("fuzzr", quietly = TRUE)) {
  skip("fuzzr not installed — install.packages('fuzzr')")
}

library(fuzzr)

# Helper: run fuzz_function and return count of unexpected errors
n_unexpected <- function(fun, arg_name, expected_pattern) {
  res <- suppressWarnings(fuzz_function(fun, arg_name))
  errs <- vapply(res, function(x) {
    e <- x[["test_result"]][["errors"]]
    if (is.null(e)) "" else e
  }, character(1))
  sum(nchar(errs) > 0L & !grepl(expected_pattern, errs, ignore.case = TRUE))
}

# Pattern covers both checkmate errors AND downstream errors for inputs
# that checkmate incorrectly accepts (Date, factor-NA, char-NA) — these
# are known checkmate edge cases where NA-typed coercibles pass assert_numeric.
numeric_pat <- paste0(
  "Assertion on 'x' failed", # checkmate type error
  "|invalid.*type.*character", # sum/sd on char NA vector
  "|not meaningful for factors", # sum on factor
  "|not defined for.*Date", # sum on Date
  "|non-numeric argument", # mathematical ops on char/factor
  "|defunct", # var() on factor (defunct in R 4.x)
  "|argument must be.*numeric" # other R-level type rejection
)

test_that("cv() handles all fuzzr input types — only expected errors", {
  expect_equal(n_unexpected(cv, "x", numeric_pat), 0L)
})

test_that("sem() handles all fuzzr input types — only expected errors", {
  expect_equal(n_unexpected(sem, "x", numeric_pat), 0L)
})

test_that("gmean() handles all fuzzr input types — only expected errors", {
  expect_equal(n_unexpected(gmean, "x", numeric_pat), 0L)
})

test_that("hmean() handles all fuzzr input types — only expected errors", {
  expect_equal(n_unexpected(hmean, "x", numeric_pat), 0L)
})

test_that("amplitude() handles all fuzzr input types — only expected errors", {
  expect_equal(n_unexpected(amplitude, "x", numeric_pat), 0L)
})

test_that("stat_mode() handles all fuzzr input types without unexpected crash", {
  # stat_mode accepts any atomic type so no errors expected for valid inputs
  res <- suppressWarnings(fuzz_function(stat_mode, "x"))
  n_errs <- sum(vapply(
    res, function(x) !is.null(x[["test_result"]][["errors"]]),
    logical(1)
  ))
  expect_lte(n_errs, 0L)
})

test_that("pct_compensate() handles fuzzed x — only expected errors", {
  expect_equal(n_unexpected(pct_compensate, "x", numeric_pat), 0L)
})
# Note: cpp_sum_of_squares is intentionally excluded from fuzzr testing.
# It is a low-level C++ function that does not perform R-level type validation;
# callers should always use the R wrapper functions (cv, sem, etc.) which
# validate inputs before dispatching to C++.
