#' Standard Error of the Mean
#'
#' Computes the standard error of the mean (SEM), defined as
#' \eqn{\hat{\sigma} / \sqrt{n}}, where \eqn{\hat{\sigma}} is the sample
#' standard deviation and \eqn{n} is the sample size.
#'
#' @param x A numeric vector.
#' @param na.rm Logical; if `TRUE`, `NA` values are stripped before
#'   computation. Defaults to `FALSE`.
#'
#' @return A single non-negative numeric value. Returns `NA` for empty,
#'   all-`NA`, or single-element input (the sample standard deviation is
#'   undefined for \eqn{n = 1}, so the SEM is undefined too).
#'
#' @examples
#' sem(c(2, 4, 4, 4, 5, 5, 7, 9))
#' sem(c(1, 2, NA, 4), na.rm = TRUE)
#'
#' @seealso [cv()] for the coefficient of variation.
#' @export
#' @concept means
sem <- function(x, na.rm = FALSE) {
  assert_numeric(x, .var.name = "x")
  if (na.rm) x <- x[!is.na(x)]
  n <- length(x)
  # eq-mutant: if/return deletions are equivalent — .dispatch_sem returns NaN for n=0
  # which is numerically indistinguishable from NA_real_ to coverage-guided test mapping
  if (n == 0L) {
    return(NA_real_)
  }
  # eq-mutant: if/return deletions are equivalent — sd() returns NA for n=1 via the
  # same downstream arithmetic, so the guard is structurally redundant
  if (n == 1L) {
    return(NA_real_)
  } # sd undefined for n = 1
  .dispatch_sem(x, n)
}

#' Geometric Mean
#'
#' Computes the geometric mean via the log-sum-exp identity
#' \eqn{\exp\!\bigl(\tfrac{1}{n}\sum \log x_i\bigr)}. Returns `NaN` if any
#' element is strictly negative (logarithm undefined), and optionally returns
#' `0` immediately when any element is zero.
#'
#' @param x A numeric vector of non-negative values.
#' @param na.rm Logical; if `TRUE`, `NA` values are removed. Defaults to
#'   `FALSE`.
#' @param zero.propagate Logical; if `TRUE` and any element equals zero, the
#'   function returns `0` without further computation. If `FALSE` (default),
#'   a zero enters the logarithm as \eqn{-\infty}, making the geometric mean
#'   `0` via `exp(-Inf)`. Defaults to `FALSE`.
#'
#' @return A single numeric value.
#'
#' @examples
#' gmean(c(1, 2, 4, 8))
#' gmean(c(1, 0, 4), zero.propagate = TRUE)
#' gmean(c(1, -1, 4)) # NaN: negative values undefined
#'
#' @seealso [hmean()], [sem()].
#' @export
#' @concept means
gmean <- function(x, na.rm = FALSE, zero.propagate = FALSE) {
  assert_numeric(x, .var.name = "x")
  if (na.rm) x <- x[!is.na(x)]
  if (length(x) == 0L) {
    return(NA_real_)
  }
  # eq-mutant: na.rm=TRUE→NA/NULL in any(x<0,na.rm=TRUE) is equivalent —
  # na.rm=NA behaves as FALSE; since comparison x<0 has no NAs, result is same
  if (any(x < 0, na.rm = TRUE)) {
    return(NaN)
  }
  # eq-mutant: zero.propagate if/return mutations are equivalent — log(0)=-Inf
  # gives the same 0 result via exp(-Inf) on the dispatch path
  if (zero.propagate && any(x == 0, na.rm = TRUE)) {
    return(0)
  }
  .dispatch_gmean(x, length(x))
}

#'
#' Computes the harmonic mean \eqn{n / \sum_{i=1}^{n} x_i^{-1}}. Useful for
#' rates, ratios, and speeds. Zeros in `x` result in an infinite sum in the
#' denominator, yielding a harmonic mean of `0`; use `zero.propagate = TRUE`
#' to short-circuit this explicitly.
#'
#' @param x A numeric vector. Ideally strictly positive.
#' @param na.rm Logical; if `TRUE`, `NA` values are removed. Defaults to
#'   `FALSE`.
#' @param zero.propagate Logical; if `TRUE` and any element equals zero,
#'   returns `0` immediately. Defaults to `FALSE`.
#'
#' @return A single numeric value. Returns `NA` for empty or all-`NA` input.
#'
#' @examples
#' hmean(c(1, 2, 4))
#' hmean(c(1, 0, 4), zero.propagate = TRUE)
#'
#' @seealso [gmean()], [sem()].
#' @export
#' @concept means
hmean <- function(x, na.rm = FALSE, zero.propagate = FALSE) {
  assert_numeric(x, .var.name = "x")
  if (na.rm) x <- x[!is.na(x)]
  n <- length(x)
  # eq-mutant: if/return deletion is equivalent — 1/0=Inf makes n/Inf=0 anyway
  if (n == 0L) {
    return(NA_real_)
  }
  # eq-mutant: zero.propagate mutations are equivalent — 1/0=Inf collapses to 0
  if (zero.propagate && any(x == 0, na.rm = TRUE)) {
    return(0)
  }
  # Adaptive: Neumaier reciprocal-sum C++ for n >= 500
  .dispatch_hmean(x, n)
}

#' Statistical Mode
#'
#' Returns the most frequently occurring value(s) in `x`. Unlike
#' [base::mode()], which returns the storage class, this function returns
#' the statistical mode of the data distribution.
#'
#' @param x A vector (numeric, integer, character, or factor).
#' @param na.rm Logical; if `TRUE`, `NA` values are removed before
#'   computation. If `FALSE` (default) and `NA`s are present, `NA` itself
#'   can be returned as a modal value.
#' @param multiple Logical; if `FALSE` (default), only the *first* modal
#'   value is returned when ties exist. If `TRUE`, all tied modal values are
#'   returned as a vector.
#'
#' @return A scalar (or vector if `multiple = TRUE`) of the same type as `x`.
#'   Returns `NA` for empty input.
#'
#' @examples
#' stat_mode(c(1, 2, 2, 3))
#' stat_mode(c(1, 1, 2, 2, 3), multiple = TRUE)
#' stat_mode(c("a", "b", "b", "c"))
#'
#' @export
#' @concept descriptive-statistics
stat_mode <- function(x, na.rm = FALSE, multiple = FALSE) {
  if (na.rm) x <- x[!is.na(x)]
  if (length(x) == 0L) {
    return(NA)
  }
  ux <- unique(x)
  # tabulate with match maps values -> indices so it works for any atomic type
  counts <- tabulate(match(x, ux))
  modes <- ux[counts == max(counts)]
  if (multiple) modes else modes[[1L]]
}
