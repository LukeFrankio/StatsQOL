#' Coefficient of Variation
#'
#' Computes the coefficient of variation (CV), defined as the ratio of the
#' sample standard deviation to the arithmetic mean. The CV is a dimensionless
#' measure of relative variability and is comparable across datasets with
#' different units or scales.
#'
#' @param x A numeric vector of length >= 1.
#' @param na.rm Logical; if `TRUE`, `NA` values are stripped before
#'   computation. Defaults to `FALSE`.
#' @param corrected Logical; if `TRUE`, applies the small-sample bias-
#'   correction factor \eqn{CV \times \bigl(1 + \tfrac{1}{4n}\bigr)}, where
#'   \eqn{n} is the effective sample size after `NA` removal. Defaults to
#'   `FALSE`.
#'
#' @return A single numeric value.
#'
#'   * `NaN` when the mean of `x` is exactly zero (CV is undefined).
#'   * `NA`  for empty vectors or all-`NA` input (with `na.rm = TRUE`).
#'   * A negative value is technically possible when the mean is negative;
#'     this is not an error.
#'
#' @examples
#' cv(c(2, 4, 4, 4, 5, 5, 7, 9)) # standard CV
#' cv(c(2, 4, NA, 5), na.rm = TRUE) # strip NAs first
#' cv(c(2, 4, 4, 4, 5, 5, 7, 9), corrected = TRUE) # bias-corrected
#'
#' @seealso [sem()] for the standard error of the mean.
#' @export
#' @concept descriptive-statistics
cv <- function(x, na.rm = FALSE, corrected = FALSE) {
  assert_numeric(x, .var.name = "x")
  if (na.rm) x <- x[!is.na(x)]
  n <- length(x)
  # eq-mutant: if/return deletions are equivalent — is.na(mu) below catches n=0 via NaN
  if (n == 0L) {
    return(NA_real_)
  }
  mu <- mean(x)
  if (is.na(mu)) {
    return(NA_real_)
  }
  if (mu == 0) {
    return(NaN)
  }
  result <- .dispatch_cv(x, n, mu)
  if (corrected) result * (1 + 1 / (4 * n)) else result
}
