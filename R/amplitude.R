#' Total Amplitude (Numerical Range Value)
#'
#' Computes the total amplitude — the difference between the maximum and
#' minimum values of a numeric vector. While [base::range()] returns
#' `c(min, max)`, this function returns the single scalar difference,
#' i.e. \eqn{\max(x) - \min(x)}.
#'
#' @param x A numeric vector.
#' @param na.rm Logical; if `TRUE`, `NA` values are removed before
#'   computation. Defaults to `FALSE`.
#'
#' @return A single non-negative numeric value. Returns `NA` for empty or
#'   all-`NA` input. Returns `0` for a constant vector.
#'
#' @examples
#' amplitude(c(3, 7, 2, 9, 5)) # 7
#' amplitude(c(1, 1, 1)) # 0  — constant vector
#' amplitude(c(1, NA, 9), na.rm = TRUE) # 8
#'
#' @seealso [base::range()], [base::diff()].
#' @export
#' @concept descriptive-statistics
amplitude <- function(x, na.rm = FALSE) {
  assert_numeric(x, .var.name = "x")
  if (na.rm) x <- x[!is.na(x)]
  n <- length(x)
  if (n == 0L) {
    return(NA_real_)
  }
  .dispatch_amplitude(x, n)
}
