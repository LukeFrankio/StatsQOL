#' Compensate Percentages to Sum to Exactly 100
#'
#' When a set of individual rounded percentages sums to slightly more or less
#' than 100 (e.g. 99.9 % or 100.1 % due to floating-point rounding), this
#' function adjusts the **largest** value by the residual so that
#' `sum(result) == target` exactly.
#'
#' This is the standard *largest-remainder* correction used in official
#' statistical reporting.
#'
#' @param x A numeric vector of percentages (or any values that should sum
#'   to `target`).
#' @param target A single numeric value giving the desired total.
#'   Defaults to `100`.
#'
#' @return A numeric vector of the same length as `x`. Exactly one element
#'   (the one with the largest original value) may be adjusted; all others
#'   are returned unchanged. If `sum(x)` already equals `target`, `x` is
#'   returned as-is.
#'
#' @examples
#' # Rounded percentages that sum to 99.9
#' pcts <- c(33.3, 33.3, 33.3)
#' pct_compensate(pcts) # c(33.3, 33.3, 33.4)
#' sum(pct_compensate(pcts)) # 100
#'
#' # When no correction is needed
#' pct_compensate(c(50, 30, 20)) # unchanged
#'
#' @export
#' @concept descriptive-statistics
pct_compensate <- function(x, target = 100) {
  assert_numeric(x, .var.name = "x")
  # eq-mutant: if/return deletion is equivalent — which.max(numeric(0))=integer(0)
  # so x[integer(0)] += residual is a no-op; function returns numeric(0) either way
  if (length(x) == 0L) {
    return(numeric(0L))
  }
  assert_number(target, finite = TRUE, .var.name = "target")
  residual <- target - sum(x)
  # eq-mutant: if/return mutations are equivalent — adding 0 leaves x unchanged
  if (isTRUE(residual == 0)) {
    return(x)
  }
  # Adjust the largest value by the full residual
  x[which.max(x)] <- x[which.max(x)] + residual
  x
}
