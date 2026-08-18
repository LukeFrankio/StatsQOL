#' Symmetrical Interval Limits Around the Mean
#'
#' Returns the lower and upper bounds of the symmetrical interval centred on
#' `mean` that contains a fraction `p` of a Normal\eqn{(\mu, \sigma^2)}
#' distribution. Formally, it computes
#' \eqn{(x_1, x_2) = \bigl(F^{-1}\!\bigl(\tfrac{1-p}{2}\bigr),\;
#' F^{-1}\!\bigl(1 - \tfrac{1-p}{2}\bigr)\bigr)} where \eqn{F^{-1}} is
#' the Normal quantile function.
#'
#' @param p A single numeric value in \eqn{(0, 1)}: the central probability
#'   to be captured by the interval (e.g. `0.90` for the central 90 %).
#' @param mean A single numeric value: the distribution mean \eqn{\mu}.
#'   Defaults to `0`.
#' @param sd A single positive numeric value: the distribution standard
#'   deviation \eqn{\sigma}. Defaults to `1`.
#'
#' @return A named numeric vector of length 2 with names `"lower"` and
#'   `"upper"`. By construction, `upper - lower > 0` and
#'   \eqn{(lower + upper)/2 = \mu}.
#'
#' @examples
#' mean_interval(0.90) # standard Normal, central 90 %
#' mean_interval(0.95, mean = 100, sd = 15) # IQ central 95 %
#'
#' @seealso [stats::qnorm()].
#' @export
#' @concept descriptive-statistics
mean_interval <- function(p, mean = 0, sd = 1) {
  assert_number(p, finite = TRUE, .var.name = "p")
  if (p <= 0 || p >= 1) stop("`p` must be strictly between 0 and 1.")
  assert_number(mean, finite = TRUE, .var.name = "mean")
  assert_number(sd, lower = .Machine$double.eps, finite = TRUE, .var.name = "sd")
  alpha <- (1 - p) / 2
  qs <- stats::qnorm(c(alpha, 1 - alpha), mean = mean, sd = sd)
  names(qs) <- c("lower", "upper")
  qs
}
