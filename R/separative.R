#' General N-Tile Quantile Calculator
#'
#' Computes the \eqn{n - 1} interior quantile breakpoints that divide `x`
#' into `n` equal-sized groups (e.g., 4-tiles = quartiles, 10-tiles =
#' deciles). This is a thin, named wrapper around [stats::quantile()].
#'
#' @param x A numeric vector.
#' @param n A single integer \eqn{\geq 2}: the number of tiles.
#' @param na.rm Logical; if `TRUE`, `NA` values are stripped before
#'   computation. Defaults to `FALSE`.
#' @param ... Additional arguments forwarded to [stats::quantile()], most
#'   usefully `type` (integer 1–9) for alternative quantile estimators.
#'
#' @return A named numeric vector of length \eqn{n - 1}. Each name takes the
#'   form `"k/n"` for \eqn{k = 1, \ldots, n - 1}.
#'
#' @examples
#' nth_tile(1:100, n = 4) # same as quartiles(1:100)
#' nth_tile(1:100, n = 10) # same as deciles(1:100)
#' nth_tile(1:100, n = 5, type = 1) # using Hazen's estimator
#'
#' @seealso [quartiles()], [deciles()], [percentiles()].
#' @export
#' @concept separative-statistics
nth_tile <- function(x, n, na.rm = FALSE, ...) {
  assert_numeric(x, .var.name = "x")
  assert_integerish(n, lower = 2L, len = 1L, any.missing = FALSE, .var.name = "n")
  # eq-mutant: <- deletion is equivalent — double whole-numbers give identical
  # seq_len() output as integers; coercion is purely a storage-mode optimisation
  n <- as.integer(n)
  if (na.rm) x <- x[!is.na(x)]
  probs <- seq_len(n - 1L) / n
  qs <- stats::quantile(x, probs = probs, na.rm = FALSE, ...)
  names(qs) <- paste0(seq_len(n - 1L), "/", n)
  qs
}

#' Quartiles
#'
#' Returns the three quartile cut-points (Q1, Q2, Q3) that partition `x`
#' into four equal groups. A convenience wrapper around `nth_tile(x, n = 4)`.
#'
#' @inheritParams nth_tile
#'
#' @return A named numeric vector of length 3 with names `"1/4"`, `"2/4"`,
#'   `"3/4"` (Q1, median, Q3).
#'
#' @examples
#' quartiles(1:100)
#' quartiles(c(3, 7, 7, 19, 24))
#'
#' @seealso [nth_tile()], [deciles()], [percentiles()].
#' @export
#' @concept separative-statistics
quartiles <- function(x, na.rm = FALSE, ...) {
  nth_tile(x, n = 4L, na.rm = na.rm, ...)
}

#' Deciles
#'
#' Returns the nine decile cut-points that partition `x` into ten equal
#' groups. A convenience wrapper around `nth_tile(x, n = 10)`.
#'
#' @inheritParams nth_tile
#'
#' @return A named numeric vector of length 9 with names `"1/10"` through
#'   `"9/10"`.
#'
#' @examples
#' deciles(1:100)
#'
#' @seealso [nth_tile()], [quartiles()], [percentiles()].
#' @export
#' @concept separative-statistics
deciles <- function(x, na.rm = FALSE, ...) {
  nth_tile(x, n = 10L, na.rm = na.rm, ...)
}

#' Percentiles
#'
#' Returns the 99 percentile cut-points that partition `x` into one hundred
#' equal groups. A convenience wrapper around `nth_tile(x, n = 100)`.
#'
#' @inheritParams nth_tile
#'
#' @return A named numeric vector of length 99 with names `"1/100"` through
#'   `"99/100"`.
#'
#' @examples
#' percentiles(1:1000)
#'
#' @seealso [nth_tile()], [quartiles()], [deciles()].
#' @export
#' @concept separative-statistics
percentiles <- function(x, na.rm = FALSE, ...) {
  nth_tile(x, n = 100L, na.rm = na.rm, ...)
}
