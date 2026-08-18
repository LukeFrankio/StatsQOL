// [[Rcpp::interfaces(r, cpp)]]
#include <Rcpp.h>
#include <algorithm>
#include <cmath>
#include <vector>
using namespace Rcpp;

// ─────────────────────────────────────────────────────────────────────────────
// Internal helpers (not exported)
// ─────────────────────────────────────────────────────────────────────────────

// Welford (1962) online algorithm — single-pass, numerically stable.
// Avoids cancellation error when mean >> stddev.
static void welford(const NumericVector& x, double& out_mean, double& out_M2) {
  const int n = x.size();
  out_mean = 0.0; out_M2 = 0.0;
  for (int i = 0; i < n; ++i) {
    double delta = x[i] - out_mean;
    out_mean += delta / (i + 1);
    out_M2   += delta * (x[i] - out_mean);
  }
}

// Neumaier (1974) compensated summation — better than Kahan when |x_i| >> |sum|.
static double neumaier(const double* p, const int n) {
  double s = 0.0, c = 0.0;
  for (int i = 0; i < n; ++i) {
    double t = s + p[i];
    c += (std::abs(s) >= std::abs(p[i])) ? ((s-t)+p[i]) : ((p[i]-t)+s);
    s = t;
  }
  return s + c;
}

// ─────────────────────────────────────────────────────────────────────────────
// Exported functions
// ─────────────────────────────────────────────────────────────────────────────

//' Sum of Squared Deviations (Welford Algorithm)
//'
//' Computes \eqn{\sum_i(x_i-\bar{x})^2} via Welford'\''s single-pass algorithm.
//' More numerically stable than the classic two-pass approach.
//'
//' @param x A numeric vector.
//' @return A single non-negative \code{double}.
//' @examples
//' cpp_sum_of_squares(c(2, 4, 4, 4, 5, 5, 7, 9))
//' @export
// [[Rcpp::export]]
double cpp_sum_of_squares(NumericVector x) {
  if (x.size() == 0) return 0.0;
  double mean, M2; welford(x, mean, M2); return M2;
}

//' Standard Error of the Mean — Welford Single-Pass
//'
//' Numerically stable SEM. Dispatched by [sem()] for \eqn{n \geq 1000}.
//' @param x Numeric vector (no NAs; the R wrapper strips them).
//' @return \code{double}, or \code{NA} for \eqn{n \leq 1}.
//' @examples
//' cpp_sem(c(2, 4, 4, 4, 5, 5, 7, 9))
//' @seealso [sem()]
//' @export
// [[Rcpp::export]]
double cpp_sem(NumericVector x) {
  int n = x.size();
  if (n <= 1) return NA_REAL;
  double mean, M2; welford(x, mean, M2);
  return std::sqrt((M2 / (n - 1)) / n);
}

//' Coefficient of Variation — Welford Single-Pass
//'
//' Numerically stable CV. Dispatched by [cv()] for \eqn{n \geq 1000}.
//' @param x Numeric vector (no NAs).
//' @return \code{double}, \code{NaN} for zero mean, \code{NA} for \eqn{n \leq 1}.
//' @examples
//' cpp_cv(c(2, 4, 4, 4, 5, 5, 7, 9))
//' @seealso [cv()]
//' @export
// [[Rcpp::export]]
double cpp_cv(NumericVector x) {
  int n = x.size();
  if (n <= 1) return NA_REAL;
  double mean, M2; welford(x, mean, M2);
  if (mean == 0.0) return R_NaN;
  return std::sqrt(M2 / (n - 1)) / mean;
}

//' Geometric Mean — Neumaier Compensated Log-Sum
//'
//' More accurate than \code{exp(mean(log(x)))} for large n.
//' Dispatched by [gmean()] for \eqn{n \geq 500}.
//' @param x Non-negative numeric vector (no NAs).
//' @return \code{double}, \code{0} for any zero, \code{NaN} for any negative.
//' @examples
//' cpp_gmean(c(1, 2, 4, 8))
//' @seealso [gmean()]
//' @export
// [[Rcpp::export]]
double cpp_gmean(NumericVector x) {
  int n = x.size();
  if (n == 0) return NA_REAL;
  double s = 0.0, c = 0.0;
  for (int i = 0; i < n; ++i) {
    if (x[i] < 0.0) return R_NaN;
    if (x[i] == 0.0) return 0.0;
    double lx = std::log(x[i]);
    double t  = s + lx;
    c += (std::abs(s) >= std::abs(lx)) ? ((s-t)+lx) : ((lx-t)+s);
    s = t;
  }
  return std::exp((s + c) / n);
}

//' Harmonic Mean — Neumaier Compensated Reciprocal Sum
//'
//' Computes \eqn{n/\sum x_i^{-1}} with compensated summation.
//' Dispatched by [hmean()] for \eqn{n \geq 500}.
//' @param x Numeric vector (no NAs).
//' @return \code{double}, \code{NA} for empty input.
//' @examples
//' cpp_hmean(c(1, 2, 4))
//' @seealso [hmean()]
//' @export
// [[Rcpp::export]]
double cpp_hmean(NumericVector x) {
  int n = x.size();
  if (n == 0) return NA_REAL;
  std::vector<double> r(n);
  for (int i = 0; i < n; ++i) r[i] = 1.0 / x[i];
  return n / neumaier(r.data(), n);
}

//' Total Amplitude — Single-Pass Min/Max
//'
//' Computes \eqn{\max(x)-\min(x)} in one cache-friendly pass.
//' Dispatched by [amplitude()] for \eqn{n \geq 10000}.
//' @param x Numeric vector (no NAs).
//' @return Non-negative \code{double}, \code{NA} for empty input.
//' @examples
//' cpp_amplitude(c(3, 7, 2, 9, 5))
//' @seealso [amplitude()]
//' @export
// [[Rcpp::export]]
double cpp_amplitude(NumericVector x) {
  int n = x.size();
  if (n == 0) return NA_REAL;
  double mn = x[0], mx = x[0];
  for (int i = 1; i < n; ++i) {
    if (x[i] < mn) mn = x[i];
    else if (x[i] > mx) mx = x[i];
  }
  return mx - mn;
}

