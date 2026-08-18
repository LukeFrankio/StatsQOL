# Fair comparison: R formula vs C++ back-end on the SAME large input.
# Run: Rscript inst/performance/fair_benchmark.R
if (!requireNamespace("bench", quietly = TRUE)) stop("install bench")
library(bench)
library(statsQOL)
set.seed(42)

N <- 10000
x <- rnorm(N, mean = 10, sd = 2)
x_pos <- abs(rnorm(N, mean = 5, sd = 1)) + 0.01
x_ampl <- rnorm(N)

cat("=== R formula vs C++ (n =", N, ", same input) ===\n\n")

cat("sem: sd(x)/sqrt(n)  vs  cpp_sem(x)\n")
print(bench::mark(
  R = stats::sd(x) / sqrt(N),
  Cpp = cpp_sem(x),
  check = TRUE
))

cat("\ncv: sd(x)/mean(x)  vs  cpp_cv(x)\n")
print(bench::mark(
  R = stats::sd(x) / mean(x),
  Cpp = cpp_cv(x),
  check = TRUE
))

cat("\ngmean: exp(mean(log(x)))  vs  cpp_gmean(x)\n")
print(bench::mark(
  R = exp(mean(log(x_pos))),
  Cpp = cpp_gmean(x_pos),
  check = TRUE
))

cat("\nhmean: n/sum(1/x)  vs  cpp_hmean(x)\n")
print(bench::mark(
  R = N / sum(1 / x_pos),
  Cpp = cpp_hmean(x_pos),
  check = TRUE
))

cat("\namplitude: diff(range(x))  vs  cpp_amplitude(x)\n")
print(bench::mark(
  R = diff(range(x_ampl)),
  Cpp = cpp_amplitude(x_ampl),
  check = TRUE
))

cat("\ncpp_sum_of_squares: Welford vs two-pass reference\n")
two_pass <- function(v) {
  m <- mean(v)
  sum((v - m)^2)
}
print(bench::mark(
  two_pass = two_pass(x),
  welford  = cpp_sum_of_squares(x),
  check    = FALSE # small floating-point difference expected
))
cat(sprintf(
  "  Precision gain (Welford vs R):  %.2e relative error\n",
  abs(cpp_sum_of_squares(x) - two_pass(x)) / abs(two_pass(x))
))
