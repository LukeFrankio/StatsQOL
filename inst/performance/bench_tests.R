# Performance benchmarks for statsQOL
# Run: Rscript inst/performance/bench_tests.R
# Requires: bench package (install.packages("bench"))

if (!requireNamespace("bench", quietly = TRUE)) {
  stop("'bench' is required: install.packages('bench')", call. = FALSE)
}
library(bench)
library(statsQOL)

cat("=== statsQOL Adaptive Dispatch Benchmarks ===\n\n")

# ── Inputs ───────────────────────────────────────────────────────────────────
set.seed(42)
xs <- rnorm(500, mean = 10, sd = 2) # below dispatch threshold
xm <- rnorm(1000, mean = 10, sd = 2) # at threshold
xl <- rnorm(5000, mean = 10, sd = 2) # above threshold
xpos <- abs(rnorm(1000, mean = 5, sd = 1)) + 0.01 # positive, for gmean/hmean

# ── sem ──────────────────────────────────────────────────────────────────────
cat("sem() — R path vs C++ Welford path\n")
print(bench::mark(
  `sem R (n=500)` = sem(xs),
  `sem C++ (n=1000)` = sem(xm),
  `sem C++ (n=5000)` = sem(xl),
  check = FALSE
))

# ── cv ───────────────────────────────────────────────────────────────────────
cat("\ncv() — R path vs C++ Welford path\n")
print(bench::mark(
  `cv R (n=500)` = cv(xs),
  `cv C++ (n=1000)` = cv(xm),
  `cv C++ (n=5000)` = cv(xl),
  check = FALSE
))

# ── gmean ────────────────────────────────────────────────────────────────────
cat("\ngmean() — R log-sum vs C++ Neumaier log-sum\n")
xp_s <- abs(rnorm(200, mean = 5, sd = 1)) + 0.01
xp_l <- abs(rnorm(5000, mean = 5, sd = 1)) + 0.01
print(bench::mark(
  `gmean R (n=200)` = gmean(xp_s),
  `gmean C++ (n=5000)` = gmean(xp_l),
  check = FALSE # different input sizes
))

# ── hmean ────────────────────────────────────────────────────────────────────
cat("\nhmean() — R reciprocal vs C++ Neumaier reciprocal\n")
print(bench::mark(
  `hmean R (n=200)` = hmean(xp_s),
  `hmean C++ (n=5000)` = hmean(xp_l),
  check = FALSE
))

# ── amplitude ────────────────────────────────────────────────────────────────
cat("\namplitude() — R diff(range()) vs C++ single-pass\n")
xa_s <- rnorm(5000)
xa_l <- rnorm(50000)
print(bench::mark(
  `amplitude R (n=5000)` = amplitude(xa_s),
  `amplitude C++ (n=50000)` = amplitude(xa_l),
  check = FALSE
))

# ── cpp_sum_of_squares: two-pass vs Welford ───────────────────────────────────
cat("\ncpp_sum_of_squares numerical precision test\n")
# Cancellation stress test: values close to a large constant
stress <- 1e8 + rnorm(10000)
r_ref <- sum((stress - mean(stress))^2)
cat(sprintf("R two-pass reference:  %.10f\n", r_ref))
cat(sprintf("C++ Welford:           %.10f\n", cpp_sum_of_squares(stress)))
cat(sprintf("Relative error: %.2e\n\n", abs(cpp_sum_of_squares(stress) - r_ref) / r_ref))

cat("=== Benchmarks complete ===\n")
