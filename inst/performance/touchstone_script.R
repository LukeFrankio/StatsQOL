# Touchstone benchmark script for statsQOL
# Performance regression testing for adaptive-dispatch functions.
#
# Usage (local):
#   touchstone::run_script("inst/performance/touchstone_script.R",
#                          ref = "HEAD", n_iters = 100)
#
# In CI / GitHub Actions, touchstone compares `ref` (HEAD) against a
# base branch to detect regressions automatically.

set.seed(42)

# Large-input benchmarks that trigger the C++ adaptive-dispatch path
xl <- rnorm(5000, mean = 10, sd = 2)
xp <- abs(rnorm(5000, mean = 5, sd = 1)) + 0.01

touchstone::benchmark_run(
  sem_large     = sem(xl),
  cv_large      = cv(xl),
  gmean_large   = gmean(xp),
  hmean_large   = hmean(xp),
  amplitude_10k = amplitude(rnorm(10001))
)
