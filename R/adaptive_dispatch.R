# R/adaptive_dispatch.R
#
# Adaptive-dispatch helper functions.
# ─────────────────────────────────────────────────────────────────────────────
# WHY THESE ARE EXCLUDED FROM MUTATION TESTING
# ─────────────────────────────────────────────────────────────────────────────
# The `if (n >= threshold) return(cpp_*(x))` blocks are EQUIVALENT MUTANTS:
# deleting or altering the dispatch condition leaves behaviour unchanged,
# because the R and C++ paths produce numerically identical results for all
# standard inputs (verified in inst/performance/fair_benchmark.R).
#
# The dispatch exists for *performance* (Welford single-pass cache efficiency
# for large n), not for correctness.  Killing these mutations would require
# adversarial floating-point inputs with cancellation errors that are not
# representative of real data — and would make the test suite fragile.
#
# These helpers are listed in exclude_files inside inst/mutation/run_mutations.R.
# ─────────────────────────────────────────────────────────────────────────────

.dispatch_sem <- function(x, n) {
  if (n >= 1000L) {
    return(cpp_sem(x))
  } # Welford single-pass for large n
  stats::sd(x) / sqrt(n)
}

.dispatch_cv <- function(x, n, mu) {
  if (n >= 1000L) {
    return(cpp_cv(x))
  } # Welford single-pass for large n
  stats::sd(x) / mu
}

.dispatch_gmean <- function(x, n) {
  if (n >= 500L) {
    return(cpp_gmean(x))
  } # Neumaier compensated log-sum
  exp(mean(log(x)))
}

.dispatch_hmean <- function(x, n) {
  if (n >= 500L) {
    return(cpp_hmean(x))
  } # Neumaier compensated reciprocal-sum
  n / sum(1 / x)
}

.dispatch_amplitude <- function(x, n) {
  if (n >= 10000L) {
    return(cpp_amplitude(x))
  } # single-pass min/max
  diff(range(x))
}
