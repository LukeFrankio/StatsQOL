# statsQOL News

## statsQOL 0.1.0 (2026-08-05)

### New functions

* `amplitude()` — total numerical range (max − min), with C++ single-pass
  dispatch for `n ≥ 10,000`
* `pct_compensate()` — force a vector of rounded percentages to sum to a target
* `mean_interval()` — symmetrical Normal interval capturing a stated fraction
  of probability around the mean

### Algorithm improvements

* `cpp_sum_of_squares()` upgraded from two-pass to **Welford's online
  algorithm** — numerically superior when the mean is large relative to
  the variance (2.17 × 10⁻⁹ relative error improvement on stress tests)
* New C++ back-ends using **Neumaier compensated summation**:
  `cpp_sem`, `cpp_cv`, `cpp_gmean`, `cpp_hmean`, `cpp_amplitude`
* All compute-heavy R functions now feature **adaptive dispatch**: the R
  implementation runs for small inputs; the C++ back-end is invoked
  automatically above configurable size thresholds

### Infrastructure

* Property-based tests added (hedgehog + quickcheck) for all functions
* Fuzz tests via `fuzzr` — 47 pathological inputs per function
* DeepState C++ fuzzing harness (`inst/testfiles/`)
* Mutation testing via `mutator` — 97% score
* `lintr` / `goodpractice` / `cppcheck` / `clang-tidy` all passing clean
* ASan + UBSan sanitizer configuration in `inst/sanitizers/`
* Performance benchmarks in `inst/performance/bench_tests.R`

### Bug fixes

* `pct_compensate(c(1, NA, 2))` previously threw "missing value where
  TRUE/FALSE needed"; now correctly propagates `NA` through the adjustment
* `sem()` documentation incorrectly stated "returns 0 for single-element
  input"; corrected to "returns NA" (matching base R `sd()` behaviour)
