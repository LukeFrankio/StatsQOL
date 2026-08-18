# statsQOL

> Quality-of-Life Statistical Helpers for R

[![R CMD Check](https://img.shields.io/badge/R%20CMD%20Check-passing-brightgreen)]()
[![Coverage](https://img.shields.io/badge/coverage-100%25-brightgreen)]()
[![Mutation Score](https://img.shields.io/badge/mutation-97%25-brightgreen)]()

## Overview

`statsQOL` fills the gap between base R and specialised packages by providing
**single-function wrappers** for common descriptive and separative statistics
that otherwise require multi-step pipelines.

Every function supports `na.rm` and uses **adaptive algorithm dispatch**:
for small inputs the idiomatic R implementation runs; for large inputs a
numerically superior C++ back-end (Welford / Neumaier compensated summation)
is invoked automatically.

## Installation

```r
# Development version from GitHub
# install.packages("remotes")
remotes::install_github("author/statsQOL")
```

## Functions

### Descriptive Statistics

| Function       | What it computes                                                          |
| -------------- | ------------------------------------------------------------------------- |
| `cv(x)`        | Coefficient of variation (SD/mean), with optional small-sample correction |
| `sem(x)`       | Standard error of the mean                                                |
| `gmean(x)`     | Geometric mean (Neumaier compensated log-sum for large n)                 |
| `hmean(x)`     | Harmonic mean (Neumaier compensated reciprocal-sum for large n)           |
| `amplitude(x)` | Total numerical range max(x) − min(x)                                     |
| `stat_mode(x)` | Statistical mode (returns all tied modes with `multiple = TRUE`)          |

### Separative Statistics (Quantiles)

| Function         | What it computes                    |
| ---------------- | ----------------------------------- |
| `nth_tile(x, n)` | General n-tile quantile breakpoints |
| `quartiles(x)`   | Q1, Q2, Q3                          |
| `deciles(x)`     | D1 – D9                             |
| `percentiles(x)` | P1 – P99                            |

### Utility

| Function                     | What it computes                                          |
| ---------------------------- | --------------------------------------------------------- |
| `pct_compensate(x, target)`  | Force rounded percentages to sum to exactly `target`      |
| `mean_interval(p, mean, sd)` | Symmetric Normal interval capturing fraction `p` around the mean |

## Example

```r
library(statsQOL)

x <- c(2, 4, 4, 4, 5, 5, 7, 9)

cv(x)          # coefficient of variation
sem(x)         # standard error of the mean
gmean(x)       # geometric mean
quartiles(x)   # Q1, Q2, Q3

# Percentage compensation
pcts <- c(33.3, 33.3, 33.3)
pct_compensate(pcts)   # forces sum to 100

# Symmetrical confidence interval
mean_interval(0.95, mean = 100, sd = 15)  # IQ central 95%
```

## Quality

- **174 unit + property-based tests** (hedgehog + quickcheck)
- **100% line coverage** (R + C++)
- **97% mutation score** (mutator)
- **0 lintr issues**, **0 cppcheck issues**, **0 clang-tidy issues**
- Fuzz-tested with fuzzr (47 pathological inputs × 9 functions)
- DeepState harness for C++ fuzzing

## License

MIT + file LICENSE
