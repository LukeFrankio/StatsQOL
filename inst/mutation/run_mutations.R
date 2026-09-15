# Mutation testing driver for statsQOL core functions.
#
# Requires: install.packages("mutator")   (or devtools::install_github)
# Usage: Rscript inst/mutation/run_mutations.R
#        or call source("inst/mutation/run_mutations.R") from an R session
#        with the package loaded/installed.

if (!requireNamespace("mutator", quietly = TRUE)) {
  stop(
    "Package 'mutator' is required. ",
    "Install with: install.packages('mutator')",
    call. = FALSE
  )
}

library(mutator)

pkg_root <- tryCatch(
  rprojroot::find_root(rprojroot::is_r_package),
  error = function(e) getwd()
)
if (!requireNamespace("rprojroot", quietly = TRUE)) {
  pkg_root <- getwd()
}

# Functions under mutation scrutiny
target_functions <- c(
  "cv",
  "sem",
  "gmean",
  "hmean",
  "stat_mode",
  "nth_tile",
  "simple_linear_regression",
  "multiple_linear_regression"
)

message("=== statsQOL mutation testing ===")
message("Package root: ", pkg_root)
message("Mutating: ", paste(target_functions, collapse = ", "))

results <- mutator::mutate_package(
  pkg_dir = pkg_root,
  cores = max(1L, parallel::detectCores() - 1L),
  cran = FALSE,
  isFullLog = FALSE,
  coverage_guided = TRUE,
  timeout_seconds = NULL,
  # Exclude auto-generated files — they produce equivalent/untestable mutants
  exclude_files = c(
    "RcppExports.R", "statsQOL-package.R",
    "adaptive_dispatch.R"
  ) # equivalent mutants — see R/adaptive_dispatch.R
  # Note: shared helpers (.reg_*) in simple_linear_regression.R are covered
  # indirectly through both SLR and MLR tests; no separate exclusion needed.
)

# Print a compact summary table
print(summary(results))

# Persist results for CI artefact collection
out_dir <- file.path(pkg_root, "inst", "mutation", "results")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_file <- file.path(out_dir, paste0("mutation_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".rds"))
saveRDS(results, out_file)
message("Results saved to: ", out_file)
