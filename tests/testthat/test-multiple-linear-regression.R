# Tests for multiple_linear_regression() — 100% line coverage.

# ── PDF sink helper ───────────────────────────────────────────────────────────

.mlr_dev <- function(expr) {
  grDevices::pdf(file = tempfile(fileext = ".pdf"))
  on.exit(grDevices::dev.off(), add = TRUE)
  force(expr)
}

# ── Fixtures ──────────────────────────────────────────────────────────────────

# Base: 30-obs, two numeric predictors, DW expected near 2
set.seed(42)
n_mlr <- 30L
x1_mlr <- seq_len(n_mlr) * 0.5
x2_mlr <- rnorm(n_mlr, 5, 1.5)
y_mlr <- 2 + 1.5 * x1_mlr - 0.8 * x2_mlr + rnorm(n_mlr, sd = 0.5)
df_mlr <- data.frame(y = y_mlr, x1 = x1_mlr, x2 = x2_mlr)

# Outlier: obs 1 shifted +20 units (forces outlier + influential)
df_out <- df_mlr
df_out$y[[1L]] <- df_out$y[[1L]] + 20

# High leverage: extreme x values in last observation
df_lev <- df_mlr
df_lev$x1[[n_mlr]] <- 1000
df_lev$x2[[n_mlr]] <- 1000

# Near-perfect collinearity (VIF >> 10)
set.seed(7)
x1_mc <- seq_len(20L)
x2_mc <- x1_mc + rnorm(20L, sd = 0.05)
df_mc <- data.frame(y = 3 * x1_mc + rnorm(20L, sd = 0.5), x1 = x1_mc, x2 = x2_mc)

# Positive autocorrelation: step-function residuals → DW < 1.5
x1_pa <- seq_len(20L)
y_pa <- x1_pa + c(rep(2, 10L), rep(-2, 10L))
df_pos <- data.frame(y = y_pa, x1 = x1_pa)

# Negative autocorrelation: alternating residuals → DW > 2.5
y_na <- x1_pa + rep(c(2, -2), 10L)
df_neg <- data.frame(y = y_na, x1 = x1_pa)

# All-factor predictors (correlation matrix must be NULL)
set.seed(3)
df_fac <- data.frame(y = rnorm(20L), grp = factor(rep(c("A", "B"), 10L)))

# Mixed: one numeric + one factor predictor
df_mix <- data.frame(
  y   = df_mlr$y[seq_len(20L)],
  x1  = x1_mlr[seq_len(20L)],
  grp = factor(rep(c("A", "B"), 10L))
)

# ── Input validation ──────────────────────────────────────────────────────────

test_that("error when formula is not a formula object", {
  expect_error(
    multiple_linear_regression("y ~ x1 + x2", df_mlr),
    "`formula` must be a formula"
  )
})

test_that("error when data is not a data frame", {
  expect_error(
    multiple_linear_regression(
      y ~ x1 + x2,
      list(y = 1:10, x1 = 1:10, x2 = 1:10)
    ),
    "Assertion on 'data' failed"
  )
})

test_that("error when data has fewer than 3 rows", {
  expect_error(
    multiple_linear_regression(y ~ x1 + x2, df_mlr[1:2, ]),
    "Assertion on 'data' failed"
  )
})

test_that("error when formula variable is absent from data", {
  expect_error(
    multiple_linear_regression(y ~ x1 + z99, df_mlr),
    "Variables not found"
  )
})

test_that("error on alpha = 0", {
  expect_error(
    multiple_linear_regression(y ~ x1 + x2, df_mlr, alpha = 0),
    "Assertion on 'alpha' failed"
  )
})

test_that("error on conf_level = 1", {
  expect_error(
    multiple_linear_regression(y ~ x1 + x2, df_mlr, conf_level = 1),
    "Assertion on 'conf_level' failed"
  )
})

test_that("error on negative outlier_threshold", {
  expect_error(
    multiple_linear_regression(y ~ x1 + x2, df_mlr, outlier_threshold = -1),
    "Assertion on 'outlier_threshold' failed"
  )
})

test_that("error on vif_threshold = 0", {
  expect_error(
    multiple_linear_regression(y ~ x1 + x2, df_mlr, vif_threshold = 0),
    "Assertion on 'vif_threshold' failed"
  )
})

test_that("error on negative cook_threshold", {
  expect_error(
    multiple_linear_regression(y ~ x1 + x2, df_mlr, cook_threshold = -1),
    "Assertion on 'cook_threshold' failed"
  )
})

test_that("error on non-logical plot", {
  expect_error(
    multiple_linear_regression(y ~ x1 + x2, df_mlr, plot = "yes"),
    "Assertion on 'plot' failed"
  )
})

# ── Return structure ──────────────────────────────────────────────────────────

test_that("returns invisibly", {
  expect_invisible(multiple_linear_regression(y ~ x1 + x2, df_mlr, plot = FALSE))
})

test_that("return list has all 16 expected components", {
  res <- multiple_linear_regression(y ~ x1 + x2, df_mlr, plot = FALSE)
  expect_named(res, c(
    "model", "anova_table", "model_summary", "confint",
    "fitted_values", "residuals", "standardised_residuals",
    "shapiro_test", "outlier_indices", "cooks_distance",
    "influential_indices", "leverage", "high_leverage_indices",
    "correlation_matrix", "vif", "durbin_watson"
  ))
})

test_that("model is an lm object", {
  res <- multiple_linear_regression(y ~ x1 + x2, df_mlr, plot = FALSE)
  expect_s3_class(res$model, "lm")
})

test_that("fitted + residuals equals y", {
  res <- multiple_linear_regression(y ~ x1 + x2, df_mlr, plot = FALSE)
  expect_equal(as.numeric(res$fitted_values + res$residuals), y_mlr, tolerance = 1e-10)
})

test_that("standardised_residuals equals rstandard(model)", {
  res <- multiple_linear_regression(y ~ x1 + x2, df_mlr, plot = FALSE)
  expect_equal(res$standardised_residuals, rstandard(res$model))
})

test_that("cooks_distance has length n", {
  res <- multiple_linear_regression(y ~ x1 + x2, df_mlr, plot = FALSE)
  expect_length(res$cooks_distance, n_mlr)
})

test_that("leverage has length n", {
  res <- multiple_linear_regression(y ~ x1 + x2, df_mlr, plot = FALSE)
  expect_length(res$leverage, n_mlr)
})

# ── VIF ───────────────────────────────────────────────────────────────────────

test_that("vif is NULL for single-predictor model", {
  res <- multiple_linear_regression(y ~ x1, df_mlr, plot = FALSE)
  expect_null(res$vif)
})

test_that("vif is a named numeric vector for two predictors", {
  res <- multiple_linear_regression(y ~ x1 + x2, df_mlr, plot = FALSE)
  expect_type(res$vif, "double")
  expect_length(res$vif, 2L)
  expect_named(res$vif)
})

test_that("vif is very large for near-collinear predictors", {
  res <- multiple_linear_regression(y ~ x1 + x2, df_mc, plot = FALSE)
  expect_gt(max(res$vif), 100)
})

# ── Durbin-Watson ─────────────────────────────────────────────────────────────

test_that("durbin_watson is in (0, 4) for base data", {
  res <- multiple_linear_regression(y ~ x1 + x2, df_mlr, plot = FALSE)
  expect_gt(res$durbin_watson, 0)
  expect_lt(res$durbin_watson, 4)
})

test_that("durbin_watson < 1.5 for step-pattern data (positive autocorrelation)", {
  res <- multiple_linear_regression(y ~ x1, df_pos, plot = FALSE)
  expect_lt(res$durbin_watson, 1.5)
})

test_that("durbin_watson > 2.5 for alternating data (negative autocorrelation)", {
  res <- multiple_linear_regression(y ~ x1, df_neg, plot = FALSE)
  expect_gt(res$durbin_watson, 2.5)
})

# ── Outliers, influential, leverage ───────────────────────────────────────────

test_that("no outliers at threshold 3 in clean data", {
  res <- multiple_linear_regression(y ~ x1 + x2, df_mlr,
    outlier_threshold = 3, plot = FALSE
  )
  expect_length(res$outlier_indices, 0L)
})

test_that("outlier detected at low threshold in contaminated data", {
  res <- multiple_linear_regression(y ~ x1 + x2, df_out,
    outlier_threshold = 2, plot = FALSE
  )
  expect_gt(length(res$outlier_indices), 0L)
})

test_that("no influential points in clean data at default threshold", {
  res <- multiple_linear_regression(y ~ x1 + x2, df_mlr,
    cook_threshold = 1, plot = FALSE
  )
  expect_length(res$influential_indices, 0L)
})

test_that("influential point detected at low cook_threshold in contaminated data", {
  res <- multiple_linear_regression(y ~ x1 + x2, df_out,
    cook_threshold = 0.1, plot = FALSE
  )
  expect_gt(length(res$influential_indices), 0L)
})

test_that("no high-leverage points in clean data", {
  res <- multiple_linear_regression(y ~ x1 + x2, df_mlr, plot = FALSE)
  expect_length(res$high_leverage_indices, 0L)
})

test_that("high-leverage points detected in extreme-x data", {
  res <- multiple_linear_regression(y ~ x1 + x2, df_lev, plot = FALSE)
  expect_gt(length(res$high_leverage_indices), 0L)
})

# ── Correlation matrix ────────────────────────────────────────────────────────

test_that("correlation_matrix is a square matrix for numeric predictors", {
  res <- multiple_linear_regression(y ~ x1 + x2, df_mlr, plot = FALSE)
  expect_true(is.matrix(res$correlation_matrix))
  expect_equal(nrow(res$correlation_matrix), ncol(res$correlation_matrix))
})

test_that("correlation_matrix is NULL when all predictors are factors", {
  res <- multiple_linear_regression(y ~ grp, df_fac, plot = FALSE)
  expect_null(res$correlation_matrix)
})

# ── full_report text ──────────────────────────────────────────────────────────

test_that("full_report prints header", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_mlr,
      mode = "full_report", plot = FALSE
    ),
    "RELAT.RIO COMPLETO"
  )
})

test_that("full_report: Rejeita H0 for significant model", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_mlr,
      mode = "full_report", plot = FALSE
    ),
    "Rejeita H0"
  )
})

test_that("full_report: normality not rejected at alpha 0.05", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_mlr,
      mode = "full_report", alpha = 0.05, plot = FALSE
    ),
    "N.o rejeitada"
  )
})

test_that("full_report: normality rejected at alpha 0.99", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_mlr,
      mode = "full_report", alpha = 0.99, plot = FALSE
    ),
    ": Rejeitada"
  )
})

test_that("full_report: no-outlier message at threshold 3", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_mlr,
      mode = "full_report", outlier_threshold = 3, plot = FALSE
    ),
    "Nenhum"
  )
})

test_that("full_report: outlier Obs. printed at low threshold", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_out,
      mode = "full_report", outlier_threshold = 2, plot = FALSE
    ),
    "Obs\\."
  )
})

test_that("full_report: no influential message in clean data", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_mlr,
      mode = "full_report", cook_threshold = 1, plot = FALSE
    ),
    "Influentes.*Nenhum"
  )
})

test_that("full_report: influential Obs. printed at low cook_threshold", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_out,
      mode = "full_report", cook_threshold = 0.01, plot = FALSE
    ),
    "Influentes.*Obs\\."
  )
})

test_that("full_report: no high-leverage message in clean data", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_mlr,
      mode = "full_report", plot = FALSE
    ),
    "alavancagem.*Nenhum"
  )
})

test_that("full_report: high-leverage Obs. printed in extreme data", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_lev,
      mode = "full_report", plot = FALSE
    ),
    "alavancagem.*Obs\\."
  )
})

test_that("full_report: VIF not-applicable message for single predictor", {
  expect_output(
    multiple_linear_regression(y ~ x1, df_mlr,
      mode = "full_report", plot = FALSE
    ),
    "apenas um preditor"
  )
})

test_that("full_report: VIF values printed for two predictors", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_mlr,
      mode = "full_report", plot = FALSE
    ),
    "VIF"
  )
})

test_that("full_report: VIF *** flag when VIF > vif_threshold", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_mc,
      mode = "full_report", vif_threshold = 5, plot = FALSE
    ),
    "\\*\\*\\*"
  )
})

test_that("full_report: DW positive-autocorrelation message", {
  expect_output(
    multiple_linear_regression(y ~ x1, df_pos,
      mode = "full_report", plot = FALSE
    ),
    "positiva"
  )
})

test_that("full_report: DW no-autocorrelation message for clean data", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_mlr,
      mode = "full_report", plot = FALSE
    ),
    "Sem evid"
  )
})

test_that("full_report: DW negative-autocorrelation message", {
  expect_output(
    multiple_linear_regression(y ~ x1, df_neg,
      mode = "full_report", plot = FALSE
    ),
    "negativa"
  )
})

test_that("full_report: NULL correlation matrix handled (all-factor predictors)", {
  expect_no_error(
    multiple_linear_regression(y ~ grp, df_fac,
      mode = "full_report", plot = FALSE
    )
  )
})

test_that("full_report: mixed factor + numeric predictor handled", {
  expect_no_error(
    multiple_linear_regression(y ~ x1 + grp, df_mix,
      mode = "full_report", plot = FALSE
    )
  )
})

test_that("full_report: interaction formula handled", {
  expect_no_error(
    multiple_linear_regression(y ~ x1 + x2 + x1:x2, df_mlr,
      mode = "full_report", plot = FALSE
    )
  )
})

# ── steps text ────────────────────────────────────────────────────────────────

test_that("steps: all plot-independent PASSO headers present", {
  out <- capture.output(
    multiple_linear_regression(y ~ x1 + x2, df_mlr, mode = "steps", plot = FALSE)
  )
  for (num in c(1L, 3L, 4L, 5L, 6L, 7L, 10L, 11L, 12L, 13L, 14L, 15L)) {
    expect_true(any(grepl(paste0("PASSO ", num, ":"), out)),
      info = paste("Missing PASSO", num)
    )
  }
})

test_that("steps: VIF not-applicable for single predictor", {
  expect_output(
    multiple_linear_regression(y ~ x1, df_mlr, mode = "steps", plot = FALSE),
    "apenas um preditor"
  )
})

test_that("steps: VIF *** flag when VIF > vif_threshold", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_mc,
      mode = "steps", vif_threshold = 5, plot = FALSE
    ),
    "MULTICOLINEARIDADE"
  )
})

test_that("steps: DW positive-autocorrelation message", {
  expect_output(
    multiple_linear_regression(y ~ x1, df_pos, mode = "steps", plot = FALSE),
    "positiva"
  )
})

test_that("steps: DW negative-autocorrelation message", {
  expect_output(
    multiple_linear_regression(y ~ x1, df_neg, mode = "steps", plot = FALSE),
    "negativa"
  )
})

test_that("steps: no-outlier message at threshold 3", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_mlr,
      mode = "steps", outlier_threshold = 3, plot = FALSE
    ),
    "Nenhum outlier"
  )
})

test_that("steps: outlier table printed at low threshold", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_out,
      mode = "steps", outlier_threshold = 2, plot = FALSE
    ),
    "Poss.veis"
  )
})

test_that("steps: no-influential message in clean data", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_mlr,
      mode = "steps", cook_threshold = 1, plot = FALSE
    ),
    "Nenhuma observa.+influente"
  )
})

test_that("steps: influential points listed at low cook_threshold", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_out,
      mode = "steps", cook_threshold = 0.01, plot = FALSE
    ),
    "pontos influentes"
  )
})

test_that("steps: no high-leverage message in clean data", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_mlr, mode = "steps", plot = FALSE),
    "Nenhuma observa.+alavancagem"
  )
})

test_that("steps: high-leverage obs listed in extreme data", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_lev, mode = "steps", plot = FALSE),
    "Alta alavancagem"
  )
})

test_that("steps: normality not rejected at alpha 0.05", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_mlr,
      mode = "steps", alpha = 0.05, plot = FALSE
    ),
    "n.o rejeitada"
  )
})

test_that("steps: normality rejected at alpha 0.99", {
  expect_output(
    multiple_linear_regression(y ~ x1 + x2, df_mlr,
      mode = "steps", alpha = 0.99, plot = FALSE
    ),
    "dos res.duos rejeitada\\."
  )
})

test_that("steps: factor predictor handled without error", {
  expect_no_error(
    multiple_linear_regression(y ~ x1 + grp, df_mix, mode = "steps", plot = FALSE)
  )
})

# ── Plots ─────────────────────────────────────────────────────────────────────

test_that("full_report plot = TRUE runs without error", {
  .mlr_dev(
    expect_no_error(
      multiple_linear_regression(y ~ x1 + x2, df_mlr,
        mode = "full_report", plot = TRUE
      )
    )
  )
})

test_that("steps plot = TRUE runs without error", {
  .mlr_dev(
    expect_no_error(
      multiple_linear_regression(y ~ x1 + x2, df_mlr,
        mode = "steps", plot = TRUE
      )
    )
  )
})

test_that("steps plot = TRUE prints PASSO 2, 8, 9 headers", {
  out <- .mlr_dev(
    capture.output(
      multiple_linear_regression(y ~ x1 + x2, df_mlr,
        mode = "steps", plot = TRUE
      )
    )
  )
  expect_true(any(grepl("PASSO 2:", out)))
  expect_true(any(grepl("PASSO 8:", out)))
  expect_true(any(grepl("PASSO 9:", out)))
})

test_that("steps plot = TRUE: pairs skipped when no numeric predictors", {
  .mlr_dev(
    expect_no_error(
      multiple_linear_regression(y ~ grp, df_fac, mode = "steps", plot = TRUE)
    )
  )
})

test_that("full_report plot = TRUE: factor predictor skips resid_x plot", {
  .mlr_dev(
    expect_no_error(
      multiple_linear_regression(y ~ x1 + grp, df_mix,
        mode = "full_report", plot = TRUE
      )
    )
  )
})

test_that("steps plot = TRUE: mixed predictor runs without error", {
  .mlr_dev(
    expect_no_error(
      multiple_linear_regression(y ~ x1 + grp, df_mix,
        mode = "steps", plot = TRUE
      )
    )
  )
})
