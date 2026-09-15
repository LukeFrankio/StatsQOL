# Tests for simple_linear_regression() — 100% line coverage + mutation harness.
#
# Fixture r values (x = 1:10, noise = alternating ±k):
#   r = (82.5 + 5k) / sqrt(82.5 * (82.5 + 10k + 10k^2))
#   k=2  → r ≈ 0.853  (forte)
#   k=5  → r ≈ 0.605  (moderada)
#   k=10 → r ≈ 0.424  (fraca)
#   k=30 → r ≈ 0.264  (muito fraca), p ≈ 0.46 (non-significant)

# ── fixtures ───────────────────────────────────────────────────────────────────

# Document example: r ≈ 0.922, Shapiro p ≈ 0.624, max|e*| ≈ 1.989 (obs 8)
tempo <- c(4, 6, 5.5, 5, 6.8, 6.5, 3.5, 4.5, 7, 8, 5.4, 6.5, 7.7, 7.5, 5.8)
nota <- c(5.5, 7.5, 8, 7, 8.1, 8.6, 4.7, 7.5, 9.5, 9.5, 7.8, 8, 9.1, 9.5, 8)

x_neg <- 1:10
y_neg <- 10:1 # r = -1
x_forte <- 1:10
y_forte <- x_forte + c(-2, 2, -2, 2, -2, 2, -2, 2, -2, 2) # r ≈ 0.853
x_mod <- 1:10
y_mod <- x_mod + c(-5, 5, -5, 5, -5, 5, -5, 5, -5, 5) # r ≈ 0.605
x_fraca <- 1:10
y_fraca <- x_fraca + c(-10, 10, -10, 10, -10, 10, -10, 10, -10, 10) # r ≈ 0.424
x_mf <- 1:10
y_mf <- x_mf + c(-30, 30, -30, 30, -30, 30, -30, 30, -30, 30) # r ≈ 0.264

# redirect plots to a temp file so tests work without an interactive device
.slr_dev <- function(expr) {
  grDevices::pdf(file = tempfile(fileext = ".pdf"))
  on.exit(grDevices::dev.off(), add = TRUE)
  force(expr)
}

# ── validation errors ──────────────────────────────────────────────────────────

test_that("error on non-numeric x", {
  expect_error(
    simple_linear_regression(letters[1:5], 1:5),
    "Assertion on 'x' failed"
  )
})

test_that("error when x has fewer than 3 observations", {
  expect_error(
    simple_linear_regression(c(1, 2), c(1, 2)),
    "Assertion on 'x' failed"
  )
})

test_that("error when y has fewer than 3 observations", {
  expect_error(
    simple_linear_regression(1:5, 1:2),
    "Assertion on 'y' failed"
  )
})

test_that("error when x and y have different lengths", {
  expect_error(
    simple_linear_regression(1:5, 1:4),
    "`x` and `y` must have the same length."
  )
})

test_that("error on non-string x_name", {
  expect_error(
    simple_linear_regression(tempo, nota, x_name = 1L),
    "Assertion on 'x_name' failed"
  )
})

test_that("error on non-string y_name", {
  expect_error(
    simple_linear_regression(tempo, nota, y_name = TRUE),
    "Assertion on 'y_name' failed"
  )
})

test_that("error on alpha = 0", {
  expect_error(
    simple_linear_regression(tempo, nota, alpha = 0),
    "Assertion on 'alpha' failed"
  )
})

test_that("error on alpha = 1", {
  expect_error(
    simple_linear_regression(tempo, nota, alpha = 1),
    "Assertion on 'alpha' failed"
  )
})

test_that("error on conf_level outside (0, 1)", {
  expect_error(
    simple_linear_regression(tempo, nota, conf_level = 1.5),
    "Assertion on 'conf_level' failed"
  )
})

test_that("error on negative outlier_threshold", {
  expect_error(
    simple_linear_regression(tempo, nota, outlier_threshold = -0.1),
    "Assertion on 'outlier_threshold' failed"
  )
})

test_that("error on non-logical plot", {
  expect_error(
    simple_linear_regression(tempo, nota, plot = "yes"),
    "Assertion on 'plot' failed"
  )
})

# ── return structure ───────────────────────────────────────────────────────────

test_that("returns invisibly", {
  expect_invisible(simple_linear_regression(tempo, nota, plot = FALSE))
})

test_that("return list has the 11 expected components", {
  res <- simple_linear_regression(tempo, nota, plot = FALSE)
  expect_named(res, c(
    "model", "correlation", "correlation_test", "anova_table",
    "model_summary", "confint", "fitted_values", "residuals",
    "standardised_residuals", "shapiro_test", "outlier_indices"
  ))
})

# ── return value correctness ───────────────────────────────────────────────────

test_that("correlation equals cor(x, y)", {
  res <- simple_linear_regression(tempo, nota, plot = FALSE)
  expect_equal(res$correlation, cor(tempo, nota))
})

test_that("model coefficients match lm()", {
  res <- simple_linear_regression(tempo, nota, plot = FALSE)
  expect_equal(unname(coef(res$model)), unname(coef(lm(nota ~ tempo))), tolerance = 1e-10)
})

test_that("fitted_values and residuals are numerically consistent", {
  res <- simple_linear_regression(tempo, nota, plot = FALSE)
  expect_equal(res$fitted_values, fitted(res$model))
  expect_equal(res$residuals, residuals(res$model))
  expect_equal(as.numeric(res$fitted_values + res$residuals), nota, tolerance = 1e-10)
})

test_that("standardised_residuals equals rstandard(model)", {
  res <- simple_linear_regression(tempo, nota, plot = FALSE)
  expect_equal(res$standardised_residuals, rstandard(res$model))
})

test_that("confint width grows with conf_level", {
  w90 <- diff(simple_linear_regression(tempo, nota,
    conf_level = 0.90,
    plot = FALSE
  )$confint["x", ])
  w99 <- diff(simple_linear_regression(tempo, nota,
    conf_level = 0.99,
    plot = FALSE
  )$confint["x", ])
  expect_gt(w99, w90)
})

test_that("shapiro_test is an htest with statistic W", {
  res <- simple_linear_regression(tempo, nota, plot = FALSE)
  expect_s3_class(res$shapiro_test, "htest")
  expect_true("W" %in% names(res$shapiro_test$statistic))
})

# ── outlier detection ──────────────────────────────────────────────────────────

test_that("no outliers at threshold 3 for tempo/nota", {
  res <- simple_linear_regression(tempo, nota, outlier_threshold = 3, plot = FALSE)
  expect_length(res$outlier_indices, 0L)
})

test_that("outlier_indices at threshold 1.5 are obs 7 and 8 for tempo/nota", {
  res <- simple_linear_regression(tempo, nota, outlier_threshold = 1.5, plot = FALSE)
  expect_equal(unname(res$outlier_indices), c(7L, 8L))
  expect_true(all(abs(res$standardised_residuals[c(7L, 8L)]) > 1.5))
  expect_true(all(abs(res$standardised_residuals[-c(7L, 8L)]) <= 1.5))
})

test_that("threshold 0 flags all observations as outliers", {
  res <- simple_linear_regression(tempo, nota, outlier_threshold = 0, plot = FALSE)
  expect_length(res$outlier_indices, length(tempo))
})

# ── full_report — text output ──────────────────────────────────────────────────

test_that("full_report prints header", {
  expect_output(
    simple_linear_regression(tempo, nota, mode = "full_report", plot = FALSE),
    "RELAT.RIO COMPLETO"
  )
})

test_that("full_report shows Rejeita H0 for significant tempo/nota", {
  expect_output(
    simple_linear_regression(tempo, nota, mode = "full_report", plot = FALSE),
    "Rejeita H0"
  )
})

test_that("full_report shows Nao rejeita H0 for non-significant x_mf/y_mf", {
  expect_output(
    simple_linear_regression(x_mf, y_mf, mode = "full_report", plot = FALSE),
    "N.o rejeita H0"
  )
})

test_that("full_report: normality not rejected at alpha 0.05", {
  expect_output(
    simple_linear_regression(tempo, nota,
      mode = "full_report",
      alpha = 0.05, plot = FALSE
    ),
    "N.o rejeitada"
  )
})

test_that("full_report: normality rejected when alpha 0.99 exceeds Shapiro p", {
  expect_output(
    simple_linear_regression(tempo, nota,
      mode = "full_report",
      alpha = 0.99, plot = FALSE
    ),
    ": Rejeitada"
  )
})

test_that("full_report: no-outlier message when threshold 3", {
  expect_output(
    simple_linear_regression(tempo, nota,
      mode = "full_report",
      outlier_threshold = 3, plot = FALSE
    ),
    "Nenhum"
  )
})

test_that("full_report: outlier indices printed when threshold 1.5", {
  expect_output(
    simple_linear_regression(tempo, nota,
      mode = "full_report",
      outlier_threshold = 1.5, plot = FALSE
    ),
    "Obs\\. 7"
  )
})

# ── full_report — plots ────────────────────────────────────────────────────────

test_that("full_report plot = TRUE runs without error", {
  .slr_dev(
    expect_no_error(
      simple_linear_regression(tempo, nota, mode = "full_report", plot = TRUE)
    )
  )
})

test_that("full_report plot = TRUE with outliers shows outlier row", {
  .slr_dev(
    expect_output(
      simple_linear_regression(tempo, nota,
        mode = "full_report",
        outlier_threshold = 1.5, plot = TRUE
      ),
      "Obs\\. 7"
    )
  )
})

# ── steps — text output ────────────────────────────────────────────────────────

test_that("steps mode prints PASSO 1 header", {
  expect_output(
    simple_linear_regression(tempo, nota, mode = "steps", plot = FALSE),
    "PASSO 1"
  )
})

test_that("steps mode prints all plot-independent step headers", {
  out <- capture.output(
    simple_linear_regression(tempo, nota, mode = "steps", plot = FALSE)
  )
  for (n in c(1L, 3L, 4L, 5L, 6L, 7L, 8L, 9L, 11L, 12L)) {
    expect_true(any(grepl(paste0("PASSO ", n, ":"), out)),
      info = paste("Missing PASSO", n)
    )
  }
})

test_that("steps: positive correlation shows 'positiva'", {
  expect_output(
    simple_linear_regression(tempo, nota, mode = "steps", plot = FALSE),
    "positiva"
  )
})

test_that("steps: negative correlation shows 'negativa'", {
  expect_output(
    suppressWarnings(simple_linear_regression(x_neg, y_neg, mode = "steps", plot = FALSE)),
    "negativa"
  )
})

test_that("steps: r >= 0.9 labeled 'muito forte'", {
  expect_output(
    simple_linear_regression(tempo, nota, mode = "steps", plot = FALSE),
    "Intensidade: muito forte"
  )
})

test_that("steps: 0.7 <= r < 0.9 labeled 'forte'", {
  expect_output(
    simple_linear_regression(x_forte, y_forte, mode = "steps", plot = FALSE),
    "Intensidade: forte"
  )
})

test_that("steps: 0.5 <= r < 0.7 labeled 'moderada'", {
  expect_output(
    simple_linear_regression(x_mod, y_mod, mode = "steps", plot = FALSE),
    "Intensidade: moderada"
  )
})

test_that("steps: 0.3 <= r < 0.5 labeled 'fraca'", {
  expect_output(
    simple_linear_regression(x_fraca, y_fraca, mode = "steps", plot = FALSE),
    "Intensidade: fraca"
  )
})

test_that("steps: r < 0.3 labeled 'muito fraca'", {
  expect_output(
    simple_linear_regression(x_mf, y_mf, mode = "steps", plot = FALSE),
    "muito fraca"
  )
})

test_that("steps: significant correlation rejects H0", {
  expect_output(
    simple_linear_regression(tempo, nota, mode = "steps", plot = FALSE),
    "Existe correla.+linear significativa"
  )
})

test_that("steps: non-significant correlation does not reject H0", {
  expect_output(
    simple_linear_regression(x_mf, y_mf, mode = "steps", plot = FALSE),
    "Sem evid"
  )
})

test_that("steps: significant ANOVA rejects H0", {
  expect_output(
    simple_linear_regression(tempo, nota, mode = "steps", plot = FALSE),
    "Regress.o significativa\\."
  )
})

test_that("steps: non-significant ANOVA does not reject H0", {
  expect_output(
    simple_linear_regression(x_mf, y_mf, mode = "steps", plot = FALSE),
    "n.o significativa"
  )
})

test_that("steps: normality not rejected at alpha 0.05", {
  expect_output(
    simple_linear_regression(tempo, nota,
      mode = "steps",
      alpha = 0.05, plot = FALSE
    ),
    "n.o rejeitada"
  )
})

test_that("steps: normality rejected when alpha 0.99 exceeds Shapiro p", {
  expect_output(
    simple_linear_regression(tempo, nota,
      mode = "steps",
      alpha = 0.99, plot = FALSE
    ),
    "dos res.duos rejeitada\\."
  )
})

test_that("steps: no-outlier message when threshold 3", {
  expect_output(
    simple_linear_regression(tempo, nota,
      mode = "steps",
      outlier_threshold = 3, plot = FALSE
    ),
    "Nenhum outlier"
  )
})

test_that("steps: outlier table printed when threshold 1.5", {
  expect_output(
    simple_linear_regression(tempo, nota,
      mode = "steps",
      outlier_threshold = 1.5, plot = FALSE
    ),
    "Poss.veis"
  )
})

# ── steps — plots ──────────────────────────────────────────────────────────────

test_that("steps plot = TRUE runs without error", {
  .slr_dev(
    expect_no_error(
      simple_linear_regression(tempo, nota, mode = "steps", plot = TRUE)
    )
  )
})

test_that("steps plot = TRUE with low threshold shows outlier table", {
  .slr_dev(
    expect_output(
      simple_linear_regression(tempo, nota,
        mode = "steps",
        outlier_threshold = 1.5, plot = TRUE
      ),
      "Poss.veis"
    )
  )
})

test_that("steps plot = TRUE prints PASSO 2, 5b and 10 headers", {
  out <- .slr_dev(
    capture.output(
      simple_linear_regression(tempo, nota, mode = "steps", plot = TRUE)
    )
  )
  expect_true(any(grepl("PASSO 2:", out)))
  expect_true(any(grepl("PASSO 5b:", out)))
  expect_true(any(grepl("PASSO 10:", out)))
})
