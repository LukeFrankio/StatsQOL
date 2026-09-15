# Unexported helpers for simple_linear_regression() -------------------------

.slr_step <- function(title) {
  cat("\n", strrep("=", 62L), "\n ", title, "\n",
    strrep("=", 62L), "\n\n",
    sep = ""
  )
}

.slr_decision <- function(p_val, alpha) {
  direction <- if (p_val < alpha) "<" else "\u2265" # eq-mutant: < vs <= indistinguishable when p never equals alpha exactly
  paste0(
    "p = ", format(p_val, digits = 4L, scientific = TRUE),
    " ", direction, " \u03b1 = ", alpha,
    " \u2192 ", if (p_val < alpha) "Rejeita H0" else "N\u00e3o rejeita H0"
  )
}

# ── Shared diagnostic helpers (used by SLR and MLR) ─────────────────────────

.reg_plot_resid_fitted <- function(fitted_vals, resids) {
  plot(fitted_vals, resids,
    xlab = "Valores Ajustados", ylab = "Res\u00edduos",
    main = "Res\u00edduos vs Ajustados", pch = 16L
  )
  abline(h = 0, col = "blue", lty = 2L)
}

.reg_plot_resid_x <- function(xvec, resids, x_label) {
  plot(xvec, resids,
    xlab = x_label, ylab = "Res\u00edduos",
    main = paste0("Res\u00edduos vs ", x_label), pch = 16L
  )
  abline(h = 0, col = "blue", lty = 2L)
}

.reg_plot_qq <- function(resids) {
  qqnorm(resids, main = "Probabilidade Normal dos Res\u00edduos", pch = 16L)
  qqline(resids, col = "red")
}

.reg_plot_std_resids <- function(std_resids, threshold) {
  yl <- max(abs(c(std_resids, threshold))) + 0.5
  plot(std_resids,
    xlab = "\u00cdndice da Observa\u00e7\u00e3o",
    ylab = "Res\u00edduos Padronizados",
    main = "Res\u00edduos Padronizados",
    pch = 16L, ylim = c(-yl, yl)
  )
  abline(h = threshold, col = "red", lty = 2L)
  abline(h = -threshold, col = "red", lty = 2L)
  abline(h = 0, col = "gray70", lty = 3L)
}

.reg_print_shapiro <- function(shapiro_res, alpha) {
  cat("Teste de Shapiro-Wilk:\n")
  print(shapiro_res)
  cat(
    "\nDecis\u00e3o (\u03b1 =", alpha, "):",
    .slr_decision(shapiro_res$p.value, alpha), "\n"
  )
  cat(
    "Conclus\u00e3o:",
    if (shapiro_res$p.value >= alpha) {
      "Normalidade dos res\u00edduos n\u00e3o rejeitada."
    } else {
      "Normalidade dos res\u00edduos rejeitada."
    }, "\n"
  )
}

.reg_outlier_summary_line <- function(outlier_idx, threshold) {
  if (length(outlier_idx) == 0L) {
    cat("  Outliers     : Nenhum (|e*| \u2264", threshold, ")\n")
  } else {
    cat(
      "  Outliers     : Obs.", paste(outlier_idx, collapse = ", "),
      "(|e*| >", threshold, ")\n"
    )
  }
}

# VIF_j = 1/(1 - R2_j); returns NULL when the model matrix has fewer than 2 columns
.reg_vif <- function(model) {
  X <- model.matrix(model)[, -1L, drop = FALSE]
  p <- ncol(X)
  if (p < 2L) {
    return(NULL)
  }
  vifs <- vapply(seq_len(p), function(j) {
    1 / (1 - summary(lm(X[, j] ~ X[, -j, drop = FALSE]))$r.squared)
  }, numeric(1L))
  setNames(vifs, colnames(X))
}

# Durbin-Watson statistic; values near 2 indicate no serial autocorrelation
.reg_dw <- function(resids) {
  sum(diff(resids)^2) / sum(resids^2)
}

# Main function ---------------------------------------------------------------

#' Simple Linear Regression Analysis
#'
#' @description
#' Performs a complete simple linear regression analysis covering: Pearson
#' correlation test, ordinary least-squares fitting, ANOVA, coefficient of
#' determination, coefficient confidence intervals, and residual diagnostics
#' (normality, homoscedasticity, outlier detection).
#'
#' Two output modes are available:
#' \describe{
#'   \item{`"full_report"`}{Consolidated numeric summary followed by all
#'     diagnostic plots.}
#'   \item{`"steps"`}{Each analytical step is printed separately with section
#'     headers, interpretations, and decision statements — intended for
#'     pedagogical use.}
#' }
#'
#' @param x Numeric vector of predictor (independent) variable values.
#'   Must have at least 3 non-missing, finite observations.
#' @param y Numeric vector of response (dependent) variable values.
#'   Must be the same length as `x`.
#' @param x_name Character label for the predictor variable used in output
#'   and plot axes. Default `"X"`.
#' @param y_name Character label for the response variable used in output
#'   and plot axes. Default `"Y"`.
#' @param mode One of `"full_report"` (default) or `"steps"`.
#' @param alpha Numeric significance level for hypothesis tests. Must lie in
#'   `(0, 1)`. Default `0.05`.
#' @param conf_level Numeric confidence level for coefficient intervals.
#'   Must lie in `(0, 1)`. Default `0.95`.
#' @param outlier_threshold Non-negative numeric. Observations whose
#'   standardised residual exceeds this in absolute value are flagged as
#'   potential outliers. Default `3`.
#' @param plot Logical; whether to produce diagnostic plots. Default `TRUE`.
#'
#' @return Invisibly returns a named list:
#' \describe{
#'   \item{`model`}{Fitted [lm][stats::lm] object.}
#'   \item{`correlation`}{Pearson *r*.}
#'   \item{`correlation_test`}{Result of [cor.test][stats::cor.test].}
#'   \item{`anova_table`}{[anova][stats::anova] table.}
#'   \item{`model_summary`}{[summary.lm][stats::summary.lm] result.}
#'   \item{`confint`}{Coefficient confidence intervals.}
#'   \item{`fitted_values`}{Vector of fitted values.}
#'   \item{`residuals`}{Vector of raw residuals.}
#'   \item{`standardised_residuals`}{Vector of standardised residuals.}
#'   \item{`shapiro_test`}{Shapiro-Wilk normality test on residuals.}
#'   \item{`outlier_indices`}{Integer indices of flagged outlier observations.}
#' }
#'
#' @examples
#' tempo <- c(4, 6, 5.5, 5, 6.8, 6.5, 3.5, 4.5, 7, 8, 5.4, 6.5, 7.7, 7.5, 5.8)
#' nota <- c(5.5, 7.5, 8, 7, 8.1, 8.6, 4.7, 7.5, 9.5, 9.5, 7.8, 8, 9.1, 9.5, 8)
#'
#' result <- simple_linear_regression(tempo, nota,
#'   x_name = "Tempo (h)", y_name = "Nota",
#'   plot = FALSE
#' )
#' result$correlation
#' result$outlier_indices
#'
#' @importFrom checkmate assert_numeric assert_number assert_string assert_flag
#' @importFrom stats lm anova cor cor.test confint fitted residuals rstandard shapiro.test qqnorm qqline coef model.matrix
#' @importFrom graphics plot abline par
#' @export
simple_linear_regression <- function(
  x,
  y,
  x_name = "X",
  y_name = "Y",
  mode = c("full_report", "steps"),
  alpha = 0.05,
  conf_level = 0.95,
  outlier_threshold = 3,
  plot = TRUE
) {
  assert_numeric(x,
    min.len = 3L, finite = TRUE, any.missing = FALSE,
    .var.name = "x"
  )
  assert_numeric(y,
    min.len = 3L, finite = TRUE, any.missing = FALSE,
    .var.name = "y"
  )
  if (length(x) != length(y)) {
    stop("`x` and `y` must have the same length.", call. = FALSE)
  }
  assert_string(x_name)
  assert_string(y_name)
  mode <- match.arg(mode)
  assert_number(alpha,
    lower = .Machine$double.eps,
    upper = 1 - .Machine$double.eps, finite = TRUE
  )
  assert_number(conf_level,
    lower = .Machine$double.eps,
    upper = 1 - .Machine$double.eps, finite = TRUE
  )
  assert_number(outlier_threshold, lower = 0, finite = TRUE)
  assert_flag(plot)

  is_steps <- identical(mode, "steps")
  n <- length(x)

  if (plot) {
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par), add = TRUE)
  }

  # --- All computations (both modes use the same results) -------------------
  r <- cor(x, y)
  cor_test <- cor.test(x, y, conf.level = conf_level)
  modelo <- lm(y ~ x)
  b0 <- coef(modelo)[[1L]]
  b1 <- coef(modelo)[[2L]]
  anova_tab <- anova(modelo)
  summ <- summary(modelo)
  r2 <- summ$r.squared
  r2_adj <- summ$adj.r.squared
  ci <- confint(modelo, level = conf_level)
  fitted_vals <- fitted(modelo)
  resids <- residuals(modelo)
  std_resids <- rstandard(modelo)
  shapiro_res <- shapiro.test(resids)
  outlier_idx <- which(abs(std_resids) > outlier_threshold) # eq-mutant: > vs >= when no |e*| equals threshold exactly

  # ==========================================================================
  if (is_steps) {
    .slr_step("PASSO 1: Resumo dos Dados")
    cat(
      "Preditora (X):", x_name, " | Resposta (Y):", y_name,
      " | n =", n, "\n\n"
    )
    cat("Resumo de", x_name, ":\n")
    print(summary(x))
    cat("\nResumo de", y_name, ":\n")
    print(summary(y))

    if (plot) {
      .slr_step("PASSO 2: Diagrama de Dispers\u00e3o")
      plot(x, y,
        xlab = x_name, ylab = y_name, pch = 16L,
        main = paste0("Diagrama de Dispers\u00e3o\n", y_name, " ~ ", x_name)
      )
    }

    .slr_step("PASSO 3: Coeficiente de Correla\u00e7\u00e3o de Pearson")
    cat("r =", round(r, 7L), "\n\n")
    # eq-mutant: >= vs > at each threshold boundary (r never equals 0.9, 0.7, 0.5, or 0.3 exactly with real data)
    strength <- if (abs(r) >= 0.9) {
      "muito forte"
    } else if (abs(r) >= 0.7) {
      "forte"
    } else if (abs(r) >= 0.5) {
      "moderada"
    } else if (abs(r) >= 0.3) {
      "fraca"
    } else {
      "muito fraca ou ausente"
    }
    cat("Intensidade:", strength, "\n")
    cat(
      "Dire\u00e7\u00e3o    :",
      if (r > 0) "positiva (direta)" else "negativa (inversa)", "\n" # eq-mutant: r > 0 vs r >= 0 when r = 0 is a measure-zero event
    )

    .slr_step("PASSO 4: Teste de Signific\u00e2ncia da Correla\u00e7\u00e3o")
    cat("H0: \u03c1 = 0 (sem correla\u00e7\u00e3o linear)  |  H1: \u03c1 \u2260 0\n\n")
    print(cor_test)
    cat(
      "\nDecis\u00e3o (\u03b1 =", alpha, "):",
      .slr_decision(cor_test$p.value, alpha), "\n"
    )
    cat(
      "Conclus\u00e3o:",
      if (cor_test$p.value < alpha) {
        "Existe correla\u00e7\u00e3o linear significativa."
      } else {
        "Sem evid\u00eancia de correla\u00e7\u00e3o linear significativa."
      }, "\n"
    )

    .slr_step("PASSO 5: Ajuste pelo M\u00e9todo dos M\u00ednimos Quadrados (MMQ)")
    cat("Equa\u00e7\u00e3o estimada:\n")
    cat("  \u0177 = ", round(b0, 4L), " + ", round(b1, 4L),
      " \u00d7 ", x_name, "\n\n",
      sep = ""
    )
    cat(
      "b0 (intercepto) =", round(b0, 4L),
      "\u2192 Valor estimado de", y_name, "quando", x_name, "= 0\n"
    )
    cat(
      "b1 (inclina\u00e7\u00e3o)  =", round(b1, 4L),
      "\u2192 Varia\u00e7\u00e3o em", y_name, "por unidade de", x_name, "\n\n"
    )
    cat("Sa\u00edda lm():\n")
    print(modelo)

    if (plot) {
      .slr_step("PASSO 5b: Reta de Regress\u00e3o Ajustada")
      plot(x, y,
        xlab = x_name, ylab = y_name, pch = 16L,
        main = paste0("Reta de Regress\u00e3o Ajustada\n", y_name, " ~ ", x_name)
      )
      abline(modelo, col = "red", lwd = 2L)
    }

    .slr_step("PASSO 6: An\u00e1lise de Vari\u00e2ncia (ANOVA)")
    cat("H0: b1 = 0 (regress\u00e3o n\u00e3o significativa)  |  H1: b1 \u2260 0\n\n")
    print(anova_tab)
    cat(
      "\nDecis\u00e3o (\u03b1 =", alpha, "):",
      .slr_decision(anova_tab[1L, "Pr(>F)"], alpha), "\n"
    )
    cat(
      "Conclus\u00e3o:",
      if (anova_tab[1L, "Pr(>F)"] < alpha) {
        "Regress\u00e3o significativa."
      } else {
        "Regress\u00e3o n\u00e3o significativa."
      }, "\n"
    )

    .slr_step("PASSO 7: Coeficiente de Determina\u00e7\u00e3o (R\u00b2)")
    cat(
      "R\u00b2          =", round(r2, 4L), "\u2192",
      round(r2 * 100L, 2L), "% da varia\u00e7\u00e3o de", y_name,
      "explicada pelo modelo\n"
    )
    cat("R\u00b2 ajustado =", round(r2_adj, 4L), "\n\n")
    cat("Sa\u00edda summary():\n")
    print(summ)

    .slr_step(paste0(
      "PASSO 8: Intervalos de Confian\u00e7a para os Coeficientes (",
      conf_level * 100L, "%)"
    ))
    print(ci)

    .slr_step("PASSO 9: Valores Ajustados e Res\u00edduos")
    cat("Valores ajustados:\n")
    print(round(fitted_vals, 4L))
    cat("\nRes\u00edduos:\n")
    print(round(resids, 4L))
    cat("\nExemplo (obs. 1):\n")
    cat(
      "  \u0177 =", round(b0, 4L), "+", round(b1, 4L), "\u00d7", x[[1L]],
      "=", round(fitted_vals[[1L]], 4L), "\n"
    )
    cat(
      "  e = y \u2212 \u0177 =", round(y[[1L]], 4L), "\u2212",
      round(fitted_vals[[1L]], 4L), "=", round(resids[[1L]], 4L), "\n"
    )

    if (plot) {
      .slr_step("PASSO 10: Gr\u00e1ficos de Res\u00edduos")
      par(mfrow = c(1L, 2L))
      .reg_plot_resid_fitted(fitted_vals, resids)
      .reg_plot_resid_x(x, resids, x_name)
      par(mfrow = c(1L, 1L))
    }

    .slr_step("PASSO 11: Normalidade dos Res\u00edduos")
    if (plot) .reg_plot_qq(resids)
    .reg_print_shapiro(shapiro_res, alpha)

    .slr_step(paste0(
      "PASSO 12: Res\u00edduos Padronizados e Outliers (|e*| > ",
      outlier_threshold, ")"
    ))
    cat("Res\u00edduos padronizados:\n")
    print(round(std_resids, 4L))
    if (plot) .reg_plot_std_resids(std_resids, outlier_threshold)
    if (length(outlier_idx) == 0L) {
      cat("\nNenhum outlier detectado (|e*| \u2264", outlier_threshold, ").\n")
    } else {
      cat(
        "\nPoss\u00edveis outliers \u2014 observa\u00e7\u00f5es:",
        paste(outlier_idx, collapse = ", "), "\n"
      )
      out_df <- data.frame(
        Obs                 = outlier_idx,
        x_col               = x[outlier_idx],
        y_col               = y[outlier_idx],
        Ajustado            = round(fitted_vals[outlier_idx], 4L),
        Residuo             = round(resids[outlier_idx], 4L),
        Residuo_Padronizado = round(std_resids[outlier_idx], 4L)
      )
      names(out_df)[[2L]] <- x_name
      names(out_df)[[3L]] <- y_name
      print(out_df)
    }

    # ==========================================================================
  } else {
    .slr_step(
      "MODELO DE REGRESS\u00c3O LINEAR SIMPLES \u2014 RELAT\u00d3RIO COMPLETO"
    )
    cat(
      "Preditora (X):", x_name, " | Resposta (Y):", y_name,
      " | n =", n, "\n\n"
    )

    cat(strrep("\u2500", 62L), "\n")
    cat("1. CORRELA\u00c7\u00c3O\n")
    cat(strrep("\u2500", 62L), "\n")
    cat("  r                 =", round(r, 7L), "\n")
    cat(
      "  Teste (H0: \u03c1 = 0) : t =",
      round(cor_test$statistic[[1L]], 4L),
      " | gl =", cor_test$parameter[[1L]],
      " |", .slr_decision(cor_test$p.value, alpha), "\n"
    )
    cat(
      "  IC", conf_level * 100L, "% para \u03c1  : [",
      round(cor_test$conf.int[[1L]], 4L), ";",
      round(cor_test$conf.int[[2L]], 4L), "]\n\n"
    )

    cat(strrep("\u2500", 62L), "\n")
    cat("2. EQUA\u00c7\u00c3O DE REGRESS\u00c3O ESTIMADA\n")
    cat(strrep("\u2500", 62L), "\n")
    cat("  \u0177 = ", round(b0, 4L), " + ", round(b1, 4L),
      " \u00d7 ", x_name, "\n",
      sep = ""
    )
    cat("  b0 (intercepto) =", round(b0, 4L), "\n")
    cat("  b1 (inclina\u00e7\u00e3o)  =", round(b1, 4L), "\n\n")

    cat(strrep("\u2500", 62L), "\n")
    cat("3. AN\u00c1LISE DE VARI\u00c2NCIA\n")
    cat(strrep("\u2500", 62L), "\n")
    print(anova_tab)
    cat(.slr_decision(anova_tab[1L, "Pr(>F)"], alpha), "\n\n")

    cat(strrep("\u2500", 62L), "\n")
    cat("4. COEFICIENTE DE DETERMINA\u00c7\u00c3O\n")
    cat(strrep("\u2500", 62L), "\n")
    cat(
      "  R\u00b2          =", round(r2, 4L),
      " (", round(r2 * 100L, 2L), "% explicado)\n"
    )
    cat("  R\u00b2 ajustado =", round(r2_adj, 4L), "\n\n")

    cat(strrep("\u2500", 62L), "\n")
    cat("5. INTERVALOS DE CONFIAN\u00c7A (", conf_level * 100L, "%)\n", sep = "")
    cat(strrep("\u2500", 62L), "\n")
    print(ci)
    cat("\n")

    cat(strrep("\u2500", 62L), "\n")
    cat("6. DIAGN\u00d3STICO DOS RES\u00cdDUOS\n")
    cat(strrep("\u2500", 62L), "\n")
    cat(
      "  Shapiro-Wilk : W =",
      round(shapiro_res$statistic[[1L]], 5L),
      " |", .slr_decision(shapiro_res$p.value, alpha), "\n"
    )
    cat(
      "  Normalidade  :",
      if (shapiro_res$p.value >= alpha) "N\u00e3o rejeitada" else "Rejeitada", "\n"
    )
    .reg_outlier_summary_line(outlier_idx, outlier_threshold)

    if (plot) {
      plot(x, y,
        xlab = x_name, ylab = y_name, pch = 16L,
        main = paste0("Reta de Regress\u00e3o Ajustada\n", y_name, " ~ ", x_name)
      )
      abline(modelo, col = "red", lwd = 2L)

      par(mfrow = c(1L, 2L))
      .reg_plot_resid_fitted(fitted_vals, resids)
      .reg_plot_resid_x(x, resids, x_name)
      par(mfrow = c(1L, 1L))

      .reg_plot_qq(resids)
      .reg_plot_std_resids(std_resids, outlier_threshold)
    }
  }

  invisible(list(
    model                  = modelo,
    correlation            = r,
    correlation_test       = cor_test,
    anova_table            = anova_tab,
    model_summary          = summ,
    confint                = ci,
    fitted_values          = fitted_vals,
    residuals              = resids,
    standardised_residuals = std_resids,
    shapiro_test           = shapiro_res,
    outlier_indices        = outlier_idx
  ))
}
