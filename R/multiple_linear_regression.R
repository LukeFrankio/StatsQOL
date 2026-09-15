#' Multiple Linear Regression Analysis
#'
#' @description
#' Performs a complete multiple linear regression analysis covering: correlation
#' matrix, OLS fitting, ANOVA, coefficient of determination, confidence
#' intervals, and full diagnostic checks — normality, homoscedasticity, outliers,
#' influential observations (Cook's distance), leverage, multicollinearity (VIF),
#' and autocorrelation (Durbin-Watson).
#'
#' Two output modes are available:
#' \describe{
#'   \item{`"full_report"`}{Consolidated numeric summary followed by all
#'     diagnostic plots.}
#'   \item{`"steps"`}{Each analytical step is printed separately with section
#'     headers and decision statements — intended for pedagogical use.}
#' }
#'
#' Interaction terms (e.g., `x1:x2`) and factor predictors are fully supported
#' via the standard [lm][stats::lm] formula interface.
#'
#' @param formula A formula of the form `y ~ x1 + x2 + ...`.
#' @param data A data frame containing the variables in `formula`.
#'   Must have at least 3 rows.
#' @param mode One of `"full_report"` (default) or `"steps"`.
#' @param alpha Numeric significance level. Must lie in `(0, 1)`. Default `0.05`.
#' @param conf_level Numeric confidence level for coefficient intervals.
#'   Must lie in `(0, 1)`. Default `0.95`.
#' @param outlier_threshold Non-negative numeric. Standardised residuals
#'   exceeding this in absolute value are flagged. Default `3`.
#' @param vif_threshold Positive numeric. VIF values exceeding this are flagged
#'   as multicollinearity. Default `10`.
#' @param cook_threshold Non-negative numeric. Cook's distances exceeding this
#'   are flagged as influential. Default `1`.
#' @param plot Logical; whether to produce diagnostic plots. Default `TRUE`.
#'
#' @return Invisibly returns a named list:
#' \describe{
#'   \item{`model`}{Fitted [lm][stats::lm] object.}
#'   \item{`anova_table`}{[anova][stats::anova] table.}
#'   \item{`model_summary`}{[summary.lm][stats::summary.lm] result.}
#'   \item{`confint`}{Coefficient confidence intervals.}
#'   \item{`fitted_values`}{Vector of fitted values.}
#'   \item{`residuals`}{Vector of raw residuals.}
#'   \item{`standardised_residuals`}{Vector of standardised residuals.}
#'   \item{`shapiro_test`}{Shapiro-Wilk normality test on residuals.}
#'   \item{`outlier_indices`}{Indices of observations with `|e*| > outlier_threshold`.}
#'   \item{`cooks_distance`}{Cook's distance for each observation.}
#'   \item{`influential_indices`}{Indices with Cook's distance `> cook_threshold`.}
#'   \item{`leverage`}{Hat (leverage) values.}
#'   \item{`high_leverage_indices`}{Indices with leverage `> 2(k+1)/n`.}
#'   \item{`correlation_matrix`}{Correlation matrix of numeric variables, or `NULL`
#'     when all predictors are non-numeric.}
#'   \item{`vif`}{Named VIF vector, or `NULL` if the model matrix has fewer than
#'     two predictor columns.}
#'   \item{`durbin_watson`}{Durbin-Watson statistic (near 2 = no autocorrelation).}
#' }
#'
#' @examples
#' set.seed(1)
#' n <- 30L
#' df <- data.frame(
#'   y  = 3 + seq_len(n) * 1.5 + rnorm(n, 0, 0.5),
#'   x1 = seq_len(n),
#'   x2 = rnorm(n, 5, 1)
#' )
#' result <- multiple_linear_regression(y ~ x1 + x2, data = df, plot = FALSE)
#' result$vif
#' result$durbin_watson
#'
#' @importFrom checkmate assert_data_frame assert_flag assert_number
#' @importFrom stats lm anova confint fitted residuals rstandard shapiro.test qqnorm qqline coef model.matrix model.frame cooks.distance hatvalues cor pf
#' @importFrom graphics plot abline par pairs
#' @importFrom utils head
#' @export
multiple_linear_regression <- function(
  formula,
  data,
  mode = c("full_report", "steps"),
  alpha = 0.05,
  conf_level = 0.95,
  outlier_threshold = 3,
  vif_threshold = 10,
  cook_threshold = 1,
  plot = TRUE
) {
  if (!inherits(formula, "formula")) {
    stop("`formula` must be a formula object, e.g. y ~ x1 + x2.", call. = FALSE)
  }
  assert_data_frame(data, min.rows = 3L)

  needed <- all.vars(formula)
  missing_vars <- needed[!needed %in% names(data)]
  if (length(missing_vars) > 0L) {
    stop("Variables not found in `data`: ",
      paste(missing_vars, collapse = ", "),
      call. = FALSE
    )
  }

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
  assert_number(vif_threshold, lower = .Machine$double.eps, finite = TRUE)
  assert_number(cook_threshold, lower = 0, finite = TRUE)
  assert_flag(plot)

  is_steps <- identical(mode, "steps")

  if (plot) {
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par), add = TRUE)
  }

  # --- Variable names ---------------------------------------------------------
  all_vars <- all.vars(formula)
  y_name <- all_vars[[1L]]
  pred_names <- unique(all_vars[-1L])

  # --- Fit and compute all diagnostics ----------------------------------------
  modelo <- lm(formula, data = data)
  mf <- model.frame(modelo)
  n <- nrow(mf)
  k <- ncol(model.matrix(modelo)) - 1L

  anova_tab <- anova(modelo)
  summ <- summary(modelo)
  r2 <- summ$r.squared
  r2_adj <- summ$adj.r.squared
  ci <- confint(modelo, level = conf_level)
  fitted_vals <- fitted(modelo)
  resids <- residuals(modelo)
  std_resids <- rstandard(modelo)
  shapiro_res <- shapiro.test(resids)
  outlier_idx <- which(abs(std_resids) > outlier_threshold) # eq-mutant: same as SLR
  cooks_d <- cooks.distance(modelo)
  inf_idx <- which(cooks_d > cook_threshold)
  hat_vals <- hatvalues(modelo)
  hat_thresh <- 2 * (k + 1L) / n
  hi_lev_idx <- which(hat_vals > hat_thresh)

  # Correlation matrix — numeric predictors + response only
  num_preds <- pred_names[vapply(
    pred_names,
    function(nm) is.numeric(data[[nm]]), logical(1L)
  )]
  cor_mat <- if (length(num_preds) >= 1L) {
    cor(data[, c(y_name, num_preds), drop = FALSE])
  } else {
    NULL
  }

  vif_vals <- .reg_vif(modelo)
  dw_stat <- .reg_dw(resids)

  dw_label <- if (dw_stat < 1.5) {
    "Autocorrela\u00e7\u00e3o positiva nos res\u00edduos (DW < 1.5)."
  } else if (dw_stat > 2.5) {
    "Autocorrela\u00e7\u00e3o negativa nos res\u00edduos (DW > 2.5)."
  } else {
    "Sem evid\u00eancia de autocorrela\u00e7\u00e3o (1.5 \u2264 DW \u2264 2.5)."
  }

  show_n <- min(10L, n)

  # ── Steps mode ──────────────────────────────────────────────────────────────
  if (is_steps) {
    .slr_step("PASSO 1: Resumo dos Dados e Correla\u00e7\u00f5es")
    cat(
      "Resposta (Y):", y_name, " | Preditoras:",
      paste(pred_names, collapse = ", "), " | n =", n, " | k =", k, "\n\n"
    )
    cat("Resumo de", y_name, ":\n")
    print(summary(data[[y_name]]))
    if (!is.null(cor_mat)) {
      cat("\nMatriz de correla\u00e7\u00e3o (vari\u00e1veis num\u00e9ricas):\n")
      print(round(cor_mat, 4L))
    }

    if (plot) {
      .slr_step("PASSO 2: Gr\u00e1fico de Dispers\u00e3o (pares)")
      num_plot_cols <- c(y_name, num_preds)
      if (length(num_plot_cols) >= 2L) {
        pairs(data[, num_plot_cols, drop = FALSE],
          pch = 16L,
          main = "Matriz de Dispers\u00e3o"
        )
      }
    }

    .slr_step("PASSO 3: Ajuste do Modelo (lm)")
    b <- coef(modelo)
    eq <- paste0(
      y_name, " = ", sprintf("%.4f", b[[1L]]),
      paste(sprintf(" %+.4f \u00d7 %s", b[-1L], names(b[-1L])), collapse = "")
    )
    cat("Equa\u00e7\u00e3o estimada:\n  ", eq, "\n\nCoeficientes:\n")
    print(round(b, 4L))

    .slr_step("PASSO 4: Signific\u00e2ncia dos Coeficientes")
    cat("Sa\u00edda summary():\n")
    print(summ)

    .slr_step("PASSO 5: ANOVA e Coeficiente de Determina\u00e7\u00e3o")
    cat("H0: Todos os coeficientes de regress\u00e3o s\u00e3o zero\n\n")
    print(anova_tab)
    f_p <- summ$fstatistic
    if (!is.null(f_p)) {
      cat(
        "Modelo (F-global):",
        .slr_decision(pf(f_p[[1L]], f_p[[2L]], f_p[[3L]], lower.tail = FALSE), alpha), "\n"
      )
    }
    cat(
      "\nR\u00b2          =", round(r2, 4L), "\u2192",
      round(r2 * 100L, 2L), "% da varia\u00e7\u00e3o de", y_name,
      "explicada pelo modelo\n"
    )
    cat("R\u00b2 ajustado =", round(r2_adj, 4L), "\n")

    .slr_step(paste0(
      "PASSO 6: Intervalos de Confian\u00e7a (",
      conf_level * 100L, "%)"
    ))
    print(ci)

    .slr_step(paste0(
      "PASSO 7: Valores Ajustados e Res\u00edduos (primeiros ",
      show_n, " obs.)"
    ))
    cat("Valores ajustados:\n")
    print(round(head(fitted_vals, show_n), 4L))
    cat("\nRes\u00edduos:\n")
    print(round(head(resids, show_n), 4L))

    if (plot) {
      .slr_step("PASSO 8: Res\u00edduos vs Valores Ajustados")
      .reg_plot_resid_fitted(fitted_vals, resids)

      .slr_step("PASSO 9: Res\u00edduos vs Cada Vari\u00e1vel Preditora")
      for (nm in pred_names) {
        if (nm %in% names(data) && is.numeric(data[[nm]])) {
          .reg_plot_resid_x(data[[nm]], resids, nm)
        }
      }
    }

    .slr_step("PASSO 10: Normalidade dos Res\u00edduos")
    if (plot) .reg_plot_qq(resids)
    .reg_print_shapiro(shapiro_res, alpha)

    .slr_step(paste0(
      "PASSO 11: Res\u00edduos Padronizados e Outliers (|e*| > ",
      outlier_threshold, ")"
    ))
    cat("Res\u00edduos padronizados (primeiros", show_n, "obs.):\n")
    print(round(head(std_resids, show_n), 4L))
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
        Ajustado            = round(fitted_vals[outlier_idx], 4L),
        Residuo             = round(resids[outlier_idx], 4L),
        Residuo_Padronizado = round(std_resids[outlier_idx], 4L)
      )
      print(out_df)
    }

    .slr_step(paste0(
      "PASSO 12: Dist\u00e2ncia de Cook — Pontos Influentes (d > ",
      cook_threshold, ")"
    ))
    cat("Dist\u00e2ncia de Cook (primeiros", show_n, "obs.):\n")
    print(round(head(cooks_d, show_n), 4L))
    if (length(inf_idx) == 0L) {
      cat("\nNenhuma observa\u00e7\u00e3o influente detectada (d \u2264", cook_threshold, ").\n")
    } else {
      cat(
        "\nPoss\u00edveis pontos influentes \u2014 observa\u00e7\u00f5es:",
        paste(inf_idx, collapse = ", "), "\n"
      )
    }

    .slr_step(paste0(
      "PASSO 13: Alavancagem (limiar = ",
      round(hat_thresh, 4L), ")"
    ))
    cat("Leverage (primeiros", show_n, "obs.):\n")
    print(round(head(hat_vals, show_n), 4L))
    if (length(hi_lev_idx) == 0L) {
      cat(
        "\nNenhuma observa\u00e7\u00e3o com alta alavancagem (h \u2264",
        round(hat_thresh, 4L), ").\n"
      )
    } else {
      cat(
        "\nAlta alavancagem \u2014 observa\u00e7\u00f5es:",
        paste(hi_lev_idx, collapse = ", "), "\n"
      )
    }

    .slr_step(paste0(
      "PASSO 14: Multicolinearidade \u2014 VIF (limiar = ",
      vif_threshold, ")"
    ))
    if (is.null(vif_vals)) {
      cat("VIF n\u00e3o aplic\u00e1vel (apenas um preditor no modelo).\n")
    } else {
      cat("VIF:\n")
      for (i in seq_along(vif_vals)) {
        flag <- if (vif_vals[[i]] > vif_threshold) {
          paste0("  *** MULTICOLINEARIDADE (VIF > ", vif_threshold, ")")
        } else {
          ""
        }
        cat(
          " ", sprintf("%-30s", names(vif_vals)[[i]]),
          sprintf("%.4f", vif_vals[[i]]), flag, "\n"
        )
      }
    }

    .slr_step("PASSO 15: Autocorrela\u00e7\u00e3o \u2014 Durbin-Watson")
    cat("DW =", round(dw_stat, 4L), "\n")
    cat("Interpreta\u00e7\u00e3o:", dw_label, "\n")

    # ── Full report mode ─────────────────────────────────────────────────────────
  } else {
    .slr_step(
      "MODELO DE REGRESS\u00c3O LINEAR M\u00daLTIPLA \u2014 RELAT\u00d3RIO COMPLETO"
    )
    cat(
      "Resposta (Y):", y_name, " | Preditoras:",
      paste(pred_names, collapse = ", "), " | n =", n, " | k =", k, "\n\n"
    )

    cat(strrep("\u2500", 62L), "\n")
    cat("1. MODELO AJUSTADO\n")
    cat(strrep("\u2500", 62L), "\n")
    b <- coef(modelo)
    eq <- paste0(
      y_name, " = ", sprintf("%.4f", b[[1L]]),
      paste(sprintf(" %+.4f \u00d7 %s", b[-1L], names(b[-1L])), collapse = "")
    )
    cat(" ", eq, "\n")
    if (!is.null(cor_mat)) {
      cat("\nMatriz de correla\u00e7\u00e3o:\n")
      print(round(cor_mat, 4L))
    }
    cat("\n")

    cat(strrep("\u2500", 62L), "\n")
    cat("2. ANOVA E COEFICIENTE DE DETERMINA\u00c7\u00c3O\n")
    cat(strrep("\u2500", 62L), "\n")
    print(anova_tab)
    f_p <- summ$fstatistic
    if (!is.null(f_p)) {
      cat(
        "Modelo (F-global):",
        .slr_decision(pf(f_p[[1L]], f_p[[2L]], f_p[[3L]], lower.tail = FALSE), alpha), "\n"
      )
    }
    cat(
      "  R\u00b2          =", round(r2, 4L),
      " (", round(r2 * 100L, 2L), "% explicado)\n"
    )
    cat("  R\u00b2 ajustado =", round(r2_adj, 4L), "\n\n")

    cat(strrep("\u2500", 62L), "\n")
    cat("3. COEFICIENTES E INTERVALOS DE CONFIAN\u00c7A (", conf_level * 100L,
      "%)\n",
      sep = ""
    )
    cat(strrep("\u2500", 62L), "\n")
    print(summ$coefficients)
    cat("\n")
    print(ci)
    cat("\n")

    cat(strrep("\u2500", 62L), "\n")
    cat("4. DIAGN\u00d3STICO DOS RES\u00cdDUOS\n")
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
    cat("\n")

    cat(strrep("\u2500", 62L), "\n")
    cat("5. PONTOS INFLUENTES E ALAVANCAGEM\n")
    cat(strrep("\u2500", 62L), "\n")
    if (length(inf_idx) == 0L) {
      cat("  Influentes (Cook > ", cook_threshold, "): Nenhum\n", sep = "")
    } else {
      cat("  Influentes (Cook > ", cook_threshold, "): Obs.",
        paste(inf_idx, collapse = ", "), "\n",
        sep = ""
      )
    }
    if (length(hi_lev_idx) == 0L) {
      cat("  Alta alavancagem (h > ", round(hat_thresh, 4L), "): Nenhum\n", sep = "")
    } else {
      cat("  Alta alavancagem (h > ", round(hat_thresh, 4L), "): Obs.",
        paste(hi_lev_idx, collapse = ", "), "\n",
        sep = ""
      )
    }
    cat("\n")

    cat(strrep("\u2500", 62L), "\n")
    cat("6. MULTICOLINEARIDADE (VIF)\n")
    cat(strrep("\u2500", 62L), "\n")
    if (is.null(vif_vals)) {
      cat("  VIF n\u00e3o aplic\u00e1vel (apenas um preditor).\n")
    } else {
      for (i in seq_along(vif_vals)) {
        flag <- if (vif_vals[[i]] > vif_threshold) "  ***" else ""
        cat(
          " ", sprintf("%-30s", names(vif_vals)[[i]]),
          sprintf("%.4f", vif_vals[[i]]), flag, "\n"
        )
      }
    }
    cat("\n")

    cat(strrep("\u2500", 62L), "\n")
    cat("7. AUTOCORRELA\u00c7\u00c3O (DURBIN-WATSON)\n")
    cat(strrep("\u2500", 62L), "\n")
    cat("  DW =", round(dw_stat, 4L), "\u2014", dw_label, "\n")

    if (plot) {
      .reg_plot_resid_fitted(fitted_vals, resids)
      for (nm in pred_names) {
        if (nm %in% names(data) && is.numeric(data[[nm]])) {
          .reg_plot_resid_x(data[[nm]], resids, nm)
        }
      }
      .reg_plot_qq(resids)
      .reg_plot_std_resids(std_resids, outlier_threshold)
    }
  }

  invisible(list(
    model                  = modelo,
    anova_table            = anova_tab,
    model_summary          = summ,
    confint                = ci,
    fitted_values          = fitted_vals,
    residuals              = resids,
    standardised_residuals = std_resids,
    shapiro_test           = shapiro_res,
    outlier_indices        = outlier_idx,
    cooks_distance         = cooks_d,
    influential_indices    = inf_idx,
    leverage               = hat_vals,
    high_leverage_indices  = hi_lev_idx,
    correlation_matrix     = cor_mat,
    vif                    = vif_vals,
    durbin_watson          = dw_stat
  ))
}
