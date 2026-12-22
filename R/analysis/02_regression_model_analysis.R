# ============================================================
# SÉRIE TEMPORAL - INADIMPLÊNCIA NO BRASIL
# REGRESSÃO LINEAR
# ============================================================

# ------------------------------------------------------------
# 2.1. Preparação
# ------------------------------------------------------------

# library(dplyr)
# library(ggplot2)
# library(forecast)

# Criando variável de tempo
regression_data <- data.frame(
  y = as.numeric(ts_treino),
  t = seq_along(ts_treino)
)

# ============================================================
# 2.2. MODELAGEM: REGRESSÃO LINEAR
# ============================================================

# ------------------------------------------------------------
# 2.3 Regressão linear simples
# ------------------------------------------------------------

modelo <- lm(
  y ~ t,
  data = regression_data
)

resumo_regressao <- summary(modelo)
print(resumo_regressao)
save_stage_text(capture.output(print(resumo_regressao)), 2, "summary_regressao")


# ------------------------------------------------------------
# 2.4 Valores ajustados e resíduos
# ------------------------------------------------------------

ajustados <- fitted(modelo)
residuos <- residuals(modelo)


# ------------------------------------------------------------
# 2.5 Gráfico da série e reta ajustada
# ------------------------------------------------------------

ggplot(regression_data, aes(x = t, y = y)) +

  geom_line() +

  geom_line(
    aes(y = ajustados),
    linewidth = 1
  ) +

  labs(
    title = paste("02 | Regressão linear —", series_name),
    x = "Tempo",
    y = series_value_label
  ) +

  theme_minimal()
save_last_series_plot("02_regression_model_analysis_plot_01")


# ============================================================
# 2.6. ANÁLISE DOS RESÍDUOS
# ============================================================

# ------------------------------------------------------------
# 2.7 Gráfico dos resíduos
# ------------------------------------------------------------

ggplot(
  regression_data,
  aes(x = t, y = residuos)
) +

  geom_line() +

  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +

  labs(
    title = paste("02 | Resíduos da regressão —", series_name),
    x = "Tempo",
    y = "Resíduo"
  ) +

  theme_minimal()
save_last_series_plot("02_regression_model_analysis_plot_02")


# ------------------------------------------------------------
# 2.8 Autocovariância dos resíduos
# ------------------------------------------------------------

autocovariancia <- function(x, h) {

  x <- as.numeric(x)

  x <- x - mean(x)

  n <- length(x)

  if (h >= n) {
    return(NA)
  }

  soma <- sum(
    x[(h + 1):n] *
    x[1:(n - h)]
  )

  return(soma / n)
}


# Calculando para os primeiros 12 lags
hs <- 1:12

autocovs <- sapply(
  hs,
  function(h) autocovariancia(residuos, h)
)

resultado_autocov <- data.frame(
  h = hs,
  autocovariancia = autocovs
)

print(resultado_autocov)


# ------------------------------------------------------------
# 2.9 Autocovariância usando função do R
# ------------------------------------------------------------

acf(
  residuos,
  type = "covariance",
  main = paste("02 | Autocovariância dos resíduos —", series_name)
)
save_last_base_plot("02_regression_model_analysis_base_acf_01")


# ------------------------------------------------------------
# 2.10 Autocorrelação dos resíduos
# ------------------------------------------------------------

acf(
  residuos,
  main = paste("02 | ACF dos resíduos —", series_name)
)
save_last_base_plot("02_regression_model_analysis_base_acf_02")


# ============================================================
# 2.11. TESTES E DIAGNÓSTICOS
# ============================================================

# ------------------------------------------------------------
# 2.12 Teste de normalidade dos resíduos
# ------------------------------------------------------------

if (length(residuos) >= 3L && length(residuos) <= 5000L) {
  teste_normalidade <- shapiro.test(residuos)
  print(teste_normalidade)
  resultado_normalidade <- test_result_row("Shapiro-Wilk - residuos da regressao", teste_normalidade)
} else {
  motivo_normalidade <- "Nao aplicado: requer entre 3 e 5000 residuos validos."
  message("Teste de Shapiro-Wilk ", motivo_normalidade)
  resultado_normalidade <- test_result_row("Shapiro-Wilk - residuos da regressao",
                                           reason = motivo_normalidade)
}
save_stage_table(resultado_normalidade, 2, "teste_normalidade_residuos")


# ------------------------------------------------------------
# 2.13 Diagnóstico completo dos resíduos
# ------------------------------------------------------------

diagnostico_residuos <- capture.output(checkresiduals(modelo))
cat(diagnostico_residuos, sep = "\n")
save_stage_text(diagnostico_residuos, 2, "diagnostico_residuos")
save_last_base_plot("02_regression_model_analysis_base_checkresiduals_01")
