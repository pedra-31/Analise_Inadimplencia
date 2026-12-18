# ============================================================
# SÉRIE TEMPORAL - INADIMPLÊNCIA NO BRASIL
# MODELOS SUAVIZAÇÃO   
# ============================================================

# ------------------------------------------------------------
# 3.1. Preparação
# ------------------------------------------------------------

# library(dplyr)
# library(forecast)
# library(ggplot2)

# ============================================================
# 3.2. MODELAGEM: SUAVIZAÇÃO
# ============================================================

# ------------------------------------------------------------
# 3.3 Separação em treino e teste
# ------------------------------------------------------------

# O tamanho do teste final é calculado em workflow entry point a partir da série.

n <- length(ts_serie)

serie_treino <- window(
  ts_serie,
  end = time(ts_serie)[n - n_teste]
)

serie_teste <- window(
  ts_serie,
  start = time(ts_serie)[n - n_teste + 1]
)
serie_treino_model <- boxcox_transform_series(serie_treino, boxcox_lambda)

length(serie_treino)
length(serie_teste)


# Visualizando a separação

# ------------------------------------------------------------
# 3.4 Modelos ETS e previsoes para o teste
# ------------------------------------------------------------

ets_sazonal_disponivel <- frequency(serie_treino) <= 24
nome_ets_auto <- if (ets_sazonal_disponivel) {
  "ETS automatico"
} else {
  "ETS automatico sem sazonalidade"
}

especificacoes_ets <- list(
  "ETS(ANN)" = list(model = "ANN", damped = FALSE),
  "Holt" = list(model = "AAN", damped = FALSE),
  "Holt amortizado" = list(model = "AAN", damped = TRUE)
)
if (ets_sazonal_disponivel) {
  especificacoes_ets[["Holt-Winters"]] <- list(model = "AAA", damped = FALSE)
  especificacoes_ets[["Holt-Winters amortizado"]] <- list(model = "AAA", damped = TRUE)
  especificacoes_ets[[nome_ets_auto]] <- list(model = NULL, damped = FALSE)
} else {
  # ZZN escolhe erro e tendencia, mantendo o componente sazonal ausente.
  especificacoes_ets[[nome_ets_auto]] <- list(model = "ZZN", damped = FALSE)
}

modelos <- lapply(especificacoes_ets, function(especificacao) {
  if (is.null(especificacao$model)) {
    ets(serie_treino_model)
  } else {
    ets(serie_treino_model, model = especificacao$model,
        damped = especificacao$damped)
  }
})
previsoes <- lapply(modelos, function(modelo) {
  boxcox_inverse_forecast(forecast(modelo, h = n_teste), boxcox_lambda,
                          original_series = serie_treino)
})

resumos_ets_candidatos <- unlist(lapply(names(modelos), function(nome) {
  c(paste("Modelo:", nome), capture.output(summary(modelos[[nome]])), "")
}), use.names = FALSE)
cat(resumos_ets_candidatos, sep = "\n")
save_stage_text(resumos_ets_candidatos, 3, "summary_modelos_ets")

# Comparacao visual das previsoes

grafico <- autoplot(serie_treino, series = "Treino") +
  autolayer(serie_teste, series = "Teste")
for (nome in names(previsoes)) {
  grafico <- grafico + autolayer(previsoes[[nome]]$mean, series = nome)
}
grafico <- grafico +
  labs(
    title = paste("03 | ETS — comparacao no teste final:", series_name),
    subtitle = paste("Horizonte:", n_teste, "observacoes"),
    x = "Tempo",
    y = series_value_label,
    colour = NULL
  ) +
  scale_colour_discrete(limits = c("Treino", "Teste", names(previsoes))) +
  theme_minimal()
grafico
save_series_plot(grafico, "03_ETS_analysis_plot_00")
# Metricas e tabela comparativa

resultados <- data.frame()
for (nome in names(modelos)) {
  acc <- accuracy(previsoes[[nome]], serie_teste)
  resultados <- rbind(resultados, data.frame(
    Modelo = nome,
    RMSE = acc["Test set", "RMSE"],
    MAE = acc["Test set", "MAE"],
    MAPE = acc["Test set", "MAPE"],
    AICc = modelos[[nome]]$aicc
  ))
}
resultados <- resultados %>% arrange(RMSE)
resultados
save_stage_table(resultados, 3, "avaliacao_teste_modelos_ets")
# ============================================================
# 3.10 DIAGNÓSTICO DO MELHOR MODELO
# ============================================================

# Selecionando o modelo com menor RMSE
melhor_modelo_nome <- resultados$Modelo[1]

melhor_modelo_nome


# Recuperando o modelo correspondente
melhor_modelo <- modelos[[melhor_modelo_nome]]

# ------------------------------------------------------------
# Resíduos
# ------------------------------------------------------------

residuos <- residuals(melhor_modelo)

autoplot(residuos) +
  labs(
    title = paste(
      "03 | ETS — resíduos do modelo:",
      melhor_modelo_nome
    ),
    x = "Tempo",
    y = "Resíduo"
  ) +
  theme_minimal()
save_last_series_plot("03_ETS_analysis_plot_01")


# ------------------------------------------------------------
# ACF dos resíduos
# ------------------------------------------------------------

ggAcf(residuos) +
  labs(
    title = paste("03 | ETS — ACF dos resíduos:", melhor_modelo_nome),
    x = "Defasagem",
    y = "Autocorrelação"
  ) +
  theme_minimal()
save_last_series_plot("03_ETS_analysis_plot_02")


# ------------------------------------------------------------
# Diagnóstico completo
# ------------------------------------------------------------

diagnostico_residuos <- capture.output(checkresiduals(melhor_modelo))
cat(diagnostico_residuos, sep = "\n")
save_stage_text(diagnostico_residuos, 3, "diagnostico_residuos_ets")
save_last_base_plot("03_ETS_analysis_base_checkresiduals_01")


# ------------------------------------------------------------
# Teste de normalidade dos resíduos
# ------------------------------------------------------------

if (length(residuos) >= 3L && length(residuos) <= 5000L) {
  shapiro_resultado <- shapiro.test(residuos)
  print(shapiro_resultado)
  resultado_shapiro <- test_result_row("Shapiro-Wilk - residuos ETS", shapiro_resultado)
} else {
  motivo_shapiro <- "Nao aplicado: requer entre 3 e 5000 residuos validos."
  message("Teste de Shapiro-Wilk ", motivo_shapiro)
  resultado_shapiro <- test_result_row("Shapiro-Wilk - residuos ETS", reason = motivo_shapiro)
}
save_stage_table(resultado_shapiro, 3, "teste_normalidade_residuos_ets")


# ============================================================
# 3.11. EXPLORAÇÃO E PREVISÃO FUTURA
# ============================================================

# ------------------------------------------------------------
# 3.12 Reajuste do melhor modelo em toda a série
# ------------------------------------------------------------

configuracao_final <- especificacoes_ets[[melhor_modelo_nome]]
if (is.null(configuracao_final$model)) {
  modelo_final <- ets(ts_serie_model)
} else {
  modelo_final <- ets(
    ts_serie_model,
    model = configuracao_final$model,
    damped = configuracao_final$damped
  )
}
# ------------------------------------------------------------
# 3.13 Previsão futura
# ------------------------------------------------------------

h_futuro <- 24

previsao_futura <- boxcox_inverse_forecast(
  forecast(modelo_final, h = h_futuro), boxcox_lambda,
  original_series = ts_serie
)


# ------------------------------------------------------------
# 3.14 Gráfico da previsão futura
# ------------------------------------------------------------

autoplot(previsao_futura) +
  autolayer(
    ts_serie,
    series = "Observado"
  ) +
  labs(
    title = paste("03 | ETS — previsão futura com a série completa:", melhor_modelo_nome),
    subtitle = series_name,
    x = "Tempo",
    y = series_value_label,
    colour = NULL,
    fill = NULL
  ) +
  theme_minimal()
save_last_series_plot("03_ETS_analysis_plot_03")


# ------------------------------------------------------------
# 3.15 Valores previstos
# ------------------------------------------------------------

previsao_futura$mean


# ------------------------------------------------------------
# 3.16 Intervalos de previsão
# ------------------------------------------------------------

previsao_futura
