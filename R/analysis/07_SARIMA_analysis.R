# ============================================================
# SÉRIE TEMPORAL - INADIMPLÊNCIA NO BRASIL
# BUSCA E ANÁLISE DE MODELOS SARIMA
# ============================================================

# ------------------------------------------------------------
# 7.1. Preparação
# ------------------------------------------------------------

# library(dplyr)
# library(ggplot2)
# library(forecast)
# library(tseries)

# ============================================================
# 7.2. SEPARAÇÃO ENTRE TREINO E TESTE
# ============================================================

# n_teste é calculado dinamicamente em workflow entry point.
n_total <- length(ts_serie)
n_treino <- n_total - n_teste

serie_treino <- window(
  ts_serie,
  end = time(ts_serie)[n_treino]
)

serie_teste <- window(
  ts_serie,
  start = time(ts_serie)[n_treino + 1]
)
serie_treino_model <- boxcox_transform_series(serie_treino, boxcox_lambda)

# ============================================================
# 7.3. BUSCA DE MODELOS SARIMA
# ============================================================

# Modelo: SARIMA(p, d, q)(P, D, Q)[s]. d vem da configuracao do script de entrada;
# s usa seasonal_frequency quando definido, ou a frequencia da serie como padrao.
sarima_d <- d_order
sarima_periodo <- if (exists("seasonal_frequency", inherits = TRUE)) {
  seasonal_frequency
} else {
  frequency(ts_serie)
}
ordens_sarima <- expand.grid(
  p = 0:2,
  q = 0:2,
  P = 0:1,
  D = D_order,
  Q = 0:1,
  s = sarima_periodo
)

ordens_sarima$nome <- with(
  ordens_sarima,
  sprintf("SARIMA(%d,%d,%d)(%d,%d,%d)[%d]", p, sarima_d, q, P, D, Q, s)
)

ajustar_sarima <- function(p, q, P, D, Q, s) {
  tryCatch(
    forecast::Arima(
      serie_treino_model,
      order = c(p, sarima_d, q),
      seasonal = list(order = c(P, D, Q), period = s),
      include.drift = FALSE,
      method = "ML"
    ),
    error = function(e) NULL
  )
}

modelos <- setNames(
  lapply(seq_len(nrow(ordens_sarima)), function(i) {
    ajustar_sarima(
      ordens_sarima$p[i],
      ordens_sarima$q[i],
      ordens_sarima$P[i],
      ordens_sarima$D[i],
      ordens_sarima$Q[i],
      ordens_sarima$s[i]
    )
  }),
  ordens_sarima$nome
)

# Remove candidatos que não puderam ser estimados.
modelos <- modelos[!vapply(modelos, is.null, logical(1))]

# ============================================================
# 7.4. AVALIAÇÃO E COMPARAÇÃO
# ============================================================

avaliar_modelo <- function(modelo, nome) {
  previsao <- boxcox_inverse_forecast(
    forecast(modelo, h = n_teste), boxcox_lambda,
    original_series = serie_treino
  )
  valores_reais <- as.numeric(serie_teste)
  valores_previstos <- as.numeric(previsao$mean)
  erros <- valores_reais - valores_previstos

  data.frame(
    modelo = nome,
    AIC = AIC(modelo),
    BIC = BIC(modelo),
    RMSE = sqrt(mean(erros^2))
  )
}

resultados <- bind_rows(lapply(names(modelos), function(nome) {
  avaliar_modelo(modelos[[nome]], nome)
}))

resultados_rmse <- resultados |>
  arrange(RMSE)

print(resultados_rmse)
save_stage_table(resultados_rmse, 7, "comparacao_modelos_sarima")

resultados_aic <- resultados |>
  arrange(AIC)

# Os melhores modelos da avaliacao inicial seguem para a validacao cruzada.
sarima_shortlist <- ordens_sarima[
  match(head(resultados_aic$modelo, n_modelos_pre_cv), ordens_sarima$nome),
]
sarima_shortlist$d <- sarima_d
sarima_shortlist$periodo <- sarima_shortlist$s
sarima_shortlist$modelo <- sarima_shortlist$nome

# Reavalia os candidatos em alguns tamanhos de teste antes da validacao cruzada.
sarima_resultados_n <- do.call(rbind, lapply(seq_len(nrow(sarima_shortlist)), function(i) {
  sp <- sarima_shortlist[i, ]
  do.call(rbind, lapply(n_teste_candidatos, function(n_holdout) {
    n_fit <- n_treino - n_holdout
    treino_n <- serie_treino[seq_len(n_fit)]
    teste_n <- serie_treino[(n_fit + 1L):n_treino]
    treino_n_model <- boxcox_transform_series(treino_n, boxcox_lambda)
    ajuste_n <- tryCatch(forecast::Arima(
      treino_n_model, order = c(sp$p, sp$d, sp$q),
      seasonal = list(order = c(sp$P, sp$D, sp$Q), period = sp$periodo),
      include.drift = FALSE, method = "ML"
    ), error = function(e) NULL)
    if (is.null(ajuste_n)) return(NULL)
    previsao_n <- boxcox_inverse_forecast(
      forecast::forecast(ajuste_n, h = n_holdout), boxcox_lambda,
      original_series = treino_n
    )
    data.frame(modelo = sp$modelo, n_teste = n_holdout,
               RMSE = sqrt(mean((as.numeric(teste_n) - as.numeric(previsao_n$mean))^2)))
  }))
}))
sarima_rank_n <- aggregate(RMSE ~ modelo, sarima_resultados_n, mean)
sarima_rank_n <- sarima_rank_n[order(sarima_rank_n$RMSE), ]
sarima_shortlist <- merge(sarima_shortlist, sarima_rank_n, by = "modelo")
sarima_shortlist <- sarima_shortlist[order(sarima_shortlist$RMSE), ]
sarima_shortlist <- head(sarima_shortlist, n_modelos_cv)
write.csv(sarima_resultados_n, series_output_path("sarima_analise_por_tamanho_teste.csv"), row.names = FALSE)
write.csv(sarima_shortlist, series_output_path("sarima_shortlist.csv"), row.names = FALSE)
save_stage_table(sarima_shortlist, 7, "shortlist_sarima")

# ============================================================
# 7.5. SELEÇÃO E PREVISÃO DO MELHOR MODELO
# ============================================================

melhor_nome <- sarima_shortlist$modelo[1]
melhor_modelo <- modelos[[melhor_nome]]

previsao_teste <- boxcox_inverse_forecast(
  forecast(melhor_modelo, h = n_teste), boxcox_lambda,
  original_series = serie_treino
)

erro_melhor_modelo <- as.numeric(serie_teste) - as.numeric(previsao_teste$mean)
RMSE_melhor_modelo = sqrt(mean(erro_melhor_modelo^2))

cat("Modelo com menor RMSE no teste:", melhor_nome, "\n")
cat("RMSE no teste:", RMSE_melhor_modelo, "\n")

summary_melhor_modelo <- summary(melhor_modelo)
print(summary_melhor_modelo)
save_stage_text(capture.output(print(summary_melhor_modelo)), 7, "summary_melhor_sarima_pre_cv")
save_stage_table(data.frame(
  modelo = melhor_nome,
  RMSE_teste = RMSE_melhor_modelo,
  AIC = AIC(melhor_modelo),
  BIC = BIC(melhor_modelo)
), 7, "metricas_melhor_sarima_pre_cv")

autoplot(previsao_teste) +
  autolayer(serie_teste, series = "Valores observados") +
  labs(
    title = paste("07 | SARIMA — melhor modelo da análise inicial:", melhor_nome),
    subtitle = paste("Série:", series_name, "| Teste final:", n_teste, "observações"),
    x = "Tempo",
    y = series_value_label
  ) +
  theme_minimal()
save_last_series_plot("07_SARIMA_analysis_plot_01")

# ============================================================
# 7.6. ANÁLISE DOS RESÍDUOS DO MELHOR MODELO
# ============================================================

residuos <- residuals(melhor_modelo)

diagnostico_residuos <- capture.output(checkresiduals(melhor_modelo))
cat(diagnostico_residuos, sep = "\n")
save_stage_text(diagnostico_residuos, 7, "diagnostico_residuos_sarima_pre_cv")
save_last_base_plot("07_SARIMA_analysis_base_checkresiduals_01")

autoplot(residuos) +
  labs(
    title = paste("07 | SARIMA — resíduos do modelo pré-selecionado:", melhor_nome),
    subtitle = series_name,
    x = "Tempo",
    y = "Resíduo"
  ) +
  theme_minimal()
save_last_series_plot("07_SARIMA_analysis_plot_02")

acf(
  residuos,
  lag.max = 36,
  main = paste("07 | SARIMA — ACF dos resíduos:", melhor_nome)
)
save_last_base_plot("07_SARIMA_analysis_base_acf_01")

# Avaliação da normalidade dos resíduos (Shapiro-Wilk aceita até 5.000 valores).
residuos_validos <- as.numeric(na.omit(residuos))
resultado_shapiro <- NULL
if (length(residuos_validos) >= 3 && length(residuos_validos) <= 5000) {
  shapiro_resultado <- shapiro.test(residuos_validos)
  print(shapiro_resultado)
  resultado_shapiro <- test_result_row("Shapiro-Wilk - residuos SARIMA", shapiro_resultado)
} else {
  message("O teste de Shapiro-Wilk requer entre 3 e 5.000 resíduos válidos.")
}
if (is.null(resultado_shapiro)) {
  resultado_shapiro <- test_result_row(
    "Shapiro-Wilk - residuos SARIMA",
    reason = "Nao aplicado: requer entre 3 e 5000 residuos validos."
  )
}
save_stage_table(resultado_shapiro, 7, "teste_normalidade_residuos_sarima")

qqnorm(residuos_validos, main = paste("07 | SARIMA — Q-Q dos resíduos:", melhor_nome))
qqline(residuos_validos, col = "red")
save_last_base_plot("07_SARIMA_analysis_base_qqline_02")

# Critérios de informação do modelo selecionado.
cat("AIC do melhor modelo:", AIC(melhor_modelo), "\n")
cat("BIC do melhor modelo:", BIC(melhor_modelo), "\n")


