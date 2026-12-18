# ============================================================
# VALIDACAO CRUZADA TEMPORAL DE MODELOS SARIMA
# ============================================================

# library(forecast)
# library(ggplot2)
# library(dplyr)
# library(tseries)

source(file.path("R", "utils", "time_series_cv.R"), local = TRUE)


# ------------------------------------------------------------
# 8.1. Separacao entre treino e teste final
# ------------------------------------------------------------

# n_teste, h_cv e initial são calculados dinamicamente em workflow entry point.
n <- length(ts_serie)

if (n <= n_teste) {
  stop("A serie precisa ter mais observacoes do que o tamanho do teste final.")
}

serie_treino <- window(ts_serie, end = time(ts_serie)[n - n_teste])
serie_teste <- window(ts_serie, start = time(ts_serie)[n - n_teste + 1])

# ------------------------------------------------------------
# 8.2. Parametros da validacao cruzada
# ------------------------------------------------------------

# As metricas serao calculadas em cada passo de previsao, de 1 ate h_cv.
if (length(serie_treino) < initial + h_cv) {
  stop("Serie de treino curta demais para initial e h_cv escolhidos.")
}

# ------------------------------------------------------------
# 8.3. Modelos SARIMA candidatos
# ------------------------------------------------------------

# Usa somente os melhores modelos encontrados em R/07_SARIMA_analysis.R.
if (!exists("sarima_shortlist") || !nrow(sarima_shortlist)) {
  stop("Execute R/07_SARIMA_analysis.R antes da validacao cruzada.")
}
modelos <- sarima_shortlist[, c("modelo", "p", "d", "q", "P", "D", "Q", "periodo")]
names(modelos)[names(modelos) == "modelo"] <- "nome"

ajustar_sarima <- function(y, especificacao) {
  forecast::Arima(
    boxcox_transform_series(y, boxcox_lambda),
    order = c(especificacao$p, especificacao$d, especificacao$q),
    seasonal = list(
      order = c(especificacao$P, especificacao$D, especificacao$Q),
      period = especificacao$periodo
    ),
    include.drift = FALSE,
    method = "ML"
  )
}

# ------------------------------------------------------------
# 8.4. Validacao cruzada de origem movel
# ------------------------------------------------------------

# Treino expansivo: em cada origem entram apenas dados anteriores.
cv_sarima <- executar_cv_temporal(
  serie_treino = serie_treino,
  modelos = modelos,
  initial = initial,
  h = h_cv,
  n_origins = n_cv_origins,
  ajustar_prever = function(y, especificacao, h) {
    ajuste <- ajustar_sarima(y, especificacao)
    previsao <- boxcox_inverse_forecast(
      forecast(ajuste, h = h), boxcox_lambda, original_series = y
    )
    as.numeric(previsao$mean)
  }
)
origens <- cv_sarima$origens
erros_cv <- cv_sarima$erros

# ------------------------------------------------------------
# 8.5. Metricas por modelo e horizonte
# ------------------------------------------------------------

# RMSE/MAE agrupados entre origens; desvio padrao/variancia do erro
# medem quanto os erros daquele horizonte variam entre origens.
resultados_horizonte <- do.call(rbind, lapply(seq_len(nrow(modelos)), function(m) {
  do.call(rbind, lapply(seq_len(h_cv), function(h) {
    e <- erros_cv[m, , h]
    e <- e[is.finite(e)]

    data.frame(
      modelo = modelos$nome[m],
      horizonte = h,
      RMSE = if (length(e)) sqrt(mean(e^2)) else NA_real_,
      MAE = if (length(e)) mean(abs(e)) else NA_real_,
      desvio_padrao_erro = if (length(e) > 1) sd(e) else NA_real_,
      variancia_erro = if (length(e) > 1) var(e) else NA_real_,
      origens_validas = length(e)
    )
  }))
}))

# Resumo agregado usado para selecionar o modelo antes do teste final.
resumo_cv <- do.call(rbind, lapply(seq_len(nrow(modelos)), function(m) {
  e <- as.numeric(erros_cv[m, , ])
  e <- e[is.finite(e)]

  data.frame(
    modelo = modelos$nome[m],
    RMSE_CV = if (length(e)) sqrt(mean(e^2)) else NA_real_,
    MAE_CV = if (length(e)) mean(abs(e)) else NA_real_,
    desvio_padrao_erro_CV = if (length(e) > 1) sd(e) else NA_real_,
    variancia_erro_CV = if (length(e) > 1) var(e) else NA_real_,
    previsoes_validas = length(e)
  )
}))

resumo_cv <- resumo_cv[order(resumo_cv$RMSE_CV), ]
rownames(resumo_cv) <- NULL

print(resultados_horizonte, row.names = FALSE)
print(resumo_cv, row.names = FALSE)
save_stage_table(resumo_cv, 8, "validacao_cruzada_sarima")

# ------------------------------------------------------------
# 8.6. Salvamento dos resultados da validacao cruzada
# ------------------------------------------------------------

write.csv(
  resultados_horizonte,
  series_output_path("sarima_cv_por_horizonte.csv"),
  row.names = FALSE
)
write.csv(
  resumo_cv,
  series_output_path("sarima_cv_resumo.csv"),
  row.names = FALSE
)

grafico_cv <- ggplot(
  resultados_horizonte,
  aes(x = horizonte, y = RMSE, color = modelo, group = modelo)
) +
  geom_line() +
  geom_point(size = 2) +
  scale_x_continuous(breaks = seq_len(h_cv)) +
  labs(
    title = paste("08 | SARIMA — CV rolling-origin:", series_name),
    subtitle = paste("Horizonte:", h_cv, "| Origens:", length(origens)),
    x = "Horizonte de previsão (passos)",
    y = "RMSE entre origens",
    color = "Modelo"
  ) +
  theme_minimal()

print(grafico_cv)
save_series_plot(grafico_cv, "08_SARIMA_cross_validation_plot_00")

# ------------------------------------------------------------
# 8.7. Avaliacao unica no teste final
# ------------------------------------------------------------

if (all(!is.finite(resumo_cv$RMSE_CV))) {
  stop("Nenhum modelo teve previsoes validas na validacao cruzada.")
}

melhor_modelo_nome <- resumo_cv$modelo[which.min(resumo_cv$RMSE_CV)]
melhor_indice <- match(melhor_modelo_nome, modelos$nome)
melhor_especificacao <- modelos[melhor_indice, ]

ajuste_teste <- tryCatch(
  ajustar_sarima(serie_treino, melhor_especificacao),
  error = function(e) {
    stop("Falha ao ajustar o modelo selecionado para o teste: ",
         conditionMessage(e))
  }
)

previsao_teste <- boxcox_inverse_forecast(
  forecast(ajuste_teste, h = n_teste), boxcox_lambda,
  original_series = serie_treino
)
resultado_teste <- accuracy(previsao_teste, serie_teste)

cat("Modelo selecionado pela validacao cruzada:", melhor_modelo_nome, "\n")
melhor_modelo <- ajuste_teste
summary_melhor_modelo <- summary(melhor_modelo)
print(summary_melhor_modelo)
save_stage_text(capture.output(print(summary_melhor_modelo)), 8, "summary_sarima_selecionado_cv")
qqnorm(melhor_modelo$residuals,
       main = paste("08 | SARIMA — resíduos:", melhor_modelo_nome))
save_last_base_plot("08_SARIMA_cross_validation_base_qqnorm_01")
print(resultado_teste)
metricas_teste <- as.data.frame(resultado_teste["Test set", , drop = FALSE])
metricas_teste$modelo <- melhor_modelo_nome
save_stage_table(metricas_teste, 8, "metricas_teste_final_sarima")

write.csv(
  data.frame(
    modelo = melhor_modelo_nome,
    horizonte = seq_len(n_teste),
    observado = as.numeric(serie_teste),
    previsto = as.numeric(previsao_teste$mean),
    erro = as.numeric(serie_teste) - as.numeric(previsao_teste$mean)
  ),
  series_output_path("sarima_teste_final.csv"),
  row.names = FALSE
)

autoplot(serie_treino, series = "Treino") +
  autolayer(serie_teste, series = "Teste") +
  autolayer(previsao_teste$mean, series = melhor_modelo_nome) +
  labs(
    title = paste("08 | SARIMA — modelo selecionado por CV:", melhor_modelo_nome),
    subtitle = paste("Teste final:", n_teste, "observações"),
    x = "Tempo",
    y = series_value_label,
    colour = NULL
  ) +
  theme_minimal()
save_last_series_plot("08_SARIMA_cross_validation_plot_01")

# Diagnosticos do modelo selecionado pela validacao cruzada.
residuos <- residuals(melhor_modelo)

autoplot(residuos) +
  labs(
    title = paste("08 | SARIMA — resíduos do modelo selecionado por CV:", melhor_modelo_nome),
    x = "Tempo",
    y = "Resíduo"
  ) +
  theme_minimal()
save_last_series_plot("08_SARIMA_cross_validation_plot_02")

acf(
  residuos,
  lag.max = min(36L, length(residuos) - 1L),
  main = paste("08 | SARIMA — ACF dos resíduos:", melhor_modelo_nome)
)
save_last_base_plot("08_SARIMA_cross_validation_base_acf_01")

diagnostico_residuos <- capture.output(checkresiduals(melhor_modelo))
cat(diagnostico_residuos, sep = "\n")
save_stage_text(diagnostico_residuos, 8, "diagnostico_residuos_sarima")
save_last_base_plot("08_SARIMA_cross_validation_base_checkresiduals_01")

residuos_validos <- as.numeric(na.omit(residuos))
if (length(residuos_validos) >= 3L && length(residuos_validos) <= 5000L) {
  shapiro_resultado <- shapiro.test(residuos_validos)
  print(shapiro_resultado)
  resultado_shapiro <- test_result_row("Shapiro-Wilk - residuos SARIMA", shapiro_resultado)
} else {
  motivo_shapiro <- "Nao aplicado: requer entre 3 e 5000 residuos validos."
  message("Teste de Shapiro-Wilk ", motivo_shapiro)
  resultado_shapiro <- test_result_row("Shapiro-Wilk - residuos SARIMA", reason = motivo_shapiro)
}
save_stage_table(resultado_shapiro, 8, "teste_normalidade_residuos_sarima")

cat("AIC do modelo selecionado:", AIC(melhor_modelo), "\n")
cat("BIC do modelo selecionado:", BIC(melhor_modelo), "\n")

# Reajuste na serie completa e previsao para o futuro.
modelo_final <- ajustar_sarima(ts_serie, melhor_especificacao)
save_stage_text(capture.output(print(summary(modelo_final))), 8, "summary_sarima_ajustado_serie_completa")
previsao_futura <- boxcox_inverse_forecast(
  forecast(modelo_final, h = h_futuro), boxcox_lambda,
  original_series = ts_serie
)

autoplot(previsao_futura) +
  autolayer(ts_serie, series = "Observado") +
  labs(
    title = paste("08 | SARIMA | Previsao futura:", melhor_modelo_nome),
    subtitle = series_name,
    x = "Tempo",
    y = series_value_label,
    colour = NULL,
    fill = NULL
  ) +
  theme_minimal()
save_last_series_plot("08_SARIMA_cross_validation_plot_03")
