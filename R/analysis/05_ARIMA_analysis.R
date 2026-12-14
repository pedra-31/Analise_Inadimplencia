# ============================================================
# SÉRIE TEMPORAL - INADIMPLÊNCIA NO BRASIL
# MODELO ARIMA
# ============================================================

# ------------------------------------------------------------
# 5.1. Preparação
# ------------------------------------------------------------

# library(dplyr)
# library(ggplot2)
# library(forecast)
# library(tseries)

# ============================================================
# 5.2. SEPARAÇÃO ENTRE TREINO E TESTE
# ============================================================

# n_teste é calculado dinamicamente em workflow entry point.
n_total <- length(ts_serie)
n_treino <- n_total - n_teste

if (n_treino <= 0) {
  stop("A série não possui observações suficientes.")
}

# Mantendo a estrutura de série temporal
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
# 5.3. MODELAGEM ARIMA
# ============================================================

# ------------------------------------------------------------
# 5.4 Ajuste dos modelos ARIMA
# ------------------------------------------------------------


# d vem da configuração no workflow entry point, baseada nos testes de estacionariedade.
# p/q variam de 0 a 3.
arima_d <- d_order
ordens_arima <- expand.grid(p = 0:3, q = 0:3)
ordens_arima$nome <- with(
  ordens_arima,
  sprintf("ARIMA(%d,%d,%d)", p, arima_d, q)
)

ajustar_arima <- function(p, q) {
  tryCatch(
    forecast::Arima(
      serie_treino_model,
      order = c(p, arima_d, q),
      include.drift = FALSE,
      method = "ML"
    ),
    error = function(e) NULL
  )
}

modelos <- setNames(
  lapply(seq_len(nrow(ordens_arima)), function(i) {
    ajustar_arima(ordens_arima$p[i], ordens_arima$q[i])
  }),
  ordens_arima$nome
)

# Remove candidatos que não puderam ser estimados.
modelos <- modelos[!vapply(modelos, is.null, logical(1))]

if (length(modelos) == 0) {
  stop("Nenhum modelo ARIMA da matriz pôde ser ajustado.")
}


#Akaike’s Information Criterion (AIC), which was useful in selecting predictors for regression (see Section 7.5), 
#is also useful for determining the order of an ARIMA model. It can be written as:
#AIC=−2log(L)+2(p+q+k+1),
#AIC=−2log(L)+2(p+q+k+1), where LL is the likelihood of the data, k=1k=1 if c≠0c=0 and k=0k=0 if c=0c=0. Note that the last term in parentheses is the number of parameters in the model (including σ2σ2, the variance of the residuals).

#For ARIMA models, the corrected AIC can be written as
#AICc=AIC+2(p+q+k+1)(p+q+k+2)T−p−q−k−2,
#AICc=AIC+T−p−q−k−22(p+q+k+1)(p+q+k+2),

# ------------------------------------------------------------
# 5.5 Função para calcular as métricas
# ------------------------------------------------------------

avaliar_modelo <- function(modelo, nome) {
  data.frame(
    modelo = nome,
    AIC = AIC(modelo),
    BIC = BIC(modelo)
  )
}


# ------------------------------------------------------------
# 5.6 Avaliação individual dos modelos
# ------------------------------------------------------------

# Avalia todos os modelos que foram ajustados na matriz.
resultados <- bind_rows(lapply(names(modelos), function(nome) {
  avaliar_modelo(modelos[[nome]], nome)
}))


# ------------------------------------------------------------
# 5.7 Comparação dos modelos
# ------------------------------------------------------------

# Ordenação pelo AICc
resultados_aic <- resultados |>
  arrange(AIC)

print(resultados_aic)
save_stage_table(resultados_aic, 5, "comparacao_modelos_arima_aic")


# Os melhores modelos da avaliacao inicial seguem para a validacao cruzada.
arima_shortlist <- ordens_arima[
  match(head(resultados_aic$modelo, n_modelos_pre_cv), ordens_arima$nome),
  c("nome", "p", "q")
]
names(arima_shortlist)[names(arima_shortlist) == "nome"] <- "modelo"
arima_shortlist$d <- arima_d

# Reavalia os candidatos em alguns tamanhos de teste antes da validacao cruzada.
arima_resultados_n <- do.call(rbind, lapply(seq_len(nrow(arima_shortlist)), function(i) {
  sp <- arima_shortlist[i, ]
  do.call(rbind, lapply(n_teste_candidatos, function(n_holdout) {
    n_fit <- n_treino - n_holdout
    treino_n <- serie_treino[seq_len(n_fit)]
    teste_n <- serie_treino[(n_fit + 1L):n_treino]
    treino_n_model <- boxcox_transform_series(treino_n, boxcox_lambda)
    ajuste_n <- tryCatch(forecast::Arima(treino_n_model, order = c(sp$p, sp$d, sp$q),
                                         include.drift = FALSE, method = "ML"),
                         error = function(e) NULL)
    if (is.null(ajuste_n)) return(NULL)
    previsao_n <- boxcox_inverse_forecast(
      forecast::forecast(ajuste_n, h = n_holdout), boxcox_lambda,
      original_series = treino_n
    )
    data.frame(modelo = sp$modelo, n_teste = n_holdout,
               RMSE = sqrt(mean((as.numeric(teste_n) - as.numeric(previsao_n$mean))^2)))
  }))
}))
arima_rank_n <- aggregate(RMSE ~ modelo, arima_resultados_n, mean)
arima_rank_n <- arima_rank_n[order(arima_rank_n$RMSE), ]
arima_shortlist <- merge(arima_shortlist, arima_rank_n, by = "modelo")
arima_shortlist <- arima_shortlist[order(arima_shortlist$RMSE), ]
arima_shortlist <- head(arima_shortlist, n_modelos_cv)
write.csv(arima_resultados_n, series_output_path("arima_analise_por_tamanho_teste.csv"), row.names = FALSE)
write.csv(arima_shortlist, series_output_path("arima_shortlist.csv"), row.names = FALSE)
save_stage_table(arima_shortlist, 5, "shortlist_arima")

# Melhor modelo da lista refinada e sua previsao no teste final.
melhor_modelo_nome <- arima_shortlist$modelo[1]
melhor_modelo <- modelos[[melhor_modelo_nome]]
previsao_teste <- boxcox_inverse_forecast(
  forecast(melhor_modelo, h = n_teste), boxcox_lambda,
  original_series = serie_treino
)
summary_melhor_modelo <- summary(melhor_modelo)
print(summary_melhor_modelo)
save_stage_text(capture.output(print(summary_melhor_modelo)), 5, "summary_melhor_arima_pre_cv")

autoplot(serie_treino, series = "Treino") +
  autolayer(serie_teste, series = "Teste") +
  autolayer(previsao_teste$mean, series = melhor_modelo_nome) +
  labs(
    title = paste("05 | ARIMA | Melhor modelo para o teste:", melhor_modelo_nome),
    subtitle = paste("Teste final:", n_teste, "observacoes"),
    x = "Tempo",
    y = series_value_label,
    colour = NULL
  ) +
  theme_minimal()
save_last_series_plot("05_ARIMA_analysis_plot_01")

