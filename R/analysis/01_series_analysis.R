# ============================================================
# ANÁLISE INICIAL DA SÉRIE
# ============================================================

# ------------------------------------------------------------
# 1.1. Preparação
# ------------------------------------------------------------

# library(dplyr)
# library(forecast)
# library(ggplot2)
# library(tseries)

# ============================================================
# 1.2. ANÁLISE DESCRITIVA DA SÉRIE
# ============================================================

# ------------------------------------------------------------
# 1.3 Visualização da série
# ------------------------------------------------------------

autoplot(ts_serie) +
  labs(
    title = paste("01 | Série original —", series_name),
    x = "Tempo",
    y = series_value_label
  ) +
  theme_minimal()
save_last_series_plot("01_series_analysis_plot_01")

# ------------------------------------------------------------
# 1.4 Separação entre treino e teste final
# ------------------------------------------------------------

n_treino <- n_serie - n_teste
ts_treino <- window(ts_serie, end = time(ts_serie)[n_treino])
serie_teste <- window(ts_serie, start = time(ts_serie)[n_treino + 1L])

# Configure Box-Cox from training data and transform the training series once.
if (!exists("boxcox_transformation", inherits = TRUE)) {
  boxcox_transformation <- "none"
}
source(file.path("R", "utils", "boxcox_transform.R"), local = TRUE)
boxcox_config <- configure_boxcox(ts_treino, boxcox_transformation)
boxcox_mode_selected <- boxcox_config$mode
boxcox_lambda <- boxcox_config$lambda
ts_treino_original <- ts_treino
ts_treino <- boxcox_transform_series(ts_treino_original, boxcox_lambda)

# Resolve the configured/automatic seasonal period from training data only.
source(file.path("R", "utils", "seasonal_frequency.R"), local = TRUE)
if (!exists("seasonal_frequency_configured", inherits = TRUE)) {
  seasonal_frequency_configured <- seasonal_frequency
}
seasonal_frequency <- resolve_seasonal_frequency(
  ts_treino_original,
  seasonal_frequency_configured
)

# Derive the shared temporal-CV parameters after the seasonal period is known.
n_teste_candidatos <- sort(unique(pmax(1L, floor(n_treino * c(0.10, 0.20, 0.30)))))
n_teste_candidatos <- n_teste_candidatos[
  n_treino - n_teste_candidatos >= max(8L, 2L * seasonal_frequency)
]
h_cv <- n_teste
initial <- min(max(2L * seasonal_frequency, floor(n_treino * 0.50)),
               n_treino - h_cv)
n_cv_origins_max <- if (exists("n_cv_origins_max", inherits = TRUE)) {
  n_cv_origins_max
} else {
  8L
}
n_cv_origins <- min(n_cv_origins_max, max(1L, n_treino - initial - h_cv + 1L))
h_futuro <- 2L * series_frequency

# Estimate or override the nonseasonal differencing order from the workflow.
if (!exists("nonseasonal_differencing", inherits = TRUE)) {
  nonseasonal_differencing <- -1L
}
if (!is.numeric(nonseasonal_differencing) ||
    length(nonseasonal_differencing) != 1L ||
    is.na(nonseasonal_differencing) ||
    !is.finite(nonseasonal_differencing) ||
    nonseasonal_differencing < -1 ||
    nonseasonal_differencing != as.integer(nonseasonal_differencing)) {
  stop("nonseasonal_differencing deve ser -1 ou um inteiro nao negativo.")
}
d_order <- if (nonseasonal_differencing == -1) {
  forecast::ndiffs(ts_treino, max.d = 2)
} else {
  as.integer(nonseasonal_differencing)
}
d_order_seasonal <- forecast::nsdiffs(ts_treino, max.D = 1)
message(
  "Differencing orders: d = ", d_order,
  if (nonseasonal_differencing == -1) " (automatic)" else " (forced)",
  ", D = ", d_order_seasonal
)

autoplot(ts_serie, series = series_name) +
  autolayer(ts_treino, series = "Treino") +
  autolayer(serie_teste, series = "Teste final") +
  labs(
    title = paste("01 | Separação treino/teste —", series_name),
    subtitle = paste("Teste final:", n_teste, "observações"),
    x = "Tempo",
    y = series_value_label,
    colour = NULL
  ) +
  theme_minimal()
save_last_series_plot("01_series_analysis_plot_02")


# ------------------------------------------------------------
# 1.5 Estatísticas descritivas
# ------------------------------------------------------------

resumo_serie <- summary(ts_treino_original)
print(resumo_serie)
save_stage_text(capture.output(print(resumo_serie)), 1, "summary_serie")

estatisticas <- data.frame(
  Media = mean(ts_treino_original),
  Mediana = median(ts_treino_original),
  Desvio_Padrao = sd(ts_treino_original),
  Minimo = min(ts_treino_original),
  Maximo = max(ts_treino_original),
  Q1 = quantile(ts_treino_original, 0.25),
  Q3 = quantile(ts_treino_original, 0.75)
)

estatisticas
save_stage_table(estatisticas, 1, "estatisticas_descritivas")
save_stage_table(data.frame(
  serie = series_name,
  observacoes = n_serie,
  frequencia = frequency(ts_serie),
  inicio = as.numeric(start(ts_serie)[1] + (start(ts_serie)[2] - 1) / frequency(ts_serie)),
  fim = as.numeric(end(ts_serie)[1] + (end(ts_serie)[2] - 1) / frequency(ts_serie)),
  observacoes_treino = n_treino,
  observacoes_teste = n_teste,
  ordem_d_configurada = nonseasonal_differencing,
  ordem_d_selecionada = d_order,
  diferenciacao_nao_sazonal_forcada = nonseasonal_differencing >= 0,
  seasonal_frequency_configured = if (exists("seasonal_frequency_configured", inherits = TRUE)) seasonal_frequency_configured else NA_integer_,
  seasonal_frequency_selected = seasonal_frequency,
  seasonal_frequency_automatic = exists("seasonal_frequency_configured", inherits = TRUE) && seasonal_frequency_configured == -1,
  boxcox_transformation_configured = boxcox_transformation,
  boxcox_transformation_selected = boxcox_mode_selected,
  boxcox_lambda = boxcox_lambda,
  ordem_D_sazonal_selecionada = d_order_seasonal,
  diferenciacao_sazonal_forcada = FALSE
), 1, "configuracao_serie")


# ------------------------------------------------------------
# 1.6 Distribuição dos valores
# ------------------------------------------------------------

ggplot(
  data.frame(valor = as.numeric(ts_serie)),
  aes(x = valor)
) +
  geom_histogram(bins = 25) +
  labs(
    title = paste("01 | Distribuição —", series_name),
    x = series_value_label,
    y = "Frequência"
  ) +
  theme_minimal()
save_last_series_plot("01_series_analysis_plot_03")


# ------------------------------------------------------------
# 1.7 Comportamento sazonal
# ------------------------------------------------------------

ggseasonplot(
  ts_serie,
  year.labels = TRUE,
  year.labels.left = TRUE
) +
  labs(
    title = paste("01 | Sazonalidade —", series_name),
    x = "Mês",
    y = series_value_label
  ) +
  theme_minimal()
save_last_series_plot("01_series_analysis_plot_04")


# ------------------------------------------------------------
# 1.8 Decomposição da série
# ------------------------------------------------------------

decomposicao <- stl(
  ts_serie,
  s.window = "periodic"
)

autoplot(decomposicao) +
  labs(
    title = paste("01 | Decomposição —", series_name)
  ) +
  theme_minimal()
save_last_series_plot("01_series_analysis_plot_05")


# ------------------------------------------------------------
# 1.9 ACF e PACF
# ------------------------------------------------------------

ggAcf(ts_serie) +
  labs(
    title = paste("01 | ACF da série original —", series_name)
  ) +
  theme_minimal()
save_last_series_plot("01_series_analysis_plot_06")

ggPacf(ts_serie) +
  labs(
    title = paste("01 | PACF da série original —", series_name)
  ) +
  theme_minimal()
save_last_series_plot("01_series_analysis_plot_07")


# ------------------------------------------------------------
# 1.10 Testes de estacionalidade
# ------------------------------------------------------------

adf_original <- adf.test(ts_treino_original)
kpss_original <- kpss.test(ts_treino_original)
print(adf_original)
print(kpss_original)

# ------------------------------------------------------------
# 1.11 Olhando a série diferenciada
# ------------------------------------------------------------

ts_diff1 <- diff(ts_treino_original, differences = 1)

autoplot(ts_diff1) +
  labs(
    title = paste("01 | Série diferenciada (d = 1) —", series_name),
    x = "Tempo",
    y = series_value_label
  ) +
  theme_minimal()
save_last_series_plot("01_series_analysis_plot_08")


ggAcf(ts_diff1) +
  labs(
    title = paste("01 | ACF após uma diferença —", series_name),
    x = "Defasagem",
    y = "Autocorrelação"
  ) +
  theme_minimal()
save_last_series_plot("01_series_analysis_plot_09")

ggPacf(ts_diff1) +
  labs(
    title = paste("01 | PACF após uma diferença —", series_name),
    x = "Defasagem",
    y = "Autocorrelação"
  ) +
  theme_minimal()
save_last_series_plot("01_series_analysis_plot_10")

adf_diff1 <- adf.test(ts_diff1)
kpss_diff1 <- kpss.test(ts_diff1)
print(adf_diff1)
print(kpss_diff1)

ts_diff2 <- diff(ts_treino_original, differences = 2)

autoplot(ts_diff2) +
  labs(
    title = paste("01 | Série diferenciada (d = 2) —", series_name),
    x = "Tempo",
    y = series_value_label
  ) +
  theme_minimal()
save_last_series_plot("01_series_analysis_plot_11")

ggAcf(ts_diff2) +
  labs(
    title = paste("01 | ACF após duas diferenças —", series_name),
    x = "Defasagem",
    y = "Autocorrelação"
  ) +
  theme_minimal()
save_last_series_plot("01_series_analysis_plot_12")

ggPacf(ts_diff2) +
  labs(
    title = paste("01 | PACF após duas diferenças —", series_name),
    x = "Defasagem",
    y = "Autocorrelação"
  ) +
  theme_minimal()
save_last_series_plot("01_series_analysis_plot_13")

adf_diff2 <- adf.test(ts_diff2)
kpss_diff2 <- kpss.test(ts_diff2)
print(adf_diff2)
print(kpss_diff2)

save_stage_table(do.call(rbind, list(
  test_result_row("ADF - serie original", adf_original),
  test_result_row("KPSS - serie original", kpss_original),
  test_result_row("ADF - primeira diferenca", adf_diff1),
  test_result_row("KPSS - primeira diferenca", kpss_diff1),
  test_result_row("ADF - segunda diferenca", adf_diff2),
  test_result_row("KPSS - segunda diferenca", kpss_diff2)
)), 1, "testes_estacionariedade_diferenciacao")
