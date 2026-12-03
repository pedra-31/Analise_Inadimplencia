# Ponto de entrada para a serie diaria de visitas unicas.
library(dplyr)
library(forecast)
library(ggplot2)
library(tseries)

input_file <- "data/processed/webvisits_filtered.csv"
value_column <- "y"
date_column <- "date"
series_name <- "Visitas unicas"
series_value_label <- "Visitas unicas"
n_modelos_pre_cv <- 12
n_modelos_cv <- 8
series_file_prefix <- "webvisits"
series_output_path <- function(file_name) {
  file.path("data/processed", paste0(series_file_prefix, "_", file_name))
}

if (!file.exists(input_file)) {
  stop("Arquivo tratado nao encontrado: ", input_file,
       ". Execute scripts/preparation/prepare_webvisits.R.")
}

serie_dados <- read.csv(input_file, stringsAsFactors = FALSE)
if (!value_column %in% names(serie_dados)) stop("Coluna nao encontrada: ", value_column)
if (anyNA(serie_dados[[value_column]])) stop("A serie contem valores ausentes.")
if (!date_column %in% names(serie_dados)) stop("Coluna de datas nao encontrada: ", date_column)

datas_serie <- as.Date(serie_dados[[date_column]])
if (anyNA(datas_serie)) stop("A coluna de datas contem valores invalidos: ", date_column)
if (length(datas_serie) > 1 && any(as.integer(diff(datas_serie)) != 1)) {
  stop("Esperava datas diarias consecutivas em ", input_file,
       ". Execute scripts/preparation/prepare_webvisits.R para verificar a serie.")
}

# Frequencia 365 posiciona a serie diaria no eixo anual; o ciclo semanal
# de sete dias e usado na busca SARIMA.
series_frequency <- 365
seasonal_frequency <- 7
series_start <- c(
  as.integer(format(datas_serie[1], "%Y")),
  as.integer(format(datas_serie[1], "%j"))
)
ts_serie <- ts(as.numeric(serie_dados[[value_column]]), start = series_start,
               frequency = series_frequency)
serie_inadp <- serie_dados
serie_inadp$y <- as.numeric(serie_dados[[value_column]])
n_serie <- length(ts_serie)
if (n_serie < max(8, 2 * series_frequency)) {
  stop("Serie curta demais para as analises: ", n_serie, " observacoes.")
}

# Reserva aproximadamente 15% para o teste final.
n_teste <- min(max(1, floor(n_serie * 0.15)),
               max(1, n_serie - max(8, 2 * seasonal_frequency)))
n_treino <- n_serie - n_teste
n_teste_candidatos <- sort(unique(pmax(1, floor(n_treino * c(0.10, 0.20, 0.30)))))
n_teste_candidatos <- n_teste_candidatos[
  n_treino - n_teste_candidatos >= max(8, 2 * seasonal_frequency)
]
h_cv <- n_teste
# Comeca a validacao apos metade do treino (ou dois ciclos sazonais) e
# distribui as origens ate o ultimo ponto que permite prever h_cv passos.
initial_cv <- min(max(2 * seasonal_frequency, floor(n_treino * 0.50)),
                  n_treino - h_cv)
initial <- initial_cv
n_cv_origins <- min(8, max(1, n_treino - initial_cv - h_cv + 1))
h_futuro <- 2 * seasonal_frequency
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

scripts <- c("01_series_analysis.R", "02_regression_model_analysis.R",
             "03_ETS_analysis.R", "04_ETS_cross_validation_analysis.R",
             "05_ARIMA_analysis.R", "06_ARIMA_cross_validation.R",
             "07_SARIMA_analysis.R", "08_SARIMA_cross_validation.R")
for (script in scripts) {
  message("Running R/analysis/", script)
  source(file.path("R", "analysis", script), local = .GlobalEnv, print.eval = TRUE)
}
