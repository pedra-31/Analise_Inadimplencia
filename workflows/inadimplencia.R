# Workflow da serie mensal de inadimplencia. Execute da raiz do projeto.
library(dplyr)
library(forecast)
library(ggplot2)
library(tseries)

# Configuracao da entrada e dos graficos.
input_file <- "data/processed/serie_temporal_inadimplencia_filtered.csv" # CSV preparado
value_column <- "y"                  # valor modelado
series_start <- c(2011, 3)            # ano e mes da primeira observacao
series_frequency <- 12                # observacoes por ano
seasonal_frequency <- 12              # ciclo anual mensal
nonseasonal_differencing <- 2        # -1 estima d automaticamente; inteiro >= 0 força d
series_name <- "Inadimplencia"
series_value_label <- "Valor"
series_file_prefix <- "inadimplencia" # prefixo dos arquivos gerados
n_modelos_pre_cv <- 12                 # candidatos antes do refinamento
n_modelos_cv <- 8                      # candidatos levados a CV
series_output_path <- function(file_name) {
  file.path("data/processed", paste0(series_file_prefix, "_", file_name))
}

# Le, valida as datas diarias consecutivas e monta a serie temporal.
if (!file.exists(input_file)) {
  stop("Arquivo tratado nao encontrado: ", input_file,
       ". Execute scripts/preparation/prepare_inadimplencia.R.")
}
serie_dados <- read.csv(input_file, stringsAsFactors = FALSE)
if (!value_column %in% names(serie_dados)) stop("Coluna nao encontrada: ", value_column)
if (anyNA(serie_dados[[value_column]])) stop("A serie contem valores ausentes.")
ts_serie <- ts(as.numeric(serie_dados[[value_column]]), start = series_start,
               frequency = series_frequency)
serie_inadp <- serie_dados # nome esperado pelo script de regressao
serie_inadp$y <- as.numeric(serie_dados[[value_column]])
n_serie <- length(ts_serie)
source(file.path("R", "utils", "seasonal_frequency.R"), local = .GlobalEnv)
seasonal_frequency_configured <- seasonal_frequency
seasonal_frequency <- resolve_seasonal_frequency(ts_serie, seasonal_frequency)
if (n_serie < max(8, 2 * series_frequency)) stop("Serie curta demais para a analise.")

# Corte final e parametros usados pela validacao cruzada temporal.
n_teste <- min(max(1, floor(n_serie * 0.07)), max(1, n_serie - 2 * series_frequency))
n_treino <- n_serie - n_teste
n_teste_candidatos <- sort(unique(pmax(1, floor(n_treino * c(0.10, 0.20, 0.30)))))
n_teste_candidatos <- n_teste_candidatos[
  n_treino - n_teste_candidatos >= max(8, 2 * series_frequency)
]
h_cv <- n_teste
initial <- min(max(2 * seasonal_frequency, floor(n_treino * 0.50)), n_treino - h_cv)
n_cv_origins <- min(12, max(1, n_treino - initial - h_cv + 1))
h_futuro <- 2 * series_frequency

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
source(file.path("R", "utils", "plot_output.R"), local = .GlobalEnv)
source(file.path("R", "utils", "report_output.R"), local = .GlobalEnv)
scripts <- c("01_series_analysis.R", "02_regression_model_analysis.R",
             "03_ETS_analysis.R", "04_ETS_cross_validation_analysis.R",
             "05_ARIMA_analysis.R", "06_ARIMA_cross_validation.R",
             "07_SARIMA_analysis.R", "08_SARIMA_cross_validation.R")
for (script in scripts) {
  message("Executando R/analysis/", script)
  source(file.path("R", "analysis", script), local = .GlobalEnv, print.eval = TRUE)
}
source(file.path("workflows", "generate_report.R"), local = .GlobalEnv)
generate_series_report(series_file_prefix, series_name)
