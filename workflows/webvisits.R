# Workflow da serie diaria de visitas unicas. Execute da raiz do projeto.
library(dplyr)
library(forecast)
library(ggplot2)
library(tseries)

# Configuracao da entrada e dos graficos.
input_file <- "data/processed/webvisits_filtered.csv" # CSV preparado
value_column <- "y"                                  # valor modelado
date_column <- "date"                                # data de cada observacao
series_frequency <- 365                                # eixo temporal diario em anos
seasonal_frequency <- 7                                 # ciclo semanal para SARIMA
nonseasonal_differencing <- 1                        # -1 estima d automaticamente; inteiro >= 0 força d
series_name <- "Visitas unicas"
series_value_label <- "Visitas unicas"
series_file_prefix <- "webvisits"
n_modelos_pre_cv <- 12                                  # candidatos antes do refinamento
n_modelos_cv <- 8                                       # candidatos levados a CV
series_output_path <- function(file_name) {
  file.path("data/processed", paste0(series_file_prefix, "_", file_name))
}

# Le, valida as datas diarias consecutivas e monta a serie temporal.
if (!file.exists(input_file)) {
  stop("Arquivo tratado nao encontrado: ", input_file,
       ". Execute scripts/preparation/prepare_webvisits.R.")
}
serie_dados <- read.csv(input_file, stringsAsFactors = FALSE)
if (!value_column %in% names(serie_dados)) stop("Coluna nao encontrada: ", value_column)
if (anyNA(serie_dados[[value_column]])) stop("A serie contem valores ausentes.")
if (!date_column %in% names(serie_dados)) stop("Coluna de datas nao encontrada: ", date_column)
datas_serie <- as.Date(serie_dados[[date_column]])
if (anyNA(datas_serie)) stop("A coluna de datas contem valores invalidos.")
if (length(datas_serie) > 1 && any(as.integer(diff(datas_serie)) != 1)) {
  stop("Esperava observacoes diarias consecutivas em ", input_file, ".")
}
series_start <- c(as.integer(format(datas_serie[1], "%Y")),
                  as.integer(format(datas_serie[1], "%j")))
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
n_teste <- min(max(1, floor(n_serie * 0.05)), max(1, n_serie - max(8, 2 * seasonal_frequency)))
n_treino <- n_serie - n_teste
n_teste_candidatos <- sort(unique(pmax(1, floor(n_treino * c(0.10, 0.20, 0.30)))))
n_teste_candidatos <- n_teste_candidatos[
  n_treino - n_teste_candidatos >= max(8, 2 * seasonal_frequency)
]
h_cv <- n_teste
initial <- min(max(2 * seasonal_frequency, floor(n_treino * 0.50)), n_treino - h_cv)
n_cv_origins <- min(8, max(1, n_treino - initial - h_cv + 1))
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
