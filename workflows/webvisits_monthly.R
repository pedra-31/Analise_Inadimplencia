# Workflow da serie mensal de visitas unicas. Execute da raiz do projeto.
library(dplyr)
library(forecast)
library(ggplot2)
library(tseries)

input_file <- "data/processed/webvisits_monthly_filtered.csv"
value_column <- "y"
date_column <- "date"
series_frequency <- 12
seasonal_frequency <- 12
nonseasonal_differencing <- -1 # estima d automaticamente
series_name <- "Visitas unicas mensais"
series_value_label <- "Total de visitas unicas no mes"
series_file_prefix <- "webvisits_monthly"
n_modelos_pre_cv <- 12
n_modelos_cv <- 8
series_output_path <- function(file_name) {
  file.path("data/processed", paste0(series_file_prefix, "_", file_name))
}

if (!file.exists(input_file)) {
  stop("Arquivo mensal nao encontrado: ", input_file,
       ". Execute scripts/preparation/prepare_webvisits_monthly.R.")
}
serie_dados <- read.csv(input_file, stringsAsFactors = FALSE)
if (!value_column %in% names(serie_dados)) stop("Coluna nao encontrada: ", value_column)
if (!date_column %in% names(serie_dados)) stop("Coluna de datas nao encontrada: ", date_column)
datas_serie <- as.Date(serie_dados[[date_column]])
valores_serie <- as.numeric(serie_dados[[value_column]])
if (!nrow(serie_dados) || anyNA(datas_serie) || anyNA(valores_serie) ||
    any(!is.finite(valores_serie))) stop("A serie contem datas ou valores invalidos.")
if (anyDuplicated(datas_serie)) stop("Existem meses duplicados na serie.")
if (any(format(datas_serie, "%d") != "01")) {
  stop("As datas devem representar o primeiro dia de cada mes.")
}
if (length(datas_serie) > 1 &&
    any(diff(as.integer(format(datas_serie, "%Y")) * 12L +
             as.integer(format(datas_serie, "%m"))) != 1L)) {
  stop("Esperava observacoes mensais consecutivas em ", input_file, ".")
}

series_start <- c(as.integer(format(datas_serie[1], "%Y")),
                  as.integer(format(datas_serie[1], "%m")))
ts_serie <- ts(valores_serie, start = series_start, frequency = series_frequency)
serie_inadp <- serie_dados # nome historico esperado pelo script de regressao
serie_inadp$y <- valores_serie
n_serie <- length(ts_serie)
source(file.path("R", "utils", "seasonal_frequency.R"), local = .GlobalEnv)
seasonal_frequency_configured <- seasonal_frequency
seasonal_frequency <- resolve_seasonal_frequency(ts_serie, seasonal_frequency)
if (n_serie < 2 * seasonal_frequency) {
  stop("Sao necessarios ao menos dois ciclos anuais para a analise mensal sazonal.")
}

# Reserva cerca de 15% para teste, mantendo treino suficiente para sazonalidade anual.
n_teste <- min(max(1, floor(n_serie * 0.15)), n_serie - 2 * seasonal_frequency)
n_treino <- n_serie - n_teste
n_teste_candidatos <- sort(unique(pmax(1, floor(n_treino * c(0.10, 0.20, 0.30)))))
n_teste_candidatos <- n_teste_candidatos[
  n_treino - n_teste_candidatos >= 2 * seasonal_frequency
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
