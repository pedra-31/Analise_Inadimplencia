# GUIA PARA CRIAR UM NOVO WORKFLOW
#
# Este arquivo e uma referencia para montar um workflow em workflows/.
# Copie os trechos necessarios para um novo arquivo, preencha os caminhos e
# parametros da sua serie e execute o novo workflow a partir da raiz do projeto.
# Os trechos abaixo estao comentados de proposito: este guia nao executa analises.
#
# 1. Carregue os pacotes usados pelos scripts de R/analysis/.
# library(dplyr)
# library(forecast)
# library(ggplot2)
# library(tseries)
#
# 2. Configure a entrada e os metadados da serie.
# input_file <- "data/processed/minha_serie.csv" # CSV preparado
# value_column <- "y"                            # coluna numerica a modelar
# date_column <- "date"                          # coluna de data, se houver
# series_start <- c(2020, 1)                      # inicio: ano e periodo
# series_frequency <- 12                          # observacoes por ano
# seasonal_frequency <- 12                        # ciclo fixo; -1 estima com findfrequency()
# series_name <- "Minha serie"                   # titulos dos graficos
# series_value_label <- "Valor"                  # rotulo do eixo vertical
#
# Para dados diarios com datas consecutivas, use series_frequency <- 365,
# seasonal_frequency <- 7 (ciclo semanal) e derive series_start da primeira
# data usando ano e dia do ano. Confira as datas antes de criar o objeto ts.
#
# nonseasonal_differencing <- 2        # -1 estima d automaticamente; inteiro >= 0 força d
#
# 3. Configure nomes de saida e tamanhos das listas de modelos.
# n_modelos_pre_cv <- 12 # candidatos levados da analise inicial para refinamento
# n_modelos_cv <- 8      # candidatos enviados a validacao cruzada
# series_file_prefix <- "minha_serie" # prefixo dos CSVs em data/processed/
# series_output_path <- function(file_name) {
#   file.path("data/processed", paste0(series_file_prefix, "_", file_name))
# }
# source(file.path("R", "utils", "plot_output.R"), local = .GlobalEnv)
# source(file.path("R", "utils", "report_output.R"), local = .GlobalEnv)
#
# 4. Le, valida as datas diarias consecutivas e monta a serie temporal.
# serie_dados <- read.csv(input_file, stringsAsFactors = FALSE)
# stopifnot(value_column %in% names(serie_dados))
# serie_inadp <- serie_dados # nome historico esperado pelo script de regressao
# serie_inadp$y <- as.numeric(serie_dados[[value_column]])
# ts_serie <- ts(serie_inadp$y, start = series_start,
#                frequency = series_frequency)
# n_serie <- length(ts_serie)
# source(file.path("R", "utils", "seasonal_frequency.R"), local = .GlobalEnv)
# seasonal_frequency_configured <- seasonal_frequency
# seasonal_frequency <- resolve_seasonal_frequency(ts_serie, seasonal_frequency)
#
# 5. Separa teste final e define a validacao temporal.
# n_teste <- floor(n_serie * 0.15) # pontos finais reservados para avaliacao
# n_treino <- n_serie - n_teste
# h_cv <- n_teste                 # horizonte de cada previsao na CV
# initial <- floor(n_treino * 0.50) # treino antes da primeira origem
# n_cv_origins <- 8                # maximo de origens avaliadas
# n_teste_candidatos <- floor(n_treino * c(0.10, 0.20, 0.30))
# h_futuro <- 2 * seasonal_frequency # horizonte das previsoes futuras
#
# 6. Executa os scripts na ordem: cada etapa usa objetos produzidos antes.
# scripts <- c("01_series_analysis.R", "02_regression_model_analysis.R",
#              "03_ETS_analysis.R", "04_ETS_cross_validation_analysis.R",
#              "05_ARIMA_analysis.R", "06_ARIMA_cross_validation.R",
#              "07_SARIMA_analysis.R", "08_SARIMA_cross_validation.R")
# for (script in scripts) {
#   source(file.path("R", "analysis", script), local = .GlobalEnv)
# }
# source(file.path("workflows", "generate_report.R"), local = .GlobalEnv)
# generate_series_report(series_file_prefix, series_name)
#
# Ajuste os parametros ao calendario e ao tamanho da serie. Verifique os nomes
# dos objetos usados pelos scripts de analise antes de adicionar um workflow.
