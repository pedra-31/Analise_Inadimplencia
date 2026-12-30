# Monthly credit default rate workflow entry point. Run from the repository root.
library(dplyr)
library(forecast)
library(ggplot2)
library(tseries)

# Dataset-specific input, transformation, and evaluation settings.
input_file <- "data/processed/serie_temporal_inadimplencia_filtered.csv"
preparation_script <- "scripts/preparation/prepare_inadimplencia.R"
value_column <- "y"
date_granularity <- "manual"
series_start <- c(2011, 3)
series_frequency <- 12
seasonal_frequency <- 12
boxcox_transformation <- "none" # options: "none", "auto", "log"
nonseasonal_differencing <- 2L  # -1 estimates d automatically; integer >= 0 forces d
series_name <- "Inadimplencia"
series_value_label <- "Value"
series_file_prefix <- "inadimplencia"
test_ratio <- 0.07              # proportion of the series reserved for final test (0 < test_ratio < 1)
pre_cv_model_count <- 12L
cv_model_count <- 8L
max_cv_origins <- 12L

analysis_stages <- c(
  "01_series_setup.R",
  "02_full_series_overview.R",
  "03_stationarity_and_differencing.R",
  "04_regression_model_analysis.R",
  "05_ets_analysis.R",
  "06_ets_cross_validation.R",
  "07_arima_analysis.R",
  "08_arima_cross_validation.R",
  "09_sarima_analysis.R",
  "10_sarima_cross_validation.R"
)

for (stage_script in analysis_stages) {
  message("Running R/analysis/", stage_script)
  source(file.path("R", "analysis", stage_script), local = .GlobalEnv, print.eval = TRUE)
}

source(file.path("workflows", "generate_report.R"), local = .GlobalEnv)
generate_series_report(series_file_prefix, series_name)
