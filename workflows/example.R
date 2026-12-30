# GUIDE FOR CREATING A NEW WORKFLOW
#
# Use this reference template to configure a new dataset entry point in workflows/.
# Copy the blocks below into a new script, adjust dataset-specific settings, and
# run it from the repository root. All code lines below remain commented out on
# purpose so this template never executes analyses directly.
#
# 1. Load required packages used across R/analysis/.
# library(dplyr)
# library(forecast)
# library(ggplot2)
# library(tseries)
#
# 2. Configure dataset input, calendar metadata, and modeling options.
# input_file <- "data/processed/my_series_filtered.csv"
# preparation_script <- "scripts/preparation/prepare_my_series.R"
# value_column <- "y"
# date_column <- "date"           # required when date_granularity != "manual"
# date_granularity <- "monthly"   # "daily", "weekly", "monthly", "quarterly", "yearly", or "manual"
# seasonal_frequency <- 12        # positive integer fixes seasonal period; -1 estimates on training data
# boxcox_transformation <- "none" # "none", "auto", or "log" (applied BEFORE differencing)
# arima_differencing <- -1L       # -1 estimates ARIMA d on post-Box-Cox training data; >= 0 forces d
# seasonal_differencing <- -1L    # -1 estimates SARIMA D at seasonal_frequency; >= 0 forces D
# sarima_differencing <- -1L      # -1 estimates SARIMA d after applying D seasonal differences; >= 0 forces d
# series_name <- "My series"
# series_value_label <- "Value"
# series_file_prefix <- "my_series"
#
# 3. Configure holdout test ratio, future forecast horizon, and candidate shortlist sizes.
# test_ratio <- 0.15              # proportion of the series reserved for final test (0 < test_ratio < 1)
# future_horizon <- -1L           # -1 uses default (60 daily, 12 monthly, 2 * seasonal_frequency other); > 0 overrides
# pre_cv_model_count <- 12L
# cv_model_count <- 8L
# max_cv_origins <- 8L
#
# 4. Run the ordered 10-stage analysis pipeline and HTML report generator.
# Stage 01 builds companion Date vectors, ts(..., frequency = seasonal_frequency),
# the one-time Box-Cox bundle, post-Box-Cox ARIMA/SARIMA differencing orders,
# and temporal cross-validation parameters.
# analysis_stages <- c(
#   "01_series_setup.R",
#   "02_full_series_overview.R",
#   "03_stationarity_and_differencing.R",
#   "04_regression_model_analysis.R",
#   "05_ets_analysis.R",
#   "06_ets_cross_validation.R",
#   "07_arima_analysis.R",
#   "08_arima_cross_validation.R",
#   "09_sarima_analysis.R",
#   "10_sarima_cross_validation.R"
# )
# for (stage_script in analysis_stages) {
#   source(file.path("R", "analysis", stage_script), local = .GlobalEnv, print.eval = TRUE)
# }
# source(file.path("workflows", "generate_report.R"), local = .GlobalEnv)
# generate_series_report(series_file_prefix, series_name)
