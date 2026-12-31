# GUIDE FOR CREATING A NEW WORKFLOW
#
# Use this reference template to configure a new dataset entry point in workflows/.
# Copy the blocks below into a new script, adjust dataset-specific settings, and
# run it from the repository root. All code lines below remain commented out on
# purpose so this template never executes analyses directly.
#
# Note: in R/analysis/01_series_setup.R, the variables `configured_future_horizon`
# and `configured_seasonal_frequency` are internal snapshots of `future_horizon`
# and `seasonal_frequency`; configure `future_horizon` and `seasonal_frequency`
# in your workflow script instead.
#
# 1. Load required packages used across R/analysis/.
# library(dplyr)
# library(forecast)
# library(ggplot2)
# library(tseries)
#
# 2. Configure dataset input, calendar metadata, and output identifiers.
# input_file <- "data/processed/prepared_series/my_series_filtered.csv" # required: path to prepared CSV
# value_column <- "y"                                    # required: numeric target column
# date_column <- "date"                                  # required when date_granularity != "manual"
# date_granularity <- "monthly"                          # optional (default "manual"): "daily", "weekly", "monthly", "quarterly", "yearly", "manual"
# series_name <- "My series"                             # required: display name in plots and report
# series_value_label <- "Value"                          # optional (default "Value"): y-axis label
# series_file_prefix <- "my_series"                      # required: prefix for generated files
# output_dir <- "data/processed"                         # optional (default "data/processed"): output directory
#
# 3. Configure seasonality, Box-Cox transformation, and differencing flags.
# seasonal_frequency <- 12        # required: positive integer fixes seasonal period; -1 estimates on training data
# boxcox_transformation <- "none" # optional (default "none"): "none", "auto", or "log" (applied BEFORE differencing)
# arima_differencing <- -1L       # optional (default -1L): -1 estimates ARIMA d on post-Box-Cox training data; >= 0 forces d (legacy fallback: nonseasonal_differencing)
# seasonal_differencing <- -1L    # optional (default -1L): -1 estimates SARIMA D at seasonal_frequency; >= 0 forces D
# sarima_differencing <- -1L      # optional (default -1L): -1 estimates SARIMA d after applying D seasonal differences; >= 0 forces d
#
# 4. Configure holdout test ratio, future forecast horizon, and CV shortlist sizes.
# test_ratio <- 0.15              # required: proportion reserved for final holdout test (0 < test_ratio < 1)
# future_horizon <- -1L           # optional (default -1L): -1 uses default (30 daily, 12 monthly, 2 * seasonal_frequency other); > 0 overrides
# pre_cv_model_count <- 12L       # optional (default 12L): number of top models kept in initial grid analysis
# cv_model_count <- 8L            # optional (default 8L): number of top models evaluated in rolling-origin CV
# max_cv_origins <- 8L            # optional (default 8L): maximum number of rolling-origin CV folds
#
# 5. Optional advanced length guards.
# min_train_size <- 24L           # optional: overrides minimum training observations (default: max(8L, 2L * seasonal_frequency) if seasonal_frequency > 0, else 8L)
# min_series_length <- 25L        # optional: overrides minimum total series length (default: min_train_size + 1L)
#
# 6. Run the ordered 10-stage analysis pipeline and HTML report generator.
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
