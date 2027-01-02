# ============================================================
# 1. LINEAR TREND REGRESSION ON TRAINING DATA
# ============================================================

# ------------------------------------------------------------
# 1.1. Training trend dataset preparation
# ------------------------------------------------------------

# Keep integer time_index (1..train_size) for numerical OLS estimation while
# attaching train_dates for calendar-indexed trend and residual plots.
regression_data <- data.frame(
  date = train_dates,
  time_index = seq_along(train_series),
  y = as.numeric(train_series)
)

# ------------------------------------------------------------
# 1.2. Ordinary least squares linear fit
# ------------------------------------------------------------

linear_model <- lm(
  y ~ time_index,
  data = regression_data
)

regression_summary <- summary(linear_model)
print(regression_summary)
save_stage_text(capture.output(print(regression_summary)), 4, "regression_summary")

# ------------------------------------------------------------
# 1.3. Fitted values, residuals, and dated linear trend plot
# ------------------------------------------------------------

fitted_values <- fitted(linear_model)
model_residuals <- residuals(linear_model)
regression_data$fitted_values <- as.numeric(fitted_values)

trend_plot <- ggplot(regression_data, aes(x = date, y = y)) +
  geom_line(linewidth = 0.6, colour = "#1f2937") +
  geom_line(
    aes(y = fitted_values),
    linewidth = 1,
    colour = "#2563eb"
  ) +
  labs(
    title = paste("04 | Training linear trend regression —", series_name),
    x = resolve_time_axis_label(train_dates),
    y = modeling_value_label
  ) +
  theme_minimal()
trend_plot <- apply_time_axis_scale(trend_plot, train_dates)
print(trend_plot)
save_series_plot(trend_plot, "04_regression_model_analysis_plot_01")

# ============================================================
# 2. REGRESSION RESIDUAL ANALYSIS
# ============================================================

# ------------------------------------------------------------
# 2.1. Residuals over training calendar dates
# ------------------------------------------------------------

residual_plot <- plot_dated_series(
  values = model_residuals,
  dates = train_dates,
  title = paste("04 | Linear regression residuals —", series_name),
  y_label = "Residual",
  zero_hline = TRUE
)
print(residual_plot)
save_series_plot(residual_plot, "04_regression_model_analysis_plot_02")

# ------------------------------------------------------------
# 2.2. Empirical autocovariance of residuals
# ------------------------------------------------------------

compute_autocovariance <- function(series_vec, lag_step) {
  centered_values <- as.numeric(series_vec) - mean(as.numeric(series_vec))
  sample_size <- length(centered_values)

  if (lag_step >= sample_size) {
    return(NA_real_)
  }

  cross_product_sum <- sum(
    centered_values[(lag_step + 1L):sample_size] *
      centered_values[1L:(sample_size - lag_step)]
  )

  cross_product_sum / sample_size
}

lag_steps <- 1:12
autocovariance_values <- vapply(
  lag_steps,
  function(lag_step) compute_autocovariance(model_residuals, lag_step),
  numeric(1)
)

autocovariance_table <- data.frame(
  lag = lag_steps,
  autocovariance = autocovariance_values
)
print(autocovariance_table)

# ------------------------------------------------------------
# 2.3. Base R autocovariance and autocorrelation plots
# ------------------------------------------------------------

# Pass numeric vector to base acf() so lag axes report integer observation lags.
acf(
  as.numeric(model_residuals),
  type = "covariance",
  main = paste("04 | Residual autocovariance —", series_name)
)
save_last_base_plot("04_regression_model_analysis_base_acf_01")

acf(
  as.numeric(model_residuals),
  main = paste("04 | Residual ACF —", series_name)
)
save_last_base_plot("04_regression_model_analysis_base_acf_02")

# ============================================================
# 3. RESIDUAL DIAGNOSTIC TESTS
# ============================================================

# ------------------------------------------------------------
# 3.1. Shapiro-Wilk normality test
# ------------------------------------------------------------

if (length(model_residuals) >= 3L && length(model_residuals) <= 5000L) {
  shapiro_test <- shapiro.test(model_residuals)
  print(shapiro_test)
  normality_result <- test_result_row("Shapiro-Wilk - regression residuals", shapiro_test)
} else {
  skip_reason <- "Skipped: requires between 3 and 5000 valid residuals."
  message("Shapiro-Wilk test ", skip_reason)
  normality_result <- test_result_row(
    "Shapiro-Wilk - regression residuals",
    skip_reason = skip_reason
  )
}
save_stage_table(normality_result, 4, "regression_residual_normality")

# ------------------------------------------------------------
# 3.2. Comprehensive residual diagnostics
# ------------------------------------------------------------

# forecast::checkresiduals() prints a Breusch-Godfrey / Ljung-Box test summary
# and renders a composite diagnostic figure captured into a PNG artifact.
residual_diagnostics <- capture.output(checkresiduals(linear_model))
cat(residual_diagnostics, sep = "\n")
save_stage_text(residual_diagnostics, 4, "regression_residual_diagnostics")
save_last_base_plot("04_regression_model_analysis_base_checkresiduals_01")
