# ============================================================
# 1. SARIMA ROLLING-ORIGIN TEMPORAL CROSS-VALIDATION
# ============================================================

# ------------------------------------------------------------
# 1.1. Validate shortlisted SARIMA candidates and CV window bounds
# ------------------------------------------------------------

if (length(train_series) < cv_initial_window + cv_horizon) {
  stop("Training series is too short for cv_initial_window and cv_horizon.")
}
if (!exists("sarima_shortlist", inherits = TRUE) || !nrow(sarima_shortlist)) {
  stop("Run R/analysis/09_sarima_analysis.R before SARIMA cross-validation.")
}

sarima_cv_candidates <- sarima_shortlist[, c(
  "model", "p", "d", "q",
  "seasonal_p", "seasonal_d", "seasonal_q", "seasonal_period"
)]

fit_sarima_specification <- function(series_obj, spec) {
  forecast::Arima(
    series_obj,
    order = c(spec$p, spec$d, spec$q),
    seasonal = list(
      order = c(spec$seasonal_p, spec$seasonal_d, spec$seasonal_q),
      period = spec$seasonal_period
    ),
    include.drift = FALSE,
    method = "ML"
  )
}

# ------------------------------------------------------------
# 1.2. Execute expanding-window cross-validation on training data
# ------------------------------------------------------------

cv_output <- run_rolling_origin_cv(
  train_series = train_series,
  candidate_models = sarima_cv_candidates,
  initial_window = cv_initial_window,
  horizon = cv_horizon,
  origin_count = cv_origin_count,
  model_name_col = "model",
  preserve_ts = FALSE,
  fit_and_forecast = function(series_slice, spec_row, horizon) {
    fitted_model <- fit_sarima_specification(series_slice, spec_row)
    as.numeric(forecast::forecast(fitted_model, h = horizon)$mean)
  }
)

cv_origins <- cv_output$origins
cv_errors <- cv_output$errors

# ============================================================
# 2. CROSS-VALIDATION METRICS AND MODEL SELECTION
# ============================================================

# ------------------------------------------------------------
# 2.1. Aggregate CV errors by forecast horizon and overall
# ------------------------------------------------------------

cv_horizon_metrics <- do.call(rbind, lapply(seq_len(nrow(sarima_cv_candidates)), function(model_idx) {
  do.call(rbind, lapply(seq_len(cv_horizon), function(step_idx) {
    step_errors <- cv_errors[model_idx, , step_idx]
    step_errors <- step_errors[is.finite(step_errors)]

    data.frame(
      model = sarima_cv_candidates$model[model_idx],
      horizon = step_idx,
      rmse = if (length(step_errors)) sqrt(mean(step_errors^2)) else NA_real_,
      mae = if (length(step_errors)) mean(abs(step_errors)) else NA_real_,
      error_sd = if (length(step_errors) > 1L) sd(step_errors) else NA_real_,
      error_variance = if (length(step_errors) > 1L) var(step_errors) else NA_real_,
      valid_origins = length(step_errors),
      stringsAsFactors = FALSE
    )
  }))
}))

cv_summary <- do.call(rbind, lapply(seq_len(nrow(sarima_cv_candidates)), function(model_idx) {
  all_errors <- as.numeric(cv_errors[model_idx, , ])
  all_errors <- all_errors[is.finite(all_errors)]

  data.frame(
    model = sarima_cv_candidates$model[model_idx],
    rmse_cv = if (length(all_errors)) sqrt(mean(all_errors^2)) else NA_real_,
    mae_cv = if (length(all_errors)) mean(abs(all_errors)) else NA_real_,
    error_sd_cv = if (length(all_errors) > 1L) sd(all_errors) else NA_real_,
    error_variance_cv = if (length(all_errors) > 1L) var(all_errors) else NA_real_,
    valid_forecasts = length(all_errors),
    stringsAsFactors = FALSE
  )
}))
cv_summary <- cv_summary[order(cv_summary$rmse_cv), ]
rownames(cv_summary) <- NULL

print(cv_horizon_metrics, row.names = FALSE)
print(cv_summary, row.names = FALSE)
save_stage_table(cv_summary, 10, "sarima_cross_validation")

# ------------------------------------------------------------
# 2.2. Persist CV tables and horizon error curve
# ------------------------------------------------------------

write.csv(
  cv_horizon_metrics,
  series_output_path("sarima_cv_by_horizon.csv"),
  row.names = FALSE
)
write.csv(
  cv_summary,
  series_output_path("sarima_cv_summary.csv"),
  row.names = FALSE
)

cv_horizon_plot <- ggplot(
  cv_horizon_metrics,
  aes(x = horizon, y = rmse, color = model, group = model)
) +
  geom_line() +
  geom_point(size = 2) +
  scale_x_continuous(breaks = seq_len(cv_horizon)) +
  labs(
    title = paste("10 | SARIMA rolling-origin CV:", series_name),
    subtitle = paste("Horizon:", cv_horizon, "| Origins:", length(cv_origins)),
    x = "Forecast horizon (steps)",
    y = "RMSE across origins",
    color = "Model"
  ) +
  theme_minimal()
print(cv_horizon_plot)
save_series_plot(cv_horizon_plot, "10_sarima_cross_validation_plot_00")

# ============================================================
# 3. SINGLE EVALUATION ON UNTOUCHED FINAL TEST SET
# ============================================================

# ------------------------------------------------------------
# 3.1. Fit CV-selected SARIMA model on training data and score test set
# ------------------------------------------------------------

if (all(!is.finite(cv_summary$rmse_cv))) {
  stop("No SARIMA candidate produced valid forecasts during cross-validation.")
}

best_model_name <- cv_summary$model[which.min(cv_summary$rmse_cv)]
best_spec <- sarima_cv_candidates[match(best_model_name, sarima_cv_candidates$model), ]

best_model <- tryCatch(
  fit_sarima_specification(train_series, best_spec),
  error = function(err) {
    stop("Failed to fit CV-selected SARIMA model on training data: ", conditionMessage(err))
  }
)

test_forecast <- forecast::forecast(best_model, h = test_size)
test_accuracy <- accuracy(test_forecast, test_series)

cat("SARIMA model selected by cross-validation:", best_model_name, "\n")
best_model_summary <- summary(best_model)
print(best_model_summary)
save_stage_text(capture.output(print(best_model_summary)), 10, "summary_sarima_selected_cv")

qqnorm(
  as.numeric(best_model$residuals),
  main = paste("10 | SARIMA residual Q-Q plot:", best_model_name)
)
save_last_base_plot("10_sarima_cross_validation_base_qqnorm_01")

print(test_accuracy)
final_test_metrics <- as.data.frame(test_accuracy["Test set", , drop = FALSE])
final_test_metrics$model <- best_model_name
save_stage_table(final_test_metrics, 10, "sarima_final_test_metrics")

write.csv(
  data.frame(
    model = best_model_name,
    horizon = seq_len(test_size),
    date = as.character(test_dates),
    observed = as.numeric(test_series),
    predicted = as.numeric(test_forecast$mean),
    error = as.numeric(test_series) - as.numeric(test_forecast$mean),
    stringsAsFactors = FALSE
  ),
  series_output_path("sarima_final_test.csv"),
  row.names = FALSE
)

# ------------------------------------------------------------
# 3.2. Dual-scale dated final test forecast plots (original and Box-Cox)
# ------------------------------------------------------------

if (is_boxcox_applied) {
  test_plot_boxcox <- plot_dated_holdout_forecast(
    train_values = train_series_boxcox,
    train_dates = train_dates,
    test_values = test_series_boxcox,
    test_dates = test_dates,
    forecast_obj = test_forecast,
    model_label = best_model_name,
    title = paste("10 | SARIMA CV-selected model (Box-Cox scale):", best_model_name),
    subtitle = paste("Final test:", test_size, "observations"),
    y_label = modeling_value_label,
    train_label = "Training (Box-Cox)",
    test_label = "Final test (Box-Cox)",
    show_intervals = TRUE
  )
  print(test_plot_boxcox)
  save_series_plot(test_plot_boxcox, "10_sarima_cross_validation_plot_01_boxcox")

  test_forecast_original <- invert_boxcox_forecast(test_forecast, boxcox_lambda)
  test_plot_original <- plot_dated_holdout_forecast(
    train_values = train_series_raw,
    train_dates = train_dates,
    test_values = test_series_raw,
    test_dates = test_dates,
    forecast_obj = test_forecast_original,
    model_label = best_model_name,
    title = paste("10 | SARIMA CV-selected model (original scale):", best_model_name),
    subtitle = paste("Final test:", test_size, "observations"),
    y_label = original_value_label,
    show_intervals = TRUE
  )
  print(test_plot_original)
  save_series_plot(test_plot_original, "10_sarima_cross_validation_plot_01_original")
} else {
  test_plot_original <- plot_dated_holdout_forecast(
    train_values = train_series_raw,
    train_dates = train_dates,
    test_values = test_series_raw,
    test_dates = test_dates,
    forecast_obj = test_forecast,
    model_label = best_model_name,
    title = paste("10 | SARIMA CV-selected model:", best_model_name),
    subtitle = paste("Final test:", test_size, "observations"),
    y_label = original_value_label,
    show_intervals = TRUE
  )
  print(test_plot_original)
  save_series_plot(test_plot_original, "10_sarima_cross_validation_plot_01_original")
}

# ------------------------------------------------------------
# 3.3. Residual diagnostics of the CV-selected SARIMA model
# ------------------------------------------------------------

model_residuals <- residuals(best_model)

residual_plot <- plot_dated_series(
  values = model_residuals,
  dates = train_dates,
  title = paste("10 | SARIMA CV-selected residuals:", best_model_name),
  y_label = "Residual",
  zero_hline = TRUE
)
print(residual_plot)
save_series_plot(residual_plot, "10_sarima_cross_validation_plot_02")

acf(
  as.numeric(model_residuals),
  lag.max = min(36L, length(model_residuals) - 1L),
  main = paste("10 | SARIMA residual ACF:", best_model_name)
)
save_last_base_plot("10_sarima_cross_validation_base_acf_01")

residual_diagnostics <- capture.output(checkresiduals(best_model))
cat(residual_diagnostics, sep = "\n")
save_stage_text(residual_diagnostics, 10, "sarima_residual_diagnostics")
save_last_base_plot("10_sarima_cross_validation_base_checkresiduals_01")

valid_residuals <- as.numeric(na.omit(model_residuals))
if (length(valid_residuals) >= 3L && length(valid_residuals) <= 5000L) {
  shapiro_test <- shapiro.test(valid_residuals)
  print(shapiro_test)
  normality_result <- test_result_row("Shapiro-Wilk - SARIMA residuals", shapiro_test)
} else {
  skip_reason <- "Skipped: requires between 3 and 5000 valid residuals."
  message("Shapiro-Wilk test ", skip_reason)
  normality_result <- test_result_row("Shapiro-Wilk - SARIMA residuals", skip_reason = skip_reason)
}
save_stage_table(normality_result, 10, "sarima_residual_normality")

cat("Selected SARIMA training AIC:", AIC(best_model), "\n")
cat("Selected SARIMA training BIC:", BIC(best_model), "\n")

# ============================================================
# 4. POST-SELECTION FULL-SERIES REFIT AND FUTURE FORECAST
# ============================================================

# ------------------------------------------------------------
# 4.1. Refit fixed SARIMA specification on the full series
# ------------------------------------------------------------

# Branch explicitly on is_boxcox_applied so the full series uses the
# training-estimated Box-Cox lambda when active, or raw values otherwise.
full_series_for_refit <- if (is_boxcox_applied) {
  full_series_boxcox
} else {
  full_series_raw
}

final_full_model <- fit_sarima_specification(full_series_for_refit, best_spec)
save_stage_text(
  capture.output(print(summary(final_full_model))),
  10,
  "summary_sarima_full_series_refit"
)
future_forecast <- forecast::forecast(final_full_model, h = future_horizon)

# ------------------------------------------------------------
# 4.2. Dual-scale dated future forecast plots (original and Box-Cox)
# ------------------------------------------------------------

if (is_boxcox_applied) {
  future_plot_boxcox <- plot_dated_future_forecast(
    history_values = full_series_boxcox,
    history_dates = full_dates,
    forecast_obj = future_forecast,
    future_dates = future_dates,
    title = paste("10 | SARIMA full-series future forecast (Box-Cox scale):", best_model_name),
    subtitle = paste(series_name, "| Horizon:", future_horizon),
    y_label = modeling_value_label,
    observed_label = "Observed (Box-Cox)"
  )
  print(future_plot_boxcox)
  save_series_plot(future_plot_boxcox, "10_sarima_cross_validation_plot_03_boxcox")

  future_forecast_original <- invert_boxcox_forecast(future_forecast, boxcox_lambda)
  future_plot_original <- plot_dated_future_forecast(
    history_values = full_series_raw,
    history_dates = full_dates,
    forecast_obj = future_forecast_original,
    future_dates = future_dates,
    title = paste("10 | SARIMA full-series future forecast (original scale):", best_model_name),
    subtitle = paste(series_name, "| Horizon:", future_horizon),
    y_label = original_value_label
  )
  print(future_plot_original)
  save_series_plot(future_plot_original, "10_sarima_cross_validation_plot_03_original")
} else {
  future_plot_original <- plot_dated_future_forecast(
    history_values = full_series_raw,
    history_dates = full_dates,
    forecast_obj = future_forecast,
    future_dates = future_dates,
    title = paste("10 | SARIMA full-series future forecast:", best_model_name),
    subtitle = paste(series_name, "| Horizon:", future_horizon),
    y_label = original_value_label
  )
  print(future_plot_original)
  save_series_plot(future_plot_original, "10_sarima_cross_validation_plot_03_original")
}
