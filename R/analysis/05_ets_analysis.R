# ============================================================
# 1. INITIAL ETS CANDIDATE SPECIFICATION AND FITTING
# ============================================================

# ------------------------------------------------------------
# 1.1. Define candidate ETS structures from seasonal frequency
# ------------------------------------------------------------

# Because train_series uses frequency = seasonal_frequency (e.g., 7 on weekly-seasonal
# daily data or 12 on monthly data), seasonal Holt-Winters models are automatically
# available whenever seasonal_frequency <= 24; "ZZN" handles any period > 24.
ets_seasonal_supported <- frequency(train_series) <= 24L
auto_ets_label <- if (ets_seasonal_supported) {
  "Automatic ETS"
} else {
  "Automatic non-seasonal ETS"
}

ets_specifications <- list(
  "ETS(ANN)" = list(model = "ANN", damped = FALSE),
  "Holt" = list(model = "AAN", damped = FALSE),
  "Damped Holt" = list(model = "AAN", damped = TRUE)
)

if (ets_seasonal_supported) {
  ets_specifications[["Holt-Winters"]] <- list(model = "AAA", damped = FALSE)
  ets_specifications[["Damped Holt-Winters"]] <- list(model = "AAA", damped = TRUE)
  ets_specifications[[auto_ets_label]] <- list(model = NULL, damped = FALSE)
} else {
  ets_specifications[[auto_ets_label]] <- list(model = "ZZN", damped = FALSE)
}

fit_ets_specification <- function(series_obj, spec) {
  if (is.null(spec$model)) {
    forecast::ets(series_obj)
  } else {
    forecast::ets(series_obj, model = spec$model, damped = spec$damped)
  }
}

# ------------------------------------------------------------
# 1.2. Fit candidate ETS models on training data
# ------------------------------------------------------------

candidate_models <- lapply(ets_specifications, function(spec) {
  fit_ets_specification(train_series, spec)
})

candidate_forecasts <- lapply(candidate_models, function(fitted_model) {
  forecast::forecast(fitted_model, h = test_size)
})

candidate_summaries <- unlist(lapply(names(candidate_models), function(model_name) {
  c(paste("Model:", model_name), capture.output(summary(candidate_models[[model_name]])), "")
}), use.names = FALSE)
cat(candidate_summaries, sep = "\n")
save_stage_text(candidate_summaries, 5, "ets_candidate_summaries")

# ------------------------------------------------------------
# 1.3. Rank ETS candidates using training-only AICc
# ------------------------------------------------------------

ets_comparison <- do.call(rbind, lapply(names(candidate_models), function(model_name) {
  data.frame(
    model = model_name,
    aicc = candidate_models[[model_name]]$aicc,
    stringsAsFactors = FALSE
  )
}))
ets_comparison <- ets_comparison |>
  arrange(aicc)

print(ets_comparison)
save_stage_table(ets_comparison, 5, "ets_training_aicc_comparison")

# ============================================================
# 2. HOLDOUT EVALUATION AND RESIDUAL DIAGNOSTICS
# ============================================================

# ------------------------------------------------------------
# 2.1. Evaluate AICc-selected ETS model on final test holdout
# ------------------------------------------------------------

best_model_name <- ets_comparison$model[1L]
best_model <- candidate_models[[best_model_name]]
test_forecast <- candidate_forecasts[[best_model_name]]

ets_test_accuracy <- accuracy(test_forecast, test_series)
ets_test_metrics <- as.data.frame(ets_test_accuracy["Test set", , drop = FALSE])
ets_test_metrics$model <- best_model_name
print(ets_test_metrics)
save_stage_table(ets_test_metrics, 5, "ets_final_test_metrics")

# ------------------------------------------------------------
# 2.2. Dual-scale dated test forecast plots (original and Box-Cox)
# ------------------------------------------------------------

if (is_boxcox_applied) {
  test_plot_boxcox <- plot_dated_holdout_forecast(
    train_values = train_series_boxcox,
    train_dates = train_dates,
    test_values = test_series_boxcox,
    test_dates = test_dates,
    forecast_obj = test_forecast,
    model_label = best_model_name,
    title = paste("05 | ETS holdout forecast (Box-Cox scale):", best_model_name),
    subtitle = paste("Final test:", test_size, "observations"),
    y_label = modeling_value_label,
    train_label = "Training (Box-Cox)",
    test_label = "Final test (Box-Cox)",
    show_intervals = TRUE
  )
  print(test_plot_boxcox)
  save_series_plot(test_plot_boxcox, "05_ets_analysis_plot_01_boxcox")

  test_forecast_original <- invert_boxcox_forecast(test_forecast, boxcox_lambda)
  test_plot_original <- plot_dated_holdout_forecast(
    train_values = train_series_raw,
    train_dates = train_dates,
    test_values = test_series_raw,
    test_dates = test_dates,
    forecast_obj = test_forecast_original,
    model_label = best_model_name,
    title = paste("05 | ETS holdout forecast (original scale):", best_model_name),
    subtitle = paste("Final test:", test_size, "observations"),
    y_label = original_value_label,
    show_intervals = TRUE
  )
  print(test_plot_original)
  save_series_plot(test_plot_original, "05_ets_analysis_plot_01_original")
} else {
  test_plot_original <- plot_dated_holdout_forecast(
    train_values = train_series_raw,
    train_dates = train_dates,
    test_values = test_series_raw,
    test_dates = test_dates,
    forecast_obj = test_forecast,
    model_label = best_model_name,
    title = paste("05 | ETS holdout forecast:", best_model_name),
    subtitle = paste("Final test:", test_size, "observations"),
    y_label = original_value_label,
    show_intervals = TRUE
  )
  print(test_plot_original)
  save_series_plot(test_plot_original, "05_ets_analysis_plot_01_original")
}

# ------------------------------------------------------------
# 2.3. Residual diagnostics on the selected training ETS model
# ------------------------------------------------------------

model_residuals <- residuals(best_model)

residual_plot <- plot_dated_series(
  values = model_residuals,
  dates = train_dates,
  title = paste("05 | ETS training residuals:", best_model_name),
  y_label = "Residual",
  zero_hline = TRUE
)
print(residual_plot)
save_series_plot(residual_plot, "05_ets_analysis_plot_02")

ggAcf(model_residuals) +
  labs(
    title = paste("05 | ETS residual ACF:", best_model_name),
    x = "Lag",
    y = "Autocorrelation"
  ) +
  theme_minimal()
save_last_series_plot("05_ets_analysis_plot_03")

residual_diagnostics <- capture.output(checkresiduals(best_model))
cat(residual_diagnostics, sep = "\n")
save_stage_text(residual_diagnostics, 5, "ets_residual_diagnostics")
save_last_base_plot("05_ets_analysis_base_checkresiduals_01")

if (length(model_residuals) >= 3L && length(model_residuals) <= 5000L) {
  shapiro_test <- shapiro.test(model_residuals)
  print(shapiro_test)
  normality_result <- test_result_row("Shapiro-Wilk - ETS residuals", shapiro_test)
} else {
  skip_reason <- "Skipped: requires between 3 and 5000 valid residuals."
  message("Shapiro-Wilk test ", skip_reason)
  normality_result <- test_result_row("Shapiro-Wilk - ETS residuals", skip_reason = skip_reason)
}
save_stage_table(normality_result, 5, "ets_residual_normality")
