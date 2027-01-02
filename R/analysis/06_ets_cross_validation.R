# ============================================================
# 1. ETS ROLLING-ORIGIN TEMPORAL CROSS-VALIDATION
# ============================================================

# ------------------------------------------------------------
# 1.1. Define candidate ETS models and forecasting closures
# ------------------------------------------------------------

ets_specifications <- list(
  "ETS(ANN)" = list(model = "ANN", damped = FALSE),
  "Holt" = list(model = "AAN", damped = FALSE),
  "Damped Holt" = list(model = "AAN", damped = TRUE)
)

# forecast::ets() supports seasonal state-space components up to period 24.
if (frequency(train_series) <= 24L) {
  ets_specifications[["Holt-Winters"]] <- list(model = "AAA", damped = FALSE)
  ets_specifications[["Damped Holt-Winters"]] <- list(model = "AAA", damped = TRUE)
}

fit_ets_specification <- function(series_obj, spec) {
  if (is.null(spec$model)) {
    forecast::ets(series_obj)
  } else {
    forecast::ets(series_obj, model = spec$model, damped = spec$damped)
  }
}

build_ets_forecaster <- function(spec) {
  function(series_slice, horizon) {
    fitted_ets <- fit_ets_specification(series_slice, spec)
    forecast::forecast(fitted_ets, h = horizon)
  }
}

ets_forecasters <- lapply(ets_specifications, build_ets_forecaster)

# ------------------------------------------------------------
# 1.2. Execute expanding-window cross-validation on training data
# ------------------------------------------------------------

ets_cv_candidates <- data.frame(
  model = names(ets_specifications),
  stringsAsFactors = FALSE
)

cv_output <- run_rolling_origin_cv(
  train_series = train_series,
  candidate_models = ets_cv_candidates,
  initial_window = cv_initial_window,
  horizon = cv_horizon,
  origin_count = cv_origin_count,
  model_name_col = "model",
  preserve_ts = TRUE,
  fit_and_forecast = function(series_slice, candidate_row, horizon) {
    forecaster <- ets_forecasters[[candidate_row$model]]
    as.numeric(forecaster(series_slice, horizon)$mean)
  }
)

cv_origins <- cv_output$origins
cv_errors_array <- cv_output$errors
cv_error_matrices <- setNames(
  lapply(seq_along(ets_specifications), function(model_idx) {
    matrix(
      cv_errors_array[model_idx, , ],
      nrow = length(cv_origins),
      ncol = cv_horizon,
      dimnames = list(dimnames(cv_errors_array)$origin, NULL)
    )
  }),
  names(ets_specifications)
)

# ============================================================
# 2. CROSS-VALIDATION METRICS AND STABILITY ANALYSIS
# ============================================================

# ------------------------------------------------------------
# 2.1. Global RMSE and MAE ranking across CV folds
# ------------------------------------------------------------

compute_rmse <- function(error_values) {
  sqrt(mean(error_values^2, na.rm = TRUE))
}

compute_mae <- function(error_values) {
  mean(abs(error_values), na.rm = TRUE)
}

cv_summary <- data.frame(
  model = names(cv_error_matrices),
  rmse = vapply(cv_error_matrices, compute_rmse, numeric(1)),
  mae = vapply(cv_error_matrices, compute_mae, numeric(1)),
  stringsAsFactors = FALSE
)
cv_summary <- cv_summary[order(cv_summary$rmse), ]
rownames(cv_summary) <- NULL
print(cv_summary)

# ------------------------------------------------------------
# 2.2. Per-origin RMSE variability and win share
# ------------------------------------------------------------

rmse_by_origin <- sapply(cv_error_matrices, function(error_matrix) {
  sqrt(rowMeans(error_matrix^2, na.rm = TRUE))
})
if (is.null(dim(rmse_by_origin))) {
  rmse_by_origin <- matrix(
    rmse_by_origin,
    nrow = 1L,
    dimnames = list(paste0("origin_", cv_origins[1L]), names(cv_error_matrices))
  )
}
rmse_by_origin <- rmse_by_origin[
  rowSums(is.finite(rmse_by_origin)) > 0,
  ,
  drop = FALSE
]

ets_origin_summary <- data.frame(
  model = colnames(rmse_by_origin),
  mean_origin_rmse = vapply(as.data.frame(rmse_by_origin), mean, numeric(1), na.rm = TRUE),
  sd_origin_rmse = vapply(as.data.frame(rmse_by_origin), sd, numeric(1), na.rm = TRUE),
  min_origin_rmse = vapply(as.data.frame(rmse_by_origin), min, numeric(1), na.rm = TRUE),
  max_origin_rmse = vapply(as.data.frame(rmse_by_origin), max, numeric(1), na.rm = TRUE),
  stringsAsFactors = FALSE
)
ets_origin_summary$cv_origin_rmse <- with(
  ets_origin_summary,
  sd_origin_rmse / mean_origin_rmse
)
ets_origin_summary <- ets_origin_summary[order(ets_origin_summary$mean_origin_rmse), ]
rownames(ets_origin_summary) <- NULL
print(ets_origin_summary)

write.csv(
  ets_origin_summary,
  file = series_output_path("ets_cv_summary.csv"),
  row.names = FALSE
)
save_stage_table(ets_origin_summary, 6, "ets_cv_origin_summary")

winning_model_by_origin <- apply(rmse_by_origin, 1, function(origin_scores) {
  if (all(!is.finite(origin_scores))) {
    return(NA_character_)
  }
  names(which.min(replace(origin_scores, !is.finite(origin_scores), Inf)))
})
origin_win_share <- sort(prop.table(table(winning_model_by_origin)), decreasing = TRUE)
print(origin_win_share)

# ------------------------------------------------------------
# 2.3. Forecast error curve across prediction horizons
# ------------------------------------------------------------

rmse_by_horizon <- lapply(cv_error_matrices, function(error_matrix) {
  apply(error_matrix, 2, compute_rmse)
})

horizon_wide <- data.frame(horizon = seq_len(cv_horizon))
for (model_name in names(rmse_by_horizon)) {
  horizon_wide[[model_name]] <- rmse_by_horizon[[model_name]]
}

horizon_long <- reshape(
  horizon_wide,
  varying = names(horizon_wide)[-1L],
  v.names = "rmse",
  timevar = "model",
  times = names(horizon_wide)[-1L],
  direction = "long"
)

cv_horizon_plot <- ggplot(
  horizon_long,
  aes(x = horizon, y = rmse, color = model, group = model)
) +
  geom_line() +
  geom_point(size = 2) +
  scale_x_continuous(breaks = seq_len(cv_horizon)) +
  labs(
    title = paste("06 | ETS rolling-origin CV:", series_name),
    subtitle = paste("Horizon:", cv_horizon, "| Valid origins:", nrow(rmse_by_origin)),
    x = "Forecast horizon (steps)",
    y = "RMSE across origins",
    color = "Model"
  ) +
  theme_minimal()
print(cv_horizon_plot)
save_series_plot(cv_horizon_plot, "06_ets_cross_validation_plot_01")

# ============================================================
# 3. SINGLE EVALUATION ON UNTOUCHED FINAL TEST SET
# ============================================================

# ------------------------------------------------------------
# 3.1. Evaluate CV-selected ETS model on final test holdout
# ------------------------------------------------------------

best_model_name <- cv_summary$model[1L]
best_spec <- ets_specifications[[best_model_name]]
best_model <- fit_ets_specification(train_series, best_spec)
test_forecast <- forecast::forecast(best_model, h = test_size)

test_accuracy <- accuracy(test_forecast, test_series)
print(test_accuracy)

final_test_metrics <- as.data.frame(test_accuracy["Test set", , drop = FALSE])
final_test_metrics$model <- best_model_name
save_stage_table(final_test_metrics, 6, "ets_final_test_metrics")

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
    title = paste("06 | ETS CV-selected model (Box-Cox scale):", best_model_name),
    subtitle = paste("Final test:", test_size, "observations"),
    y_label = modeling_value_label,
    train_label = "Training (Box-Cox)",
    test_label = "Final test (Box-Cox)",
    show_intervals = TRUE
  )
  print(test_plot_boxcox)
  save_series_plot(test_plot_boxcox, "06_ets_cross_validation_plot_02_boxcox")

  test_forecast_original <- invert_boxcox_forecast(test_forecast, boxcox_lambda)
  test_plot_original <- plot_dated_holdout_forecast(
    train_values = train_series_raw,
    train_dates = train_dates,
    test_values = test_series_raw,
    test_dates = test_dates,
    forecast_obj = test_forecast_original,
    model_label = best_model_name,
    title = paste("06 | ETS CV-selected model (original scale):", best_model_name),
    subtitle = paste("Final test:", test_size, "observations"),
    y_label = original_value_label,
    show_intervals = TRUE
  )
  print(test_plot_original)
  save_series_plot(test_plot_original, "06_ets_cross_validation_plot_02_original")
} else {
  test_plot_original <- plot_dated_holdout_forecast(
    train_values = train_series_raw,
    train_dates = train_dates,
    test_values = test_series_raw,
    test_dates = test_dates,
    forecast_obj = test_forecast,
    model_label = best_model_name,
    title = paste("06 | ETS CV-selected model:", best_model_name),
    subtitle = paste("Final test:", test_size, "observations"),
    y_label = original_value_label,
    show_intervals = TRUE
  )
  print(test_plot_original)
  save_series_plot(test_plot_original, "06_ets_cross_validation_plot_02_original")
}

# ------------------------------------------------------------
# 3.3. Residual diagnostics of the CV-selected ETS training model
# ------------------------------------------------------------

model_residuals <- residuals(best_model)

residual_plot <- plot_dated_series(
  values = model_residuals,
  dates = train_dates,
  title = paste("06 | ETS CV-selected residuals:", best_model_name),
  y_label = "Residual",
  zero_hline = TRUE
)
print(residual_plot)
save_series_plot(residual_plot, "06_ets_cross_validation_plot_03")

ggAcf(model_residuals) +
  labs(
    title = paste("06 | ETS CV-selected residual ACF:", best_model_name),
    x = "Lag",
    y = "Autocorrelation"
  ) +
  theme_minimal()
save_last_series_plot("06_ets_cross_validation_plot_04")

residual_diagnostics <- capture.output(checkresiduals(best_model))
cat(residual_diagnostics, sep = "\n")
save_stage_text(residual_diagnostics, 6, "ets_residual_diagnostics")
save_last_base_plot("06_ets_cross_validation_base_checkresiduals_01")

if (length(model_residuals) >= 3L && length(model_residuals) <= 5000L) {
  shapiro_test <- shapiro.test(model_residuals)
  print(shapiro_test)
  normality_result <- test_result_row("Shapiro-Wilk - CV-selected ETS residuals", shapiro_test)
} else {
  skip_reason <- "Skipped: requires between 3 and 5000 valid residuals."
  message("Shapiro-Wilk test ", skip_reason)
  normality_result <- test_result_row("Shapiro-Wilk - CV-selected ETS residuals", skip_reason = skip_reason)
}
save_stage_table(normality_result, 6, "ets_residual_normality")

# ============================================================
# 4. POST-SELECTION FULL-SERIES REFIT AND FUTURE FORECAST
# ============================================================

# ------------------------------------------------------------
# 4.1. Refit fixed ETS specification on the full series
# ------------------------------------------------------------

# Branch on is_boxcox_applied so the full series uses the exact transformation
# configured on training data without re-estimating boxcox_lambda.
full_series_for_refit <- if (is_boxcox_applied) {
  full_series_boxcox
} else {
  full_series_raw
}

final_full_model <- fit_ets_specification(full_series_for_refit, best_spec)
final_model_summary <- summary(final_full_model)
print(final_model_summary)
save_stage_text(capture.output(print(final_model_summary)), 6, "summary_ets_full_series_refit")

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
    title = paste("06 | ETS full-series future forecast (Box-Cox scale):", best_model_name),
    subtitle = paste(series_name, "| Horizon:", future_horizon),
    y_label = modeling_value_label,
    observed_label = "Observed (Box-Cox)"
  )
  print(future_plot_boxcox)
  save_series_plot(future_plot_boxcox, "06_ets_cross_validation_plot_05_boxcox")

  future_forecast_original <- invert_boxcox_forecast(future_forecast, boxcox_lambda)
  future_plot_original <- plot_dated_future_forecast(
    history_values = full_series_raw,
    history_dates = full_dates,
    forecast_obj = future_forecast_original,
    future_dates = future_dates,
    title = paste("06 | ETS full-series future forecast (original scale):", best_model_name),
    subtitle = paste(series_name, "| Horizon:", future_horizon),
    y_label = original_value_label
  )
  print(future_plot_original)
  save_series_plot(future_plot_original, "06_ets_cross_validation_plot_05_original")
} else {
  future_plot_original <- plot_dated_future_forecast(
    history_values = full_series_raw,
    history_dates = full_dates,
    forecast_obj = future_forecast,
    future_dates = future_dates,
    title = paste("06 | ETS full-series future forecast:", best_model_name),
    subtitle = paste(series_name, "| Horizon:", future_horizon),
    y_label = original_value_label
  )
  print(future_plot_original)
  save_series_plot(future_plot_original, "06_ets_cross_validation_plot_05_original")
}
