# ============================================================
# 1. SARIMA GRID SEARCH ON TRAINING DATA
# ============================================================

# ------------------------------------------------------------
# 1.1. Fit candidate SARIMA(p, d, q)(P, D, Q)[s] models
# ------------------------------------------------------------

# sarima_d_order is estimated post-Box-Cox AFTER applying seasonal_d_order (D)
# seasonal differences at lag = seasonal_frequency to prevent over-differencing.
sarima_d <- sarima_d_order
sarima_period <- seasonal_frequency

sarima_orders <- expand.grid(
  p = 0:2,
  q = 0:2,
  seasonal_p = 0:1,
  seasonal_d = seasonal_d_order,
  seasonal_q = 0:1,
  seasonal_period = sarima_period
)

sarima_orders$model <- with(
  sarima_orders,
  sprintf(
    "SARIMA(%d,%d,%d)(%d,%d,%d)[%d]",
    p, sarima_d, q, seasonal_p, seasonal_d, seasonal_q, seasonal_period
  )
)

fit_sarima_grid_candidate <- function(p_order, q_order, sp_order, sd_order, sq_order, period) {
  tryCatch(
    forecast::Arima(
      train_series,
      order = c(p_order, sarima_d, q_order),
      seasonal = list(order = c(sp_order, sd_order, sq_order), period = period),
      include.drift = FALSE,
      method = "ML"
    ),
    error = function(err) NULL
  )
}

candidate_models <- setNames(
  lapply(seq_len(nrow(sarima_orders)), function(row_idx) {
    fit_sarima_grid_candidate(
      sarima_orders$p[row_idx],
      sarima_orders$q[row_idx],
      sarima_orders$seasonal_p[row_idx],
      sarima_orders$seasonal_d[row_idx],
      sarima_orders$seasonal_q[row_idx],
      sarima_orders$seasonal_period[row_idx]
    )
  }),
  sarima_orders$model
)

candidate_models <- candidate_models[!vapply(candidate_models, is.null, logical(1))]
if (!length(candidate_models)) {
  stop("No candidate SARIMA model from the search grid converged.")
}

# ------------------------------------------------------------
# 1.2. Compare converged SARIMA candidates by training AIC and BIC
# ------------------------------------------------------------

aic_ranking <- bind_rows(lapply(names(candidate_models), function(model_name) {
  fitted_model <- candidate_models[[model_name]]
  data.frame(
    model = model_name,
    aic = AIC(fitted_model),
    bic = BIC(fitted_model),
    stringsAsFactors = FALSE
  )
})) |>
  arrange(aic)

save_stage_table(aic_ranking, 9, "sarima_aic_comparison")

# ============================================================
# 2. TRAINING HOLDOUT REFINEMENT AND SHORTLISTING
# ============================================================

# ------------------------------------------------------------
# 2.1. Refine top AIC candidates across internal training holdouts
# ------------------------------------------------------------

sarima_shortlist <- sarima_orders[
  match(head(aic_ranking$model, pre_cv_model_count), sarima_orders$model),
]
sarima_shortlist$d <- sarima_d

sarima_holdout_results <- do.call(rbind, lapply(seq_len(nrow(sarima_shortlist)), function(row_idx) {
  spec <- sarima_shortlist[row_idx, ]
  do.call(rbind, lapply(holdout_candidate_sizes, function(internal_holdout_size) {
    fit_length <- train_size - internal_holdout_size
    subtrain_slice <- train_series[seq_len(fit_length)]
    subval_slice <- train_series[(fit_length + 1L):train_size]

    subfit <- tryCatch(
      forecast::Arima(
        subtrain_slice,
        order = c(spec$p, spec$d, spec$q),
        seasonal = list(
          order = c(spec$seasonal_p, spec$seasonal_d, spec$seasonal_q),
          period = spec$seasonal_period
        ),
        include.drift = FALSE,
        method = "ML"
      ),
      error = function(err) NULL
    )
    if (is.null(subfit)) {
      return(NULL)
    }

    subforecast <- forecast::forecast(subfit, h = internal_holdout_size)
    data.frame(
      model = spec$model,
      holdout_size = internal_holdout_size,
      rmse = sqrt(mean((as.numeric(subval_slice) - as.numeric(subforecast$mean))^2)),
      stringsAsFactors = FALSE
    )
  }))
}))

sarima_holdout_ranking <- aggregate(rmse ~ model, sarima_holdout_results, mean)
sarima_holdout_ranking <- sarima_holdout_ranking[order(sarima_holdout_ranking$rmse), ]

sarima_shortlist <- merge(sarima_shortlist, sarima_holdout_ranking, by = "model")
sarima_shortlist <- sarima_shortlist[order(sarima_shortlist$rmse), ]
sarima_shortlist <- head(sarima_shortlist, cv_model_count)
rownames(sarima_shortlist) <- NULL

write.csv(
  sarima_holdout_results,
  series_output_path("sarima_holdout_size_analysis.csv"),
  row.names = FALSE
)
write.csv(
  sarima_shortlist,
  series_output_path("sarima_shortlist.csv"),
  row.names = FALSE
)
save_stage_table(sarima_shortlist, 9, "sarima_shortlist")

# ============================================================
# 3. INITIAL PRE-CV BEST CANDIDATE PREVIEW AND DIAGNOSTICS
# ============================================================

# ------------------------------------------------------------
# 3.1. Evaluate top shortlisted SARIMA candidate and plot dual scales
# ------------------------------------------------------------

best_model_name <- sarima_shortlist$model[1L]
best_model <- candidate_models[[best_model_name]]
test_forecast <- forecast::forecast(best_model, h = test_size)

test_errors <- as.numeric(test_series) - as.numeric(test_forecast$mean)
best_test_rmse <- sqrt(mean(test_errors^2))
cat("Pre-CV SARIMA test RMSE (modeling scale):", best_test_rmse, "\n")

best_model_summary <- summary(best_model)
print(best_model_summary)
save_stage_text(capture.output(print(best_model_summary)), 9, "summary_best_sarima_pre_cv")

save_stage_table(
  data.frame(
    model = best_model_name,
    test_rmse = best_test_rmse,
    aic = AIC(best_model),
    bic = BIC(best_model),
    stringsAsFactors = FALSE
  ),
  9,
  "best_sarima_pre_cv_metrics"
)

if (is_boxcox_applied) {
  test_plot_boxcox <- plot_dated_holdout_forecast(
    train_values = train_series_boxcox,
    train_dates = train_dates,
    test_values = test_series_boxcox,
    test_dates = test_dates,
    forecast_obj = test_forecast,
    model_label = best_model_name,
    title = paste("09 | SARIMA pre-CV top candidate (Box-Cox scale):", best_model_name),
    subtitle = paste("Series:", series_name, "| Final test:", test_size, "observations"),
    y_label = modeling_value_label,
    train_label = "Training (Box-Cox)",
    test_label = "Observed test (Box-Cox)",
    show_intervals = TRUE
  )
  print(test_plot_boxcox)
  save_series_plot(test_plot_boxcox, "09_sarima_analysis_plot_01_boxcox")

  test_forecast_original <- invert_boxcox_forecast(test_forecast, boxcox_lambda)
  test_plot_original <- plot_dated_holdout_forecast(
    train_values = train_series_raw,
    train_dates = train_dates,
    test_values = test_series_raw,
    test_dates = test_dates,
    forecast_obj = test_forecast_original,
    model_label = best_model_name,
    title = paste("09 | SARIMA pre-CV top candidate (original scale):", best_model_name),
    subtitle = paste("Series:", series_name, "| Final test:", test_size, "observations"),
    y_label = original_value_label,
    test_label = "Observed test",
    show_intervals = TRUE
  )
  print(test_plot_original)
  save_series_plot(test_plot_original, "09_sarima_analysis_plot_01_original")
} else {
  test_plot_original <- plot_dated_holdout_forecast(
    train_values = train_series_raw,
    train_dates = train_dates,
    test_values = test_series_raw,
    test_dates = test_dates,
    forecast_obj = test_forecast,
    model_label = best_model_name,
    title = paste("09 | SARIMA pre-CV top candidate:", best_model_name),
    subtitle = paste("Series:", series_name, "| Final test:", test_size, "observations"),
    y_label = original_value_label,
    test_label = "Observed test",
    show_intervals = TRUE
  )
  print(test_plot_original)
  save_series_plot(test_plot_original, "09_sarima_analysis_plot_01_original")
}

# ------------------------------------------------------------
# 3.2. Residual diagnostics of the pre-CV shortlisted SARIMA model
# ------------------------------------------------------------

model_residuals <- residuals(best_model)

residual_diagnostics <- capture.output(checkresiduals(best_model))
cat(residual_diagnostics, sep = "\n")
save_stage_text(residual_diagnostics, 9, "sarima_pre_cv_residual_diagnostics")
save_last_base_plot("09_sarima_analysis_base_checkresiduals_01")

residual_plot <- plot_dated_series(
  values = model_residuals,
  dates = train_dates,
  title = paste("09 | SARIMA pre-CV residuals:", best_model_name),
  subtitle = series_name,
  y_label = "Residual",
  zero_hline = TRUE
)
print(residual_plot)
save_series_plot(residual_plot, "09_sarima_analysis_plot_02")

acf(
  as.numeric(model_residuals),
  lag.max = min(36L, length(model_residuals) - 1L),
  main = paste("09 | SARIMA pre-CV residual ACF:", best_model_name)
)
save_last_base_plot("09_sarima_analysis_base_acf_01")

valid_residuals <- as.numeric(na.omit(model_residuals))
if (length(valid_residuals) >= 3L && length(valid_residuals) <= 5000L) {
  shapiro_test <- shapiro.test(valid_residuals)
  print(shapiro_test)
  normality_result <- test_result_row("Shapiro-Wilk - pre-CV SARIMA residuals", shapiro_test)
} else {
  skip_reason <- "Skipped: requires between 3 and 5000 valid residuals."
  message("Shapiro-Wilk test ", skip_reason)
  normality_result <- test_result_row(
    "Shapiro-Wilk - pre-CV SARIMA residuals",
    skip_reason = skip_reason
  )
}
save_stage_table(normality_result, 9, "sarima_pre_cv_residual_normality")

qqnorm(valid_residuals, main = paste("09 | SARIMA residual Q-Q plot:", best_model_name))
qqline(valid_residuals, col = "red")
save_last_base_plot("09_sarima_analysis_base_qqline_02")

cat("Pre-CV SARIMA AIC:", AIC(best_model), "\n")
cat("Pre-CV SARIMA BIC:", BIC(best_model), "\n")
