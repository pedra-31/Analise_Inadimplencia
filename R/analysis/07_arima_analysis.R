# ============================================================
# 1. ARIMA GRID SEARCH ON TRAINING DATA
# ============================================================

# ------------------------------------------------------------
# 1.1. Fit candidate non-seasonal ARIMA(p, d, q) models via ML
# ------------------------------------------------------------

# arima_d_order is estimated post-Box-Cox directly on train_series (where D = 0).
arima_d <- arima_d_order
arima_orders <- expand.grid(p = 0:3, q = 0:3)
arima_orders$model <- with(
  arima_orders,
  sprintf("ARIMA(%d,%d,%d)", p, arima_d, q)
)

fit_arima_grid_candidate <- function(p_order, q_order) {
  tryCatch(
    forecast::Arima(
      train_series,
      order = c(p_order, arima_d, q_order),
      seasonal = c(0L, 0L, 0L),
      include.drift = FALSE,
      method = "ML"
    ),
    error = function(err) NULL
  )
}

candidate_models <- setNames(
  lapply(seq_len(nrow(arima_orders)), function(row_idx) {
    fit_arima_grid_candidate(arima_orders$p[row_idx], arima_orders$q[row_idx])
  }),
  arima_orders$model
)

candidate_models <- candidate_models[!vapply(candidate_models, is.null, logical(1))]
if (!length(candidate_models)) {
  stop("No candidate ARIMA model from the search grid converged.")
}

# ------------------------------------------------------------
# 1.2. Compare converged ARIMA candidates by training AIC and BIC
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

print(aic_ranking)
save_stage_table(aic_ranking, 7, "arima_aic_comparison")

# ============================================================
# 2. TRAINING HOLDOUT REFINEMENT AND SHORTLISTING
# ============================================================

# ------------------------------------------------------------
# 2.1. Refine top AIC candidates across internal training holdouts
# ------------------------------------------------------------

arima_shortlist <- arima_orders[
  match(head(aic_ranking$model, pre_cv_model_count), arima_orders$model),
  c("model", "p", "q")
]
arima_shortlist$d <- arima_d

arima_holdout_results <- do.call(rbind, lapply(seq_len(nrow(arima_shortlist)), function(row_idx) {
  spec <- arima_shortlist[row_idx, ]
  do.call(rbind, lapply(holdout_candidate_sizes, function(internal_holdout_size) {
    fit_length <- train_size - internal_holdout_size
    subtrain_slice <- train_series[seq_len(fit_length)]
    subval_slice <- train_series[(fit_length + 1L):train_size]

    subfit <- tryCatch(
      forecast::Arima(
        subtrain_slice,
        order = c(spec$p, spec$d, spec$q),
        seasonal = c(0L, 0L, 0L),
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

arima_holdout_ranking <- aggregate(rmse ~ model, arima_holdout_results, mean)
arima_holdout_ranking <- arima_holdout_ranking[order(arima_holdout_ranking$rmse), ]

arima_shortlist <- merge(arima_shortlist, arima_holdout_ranking, by = "model")
arima_shortlist <- arima_shortlist[order(arima_shortlist$rmse), ]
arima_shortlist <- head(arima_shortlist, cv_model_count)
rownames(arima_shortlist) <- NULL

write.csv(
  arima_holdout_results,
  series_output_path("arima_holdout_size_analysis.csv"),
  row.names = FALSE
)
write.csv(
  arima_shortlist,
  series_output_path("arima_shortlist.csv"),
  row.names = FALSE
)
save_stage_table(arima_shortlist, 7, "arima_shortlist")

# ============================================================
# 3. INITIAL PRE-CV BEST CANDIDATE PREVIEW
# ============================================================

# ------------------------------------------------------------
# 3.1. Inspect top shortlisted ARIMA candidate and dated dual-scale forecast
# ------------------------------------------------------------

best_model_name <- arima_shortlist$model[1L]
best_model <- candidate_models[[best_model_name]]
test_forecast <- forecast::forecast(best_model, h = test_size)

best_model_summary <- summary(best_model)
print(best_model_summary)
save_stage_text(capture.output(print(best_model_summary)), 7, "summary_best_arima_pre_cv")

if (is_boxcox_applied) {
  test_plot_boxcox <- plot_dated_holdout_forecast(
    train_values = train_series_boxcox,
    train_dates = train_dates,
    test_values = test_series_boxcox,
    test_dates = test_dates,
    forecast_obj = test_forecast,
    model_label = best_model_name,
    title = paste("07 | ARIMA pre-CV top candidate (Box-Cox scale):", best_model_name),
    subtitle = paste("Final test:", test_size, "observations"),
    y_label = modeling_value_label,
    train_label = "Training (Box-Cox)",
    test_label = "Final test (Box-Cox)",
    show_intervals = TRUE
  )
  print(test_plot_boxcox)
  save_series_plot(test_plot_boxcox, "07_arima_analysis_plot_01_boxcox")

  test_forecast_original <- invert_boxcox_forecast(test_forecast, boxcox_lambda)
  test_plot_original <- plot_dated_holdout_forecast(
    train_values = train_series_raw,
    train_dates = train_dates,
    test_values = test_series_raw,
    test_dates = test_dates,
    forecast_obj = test_forecast_original,
    model_label = best_model_name,
    title = paste("07 | ARIMA pre-CV top candidate (original scale):", best_model_name),
    subtitle = paste("Final test:", test_size, "observations"),
    y_label = original_value_label,
    show_intervals = TRUE
  )
  print(test_plot_original)
  save_series_plot(test_plot_original, "07_arima_analysis_plot_01_original")
} else {
  test_plot_original <- plot_dated_holdout_forecast(
    train_values = train_series_raw,
    train_dates = train_dates,
    test_values = test_series_raw,
    test_dates = test_dates,
    forecast_obj = test_forecast,
    model_label = best_model_name,
    title = paste("07 | ARIMA pre-CV top candidate:", best_model_name),
    subtitle = paste("Final test:", test_size, "observations"),
    y_label = original_value_label,
    show_intervals = TRUE
  )
  print(test_plot_original)
  save_series_plot(test_plot_original, "07_arima_analysis_plot_01_original")
}
