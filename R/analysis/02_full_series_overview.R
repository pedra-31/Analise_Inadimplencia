# ============================================================
# 1. FULL SERIES AND TRAIN/TEST SPLIT VISUALIZATION
# ============================================================

# ------------------------------------------------------------
# 1.1. Full series plot (original and Box-Cox scales)
# ------------------------------------------------------------

full_plot_original <- plot_dated_series(
  values = full_series_raw,
  dates = full_dates,
  title = paste("02 | Full series (original scale) —", series_name),
  y_label = original_value_label
)
print(full_plot_original)
save_series_plot(full_plot_original, "02_full_series_overview_plot_01_original")

if (is_boxcox_applied) {
  full_plot_boxcox <- plot_dated_series(
    values = full_series_boxcox,
    dates = full_dates,
    title = paste("02 | Full series (Box-Cox scale) —", series_name),
    subtitle = sprintf("Training-estimated lambda = %.4g", boxcox_lambda),
    y_label = modeling_value_label
  )
  print(full_plot_boxcox)
  save_series_plot(full_plot_boxcox, "02_full_series_overview_plot_01_boxcox")
}

# ------------------------------------------------------------
# 1.2. Train and final test split plot (original and Box-Cox scales)
# ------------------------------------------------------------

split_plot_original <- plot_dated_split(
  train_values = train_series_raw,
  train_dates = train_dates,
  test_values = test_series_raw,
  test_dates = test_dates,
  title = paste("02 | Train/test split (original scale) —", series_name),
  subtitle = paste("Final test holdout:", test_size, "observations"),
  y_label = original_value_label,
  train_label = "Training",
  test_label = "Final test"
)
print(split_plot_original)
save_series_plot(split_plot_original, "02_full_series_overview_plot_02_original")

if (is_boxcox_applied) {
  split_plot_boxcox <- plot_dated_split(
    train_values = train_series_boxcox,
    train_dates = train_dates,
    test_values = test_series_boxcox,
    test_dates = test_dates,
    title = paste("02 | Train/test split (Box-Cox scale) —", series_name),
    subtitle = paste("Final test holdout:", test_size, "observations"),
    y_label = modeling_value_label,
    train_label = "Training (Box-Cox)",
    test_label = "Final test (Box-Cox)"
  )
  print(split_plot_boxcox)
  save_series_plot(split_plot_boxcox, "02_full_series_overview_plot_02_boxcox")
}

# ============================================================
# 2. DESCRIPTIVE STATISTICS AND VALUE DISTRIBUTION
# ============================================================

# ------------------------------------------------------------
# 2.1. Full series summary statistics
# ------------------------------------------------------------

full_series_summary <- summary(full_series_raw)
print(full_series_summary)
save_stage_text(capture.output(print(full_series_summary)), 2, "full_series_summary")

compute_descriptive_row <- function(series_obj, scale_label) {
  values <- as.numeric(series_obj)
  data.frame(
    scale = scale_label,
    mean = mean(values),
    median = median(values),
    sd = sd(values),
    min = min(values),
    max = max(values),
    q1 = unname(quantile(values, 0.25)),
    q3 = unname(quantile(values, 0.75)),
    stringsAsFactors = FALSE
  )
}

descriptive_statistics <- compute_descriptive_row(full_series_raw, "original")
if (is_boxcox_applied) {
  descriptive_statistics <- rbind(
    descriptive_statistics,
    compute_descriptive_row(full_series_boxcox, "boxcox")
  )
}

print(descriptive_statistics)
save_stage_table(descriptive_statistics, 2, "descriptive_statistics")

# ------------------------------------------------------------
# 2.2. Value distribution histogram (original and Box-Cox scales)
# ------------------------------------------------------------

hist_plot_original <- ggplot(
  data.frame(value = as.numeric(full_series_raw)),
  aes(x = value)
) +
  geom_histogram(bins = 25) +
  labs(
    title = paste("02 | Value distribution (original scale) —", series_name),
    x = original_value_label,
    y = "Count"
  ) +
  theme_minimal()
print(hist_plot_original)
save_series_plot(hist_plot_original, "02_full_series_overview_plot_03_original")

if (is_boxcox_applied) {
  hist_plot_boxcox <- ggplot(
    data.frame(value = as.numeric(full_series_boxcox)),
    aes(x = value)
  ) +
    geom_histogram(bins = 25) +
    labs(
      title = paste("02 | Value distribution (Box-Cox scale) —", series_name),
      x = modeling_value_label,
      y = "Count"
    ) +
    theme_minimal()
  print(hist_plot_boxcox)
  save_series_plot(hist_plot_boxcox, "02_full_series_overview_plot_03_boxcox")
}

# ============================================================
# 3. SEASONAL BEHAVIOR AND STL DECOMPOSITION
# ============================================================

# ------------------------------------------------------------
# 3.1. Calendar-aware seasonal cycle plot
# ------------------------------------------------------------

season_plot_original <- plot_seasonal_cycle(
  values = full_series_raw,
  dates = full_dates,
  seasonal_frequency = seasonal_frequency,
  date_granularity = date_granularity,
  title = paste("02 | Seasonal behavior (original scale) —", series_name),
  y_label = original_value_label
)
print(season_plot_original)
save_series_plot(season_plot_original, "02_full_series_overview_plot_04_original")

if (is_boxcox_applied) {
  season_plot_boxcox <- plot_seasonal_cycle(
    values = full_series_boxcox,
    dates = full_dates,
    seasonal_frequency = seasonal_frequency,
    date_granularity = date_granularity,
    title = paste("02 | Seasonal behavior (Box-Cox scale) —", series_name),
    y_label = modeling_value_label
  )
  print(season_plot_boxcox)
  save_series_plot(season_plot_boxcox, "02_full_series_overview_plot_04_boxcox")
}

# ------------------------------------------------------------
# 3.2. Dated STL decomposition of the full series
# ------------------------------------------------------------

stl_original <- stl(full_series_raw, s.window = "periodic")
stl_plot_original <- plot_dated_stl(
  stl_obj = stl_original,
  dates = full_dates,
  title = paste("02 | STL decomposition (original scale) —", series_name),
  subtitle = paste("Seasonal period:", seasonal_frequency)
)
print(stl_plot_original)
save_series_plot(stl_plot_original, "02_full_series_overview_plot_05_original")

if (is_boxcox_applied) {
  stl_boxcox <- stl(full_series_boxcox, s.window = "periodic")
  stl_plot_boxcox <- plot_dated_stl(
    stl_obj = stl_boxcox,
    dates = full_dates,
    title = paste("02 | STL decomposition (Box-Cox scale) —", series_name),
    subtitle = paste("Seasonal period:", seasonal_frequency)
  )
  print(stl_plot_boxcox)
  save_series_plot(stl_plot_boxcox, "02_full_series_overview_plot_05_boxcox")
}
