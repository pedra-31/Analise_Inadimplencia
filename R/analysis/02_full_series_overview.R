# ============================================================
# 1. FULL SERIES AND TRAIN/TEST SPLIT VISUALIZATION
# ============================================================

# ------------------------------------------------------------
# 1.1. Full series plot (original and Box-Cox scales)
# ------------------------------------------------------------

full_plot_original <- autoplot(full_series_raw) +
  labs(
    title = paste("02 | Full series (original scale) —", series_name),
    x = "Time",
    y = original_value_label
  ) +
  theme_minimal()
print(full_plot_original)
save_series_plot(full_plot_original, "02_full_series_overview_plot_01_original")

if (is_boxcox_applied) {
  full_plot_boxcox <- autoplot(full_series_boxcox) +
    labs(
      title = paste("02 | Full series (Box-Cox scale) —", series_name),
      subtitle = sprintf("Training-estimated lambda = %.4g", boxcox_lambda),
      x = "Time",
      y = modeling_value_label
    ) +
    theme_minimal()
  print(full_plot_boxcox)
  save_series_plot(full_plot_boxcox, "02_full_series_overview_plot_01_boxcox")
}

# ------------------------------------------------------------
# 1.2. Train and final test split plot (original and Box-Cox scales)
# ------------------------------------------------------------

split_plot_original <- autoplot(full_series_raw, series = series_name) +
  autolayer(train_series_raw, series = "Training") +
  autolayer(test_series_raw, series = "Final test") +
  labs(
    title = paste("02 | Train/test split (original scale) —", series_name),
    subtitle = paste("Final test holdout:", test_size, "observations"),
    x = "Time",
    y = original_value_label,
    colour = NULL
  ) +
  theme_minimal()
print(split_plot_original)
save_series_plot(split_plot_original, "02_full_series_overview_plot_02_original")

if (is_boxcox_applied) {
  split_plot_boxcox <- autoplot(full_series_boxcox, series = series_name) +
    autolayer(train_series_boxcox, series = "Training (Box-Cox)") +
    autolayer(test_series_boxcox, series = "Final test (Box-Cox)") +
    labs(
      title = paste("02 | Train/test split (Box-Cox scale) —", series_name),
      subtitle = paste("Final test holdout:", test_size, "observations"),
      x = "Time",
      y = modeling_value_label,
      colour = NULL
    ) +
    theme_minimal()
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
# 3.1. Seasonal cycle plot
# ------------------------------------------------------------

season_plot_original <- ggseasonplot(
  full_series_raw,
  year.labels = TRUE,
  year.labels.left = TRUE
) +
  labs(
    title = paste("02 | Seasonal behavior (original scale) —", series_name),
    x = "Cycle position",
    y = original_value_label
  ) +
  theme_minimal()
print(season_plot_original)
save_series_plot(season_plot_original, "02_full_series_overview_plot_04_original")

if (is_boxcox_applied) {
  season_plot_boxcox <- ggseasonplot(
    full_series_boxcox,
    year.labels = TRUE,
    year.labels.left = TRUE
  ) +
    labs(
      title = paste("02 | Seasonal behavior (Box-Cox scale) —", series_name),
      x = "Cycle position",
      y = modeling_value_label
    ) +
    theme_minimal()
  print(season_plot_boxcox)
  save_series_plot(season_plot_boxcox, "02_full_series_overview_plot_04_boxcox")
}

# ------------------------------------------------------------
# 3.2. STL decomposition of the full series
# ------------------------------------------------------------

stl_original <- stl(full_series_raw, s.window = "periodic")
stl_plot_original <- autoplot(stl_original) +
  labs(
    title = paste("02 | STL decomposition (original scale) —", series_name)
  ) +
  theme_minimal()
print(stl_plot_original)
save_series_plot(stl_plot_original, "02_full_series_overview_plot_05_original")

if (is_boxcox_applied) {
  stl_boxcox <- stl(full_series_boxcox, s.window = "periodic")
  stl_plot_boxcox <- autoplot(stl_boxcox) +
    labs(
      title = paste("02 | STL decomposition (Box-Cox scale) —", series_name)
    ) +
    theme_minimal()
  print(stl_plot_boxcox)
  save_series_plot(stl_plot_boxcox, "02_full_series_overview_plot_05_boxcox")
}
