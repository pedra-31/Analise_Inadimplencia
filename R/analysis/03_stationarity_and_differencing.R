# ============================================================
# 1. TRAINING SERIES REMAINDER, AUTOCORRELATION, AND STATIONARITY
# ============================================================

# ------------------------------------------------------------
# 1.1. Training STL irregular remainder diagnostics
# ------------------------------------------------------------

# Inspect irregular fluctuations strictly on train_series so holdout test
# observations never influence autocorrelation or differencing diagnostics.
if (frequency(train_series) >= 2L && length(train_series) >= 2L * frequency(train_series)) {
  train_stl <- stl(train_series, s.window = "periodic")
  # forecast::remainder() extracts the irregular residual component from STL.
  train_stl_remainder <- forecast::remainder(train_stl)

  autoplot(train_stl_remainder) +
    labs(
      title = paste("03 | Training STL irregular remainder —", series_name),
      x = "Time",
      y = "STL remainder"
    ) +
    theme_minimal()
  save_last_series_plot("03_stationarity_and_differencing_plot_01")

  ggAcf(train_stl_remainder) +
    labs(
      title = paste("03 | ACF of training STL remainder —", series_name),
      x = "Lag",
      y = "Autocorrelation"
    ) +
    theme_minimal()
  save_last_series_plot("03_stationarity_and_differencing_plot_02")
}

# ------------------------------------------------------------
# 1.2. Training series ACF and PACF
# ------------------------------------------------------------

ggAcf(train_series) +
  labs(
    title = paste("03 | Training series ACF —", series_name),
    x = "Lag",
    y = "Autocorrelation"
  ) +
  theme_minimal()
save_last_series_plot("03_stationarity_and_differencing_plot_03")

ggPacf(train_series) +
  labs(
    title = paste("03 | Training series PACF —", series_name),
    x = "Lag",
    y = "Partial autocorrelation"
  ) +
  theme_minimal()
save_last_series_plot("03_stationarity_and_differencing_plot_04")

# ------------------------------------------------------------
# 1.3. Stationarity tests on the training series (ADF and KPSS)
# ------------------------------------------------------------

adf_train_level <- adf.test(train_series)
kpss_train_level <- kpss.test(train_series)
print(adf_train_level)
print(kpss_train_level)

# ============================================================
# 2. FIRST-ORDER DIFFERENCED TRAINING SERIES
# ============================================================

# ------------------------------------------------------------
# 2.1. First difference plot, ACF, and PACF
# ------------------------------------------------------------

train_diff_1 <- diff(train_series, differences = 1)

autoplot(train_diff_1) +
  labs(
    title = paste("03 | Differenced training series (d = 1) —", series_name),
    x = "Time",
    y = modeling_value_label
  ) +
  theme_minimal()
save_last_series_plot("03_stationarity_and_differencing_plot_05")

ggAcf(train_diff_1) +
  labs(
    title = paste("03 | Training ACF after first difference (d = 1) —", series_name),
    x = "Lag",
    y = "Autocorrelation"
  ) +
  theme_minimal()
save_last_series_plot("03_stationarity_and_differencing_plot_06")

ggPacf(train_diff_1) +
  labs(
    title = paste("03 | Training PACF after first difference (d = 1) —", series_name),
    x = "Lag",
    y = "Partial autocorrelation"
  ) +
  theme_minimal()
save_last_series_plot("03_stationarity_and_differencing_plot_07")

# ------------------------------------------------------------
# 2.2. First difference stationarity tests (ADF and KPSS)
# ------------------------------------------------------------

adf_train_diff_1 <- adf.test(train_diff_1)
kpss_train_diff_1 <- kpss.test(train_diff_1)
print(adf_train_diff_1)
print(kpss_train_diff_1)

# ============================================================
# 3. SECOND-ORDER DIFFERENCED TRAINING SERIES
# ============================================================

# ------------------------------------------------------------
# 3.1. Second difference plot, ACF, and PACF
# ------------------------------------------------------------

train_diff_2 <- diff(train_series, differences = 2)

autoplot(train_diff_2) +
  labs(
    title = paste("03 | Differenced training series (d = 2) —", series_name),
    x = "Time",
    y = modeling_value_label
  ) +
  theme_minimal()
save_last_series_plot("03_stationarity_and_differencing_plot_08")

ggAcf(train_diff_2) +
  labs(
    title = paste("03 | Training ACF after second difference (d = 2) —", series_name),
    x = "Lag",
    y = "Autocorrelation"
  ) +
  theme_minimal()
save_last_series_plot("03_stationarity_and_differencing_plot_09")

ggPacf(train_diff_2) +
  labs(
    title = paste("03 | Training PACF after second difference (d = 2) —", series_name),
    x = "Lag",
    y = "Partial autocorrelation"
  ) +
  theme_minimal()
save_last_series_plot("03_stationarity_and_differencing_plot_10")

# ------------------------------------------------------------
# 3.2. Second difference stationarity tests and consolidated table
# ------------------------------------------------------------

adf_train_diff_2 <- adf.test(train_diff_2)
kpss_train_diff_2 <- kpss.test(train_diff_2)
print(adf_train_diff_2)
print(kpss_train_diff_2)

stationarity_test_summary <- do.call(rbind, list(
  test_result_row("ADF - training series (level)", adf_train_level),
  test_result_row("KPSS - training series (level)", kpss_train_level),
  test_result_row("ADF - training first difference (d = 1)", adf_train_diff_1),
  test_result_row("KPSS - training first difference (d = 1)", kpss_train_diff_1),
  test_result_row("ADF - training second difference (d = 2)", adf_train_diff_2),
  test_result_row("KPSS - training second difference (d = 2)", kpss_train_diff_2)
))

save_stage_table(stationarity_test_summary, 3, "stationarity_and_differencing_tests")
