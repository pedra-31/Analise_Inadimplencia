# ============================================================
# 1. TRAINING SERIES REMAINDER, AUTOCORRELATION, AND STATIONARITY
# ============================================================

# ------------------------------------------------------------
# 1.1. Training STL irregular remainder diagnostics (post-Box-Cox)
# ------------------------------------------------------------

# All diagnostics in Stage 03 run strictly on train_series (already Box-Cox
# transformed when is_boxcox_applied == TRUE), matching the exact variance-stabilized
# training series on which arima_d_order, seasonal_d_order, and sarima_d_order are selected.
if (frequency(train_series) >= 2L && length(train_series) >= 2L * frequency(train_series)) {
  train_stl <- stl(train_series, s.window = "periodic")
  # forecast::remainder() extracts the irregular residual component from STL.
  train_stl_remainder <- forecast::remainder(train_stl)

  remainder_plot <- plot_dated_series(
    values = train_stl_remainder,
    dates = train_dates,
    title = paste("03 | Training STL irregular remainder —", series_name),
    y_label = "STL remainder",
    zero_hline = TRUE
  )
  print(remainder_plot)
  save_series_plot(remainder_plot, "03_stationarity_and_differencing_plot_01")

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
train_diff_1_dates <- tail(train_dates, length(train_diff_1))

diff_1_plot <- plot_dated_series(
  values = train_diff_1,
  dates = train_diff_1_dates,
  title = paste("03 | Differenced training series (d = 1) —", series_name),
  y_label = modeling_value_label,
  zero_hline = TRUE
)
print(diff_1_plot)
save_series_plot(diff_1_plot, "03_stationarity_and_differencing_plot_05")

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
train_diff_2_dates <- tail(train_dates, length(train_diff_2))

diff_2_plot <- plot_dated_series(
  values = train_diff_2,
  dates = train_diff_2_dates,
  title = paste("03 | Differenced training series (d = 2) —", series_name),
  y_label = modeling_value_label,
  zero_hline = TRUE
)
print(diff_2_plot)
save_series_plot(diff_2_plot, "03_stationarity_and_differencing_plot_08")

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
# 3.2. Second difference stationarity tests (ADF and KPSS)
# ------------------------------------------------------------

adf_train_diff_2 <- adf.test(train_diff_2)
kpss_train_diff_2 <- kpss.test(train_diff_2)
print(adf_train_diff_2)
print(kpss_train_diff_2)

stationarity_rows <- list(
  test_result_row("ADF - training series (level)", adf_train_level),
  test_result_row("KPSS - training series (level)", kpss_train_level),
  test_result_row("ADF - training first difference (d = 1)", adf_train_diff_1),
  test_result_row("KPSS - training first difference (d = 1)", kpss_train_diff_1),
  test_result_row("ADF - training second difference (d = 2)", adf_train_diff_2),
  test_result_row("KPSS - training second difference (d = 2)", kpss_train_diff_2)
)

# ============================================================
# 4. SEASONALLY DIFFERENCED TRAINING SERIES FOR SARIMA
# ============================================================

# ------------------------------------------------------------
# 4.1. Seasonal difference (D = 1, lag = seasonal_frequency) diagnostics
# ------------------------------------------------------------

# Inspect the seasonally differenced post-Box-Cox training series used to
# determine whether SARIMA still needs an additional non-seasonal d > 0.
if (seasonal_frequency >= 2L && length(train_series) > seasonal_frequency + 4L) {
  train_seasonal_diff_1 <- diff(train_series, lag = seasonal_frequency, differences = 1)
  train_seasonal_diff_1_dates <- tail(train_dates, length(train_seasonal_diff_1))

  seasonal_diff_plot <- plot_dated_series(
    values = train_seasonal_diff_1,
    dates = train_seasonal_diff_1_dates,
    title = sprintf(
      "03 | Seasonally differenced training series (D = 1, lag = %d) — %s",
      seasonal_frequency, series_name
    ),
    y_label = modeling_value_label,
    zero_hline = TRUE
  )
  print(seasonal_diff_plot)
  save_series_plot(seasonal_diff_plot, "03_stationarity_and_differencing_plot_11")

  ggAcf(train_seasonal_diff_1) +
    labs(
      title = sprintf(
        "03 | Training ACF after seasonal difference (D = 1, lag = %d) — %s",
        seasonal_frequency, series_name
      ),
      x = "Lag",
      y = "Autocorrelation"
    ) +
    theme_minimal()
  save_last_series_plot("03_stationarity_and_differencing_plot_12")

  ggPacf(train_seasonal_diff_1) +
    labs(
      title = sprintf(
        "03 | Training PACF after seasonal difference (D = 1, lag = %d) — %s",
        seasonal_frequency, series_name
      ),
      x = "Lag",
      y = "Partial autocorrelation"
    ) +
    theme_minimal()
  save_last_series_plot("03_stationarity_and_differencing_plot_13")

  adf_seasonal_diff_1 <- adf.test(train_seasonal_diff_1)
  kpss_seasonal_diff_1 <- kpss.test(train_seasonal_diff_1)
  print(adf_seasonal_diff_1)
  print(kpss_seasonal_diff_1)

  stationarity_rows <- c(
    stationarity_rows,
    list(
      test_result_row(
        sprintf("ADF - training seasonal difference (D = 1, lag = %d)", seasonal_frequency),
        adf_seasonal_diff_1
      ),
      test_result_row(
        sprintf("KPSS - training seasonal difference (D = 1, lag = %d)", seasonal_frequency),
        kpss_seasonal_diff_1
      )
    )
  )
}

stationarity_test_summary <- do.call(rbind, stationarity_rows)
save_stage_table(stationarity_test_summary, 3, "stationarity_and_differencing_tests")
