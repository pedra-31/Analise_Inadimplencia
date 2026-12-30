# ============================================================
# 1. TIME-AXIS SCALING AND BASIC SERIES PLOTS
# ============================================================

# ------------------------------------------------------------
# 1.1. Shared calendar/index x-axis scale helper
# ------------------------------------------------------------

resolve_time_axis_label <- function(time_index) {
  if (inherits(time_index, "Date")) {
    "Date"
  } else {
    "Observation index"
  }
}

apply_time_axis_scale <- function(plot_obj, time_index) {
  if (inherits(time_index, "Date")) {
    plot_obj + ggplot2::scale_x_date()
  } else {
    plot_obj + ggplot2::scale_x_continuous()
  }
}

# ------------------------------------------------------------
# 1.2. Single time-series and residual line plot
# ------------------------------------------------------------

plot_dated_series <- function(values,
                              dates,
                              title,
                              y_label,
                              subtitle = NULL,
                              zero_hline = FALSE,
                              line_color = "#1f2937") {
  numeric_values <- as.numeric(values)
  if (length(numeric_values) != length(dates)) {
    stop(
      "Length mismatch in plot_dated_series(): values (",
      length(numeric_values), ") vs dates (", length(dates), ")."
    )
  }

  plot_data <- data.frame(
    time_index = dates,
    value = numeric_values
  )

  chart <- ggplot2::ggplot(plot_data, ggplot2::aes(x = time_index, y = value)) +
    ggplot2::geom_line(linewidth = 0.6, colour = line_color)

  if (isTRUE(zero_hline)) {
    chart <- chart +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "#6b7280")
  }

  chart <- chart +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      x = resolve_time_axis_label(dates),
      y = y_label
    ) +
    ggplot2::theme_minimal()

  apply_time_axis_scale(chart, dates)
}

# ------------------------------------------------------------
# 1.3. Train and final test split plot
# ------------------------------------------------------------

plot_dated_split <- function(train_values,
                             train_dates,
                             test_values,
                             test_dates,
                             title,
                             subtitle,
                             y_label,
                             train_label = "Training",
                             test_label = "Final test") {
  train_num <- as.numeric(train_values)
  test_num <- as.numeric(test_values)

  if (length(train_num) != length(train_dates) ||
      length(test_num) != length(test_dates)) {
    stop("Length mismatch between values and dates in plot_dated_split().")
  }

  train_df <- data.frame(
    time_index = train_dates,
    value = train_num,
    segment = train_label,
    stringsAsFactors = FALSE
  )

  # Prepend the final training point to the test path so the plotted curve
  # transitions continuously across the train/test split boundary.
  test_df <- data.frame(
    time_index = c(tail(train_dates, 1L), test_dates),
    value = c(tail(train_num, 1L), test_num),
    segment = test_label,
    stringsAsFactors = FALSE
  )

  split_df <- rbind(train_df, test_df)
  split_df$segment <- factor(split_df$segment, levels = c(train_label, test_label))

  all_dates <- c(train_dates, test_dates)
  chart <- ggplot2::ggplot(
    split_df,
    ggplot2::aes(x = time_index, y = value, colour = segment)
  ) +
    ggplot2::geom_line(linewidth = 0.65) +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      x = resolve_time_axis_label(all_dates),
      y = y_label,
      colour = NULL
    ) +
    ggplot2::theme_minimal()

  apply_time_axis_scale(chart, all_dates)
}

# ============================================================
# 2. SEASONAL PROFILE AND STL DECOMPOSITION PLOTS
# ============================================================

# ------------------------------------------------------------
# 2.1. Calendar-aware seasonal cycle profile plot
# ------------------------------------------------------------

plot_seasonal_cycle <- function(values,
                                dates,
                                seasonal_frequency,
                                date_granularity = "manual",
                                title,
                                y_label) {
  numeric_values <- as.numeric(values)

  # Monthly series with annual seasonality: plot yearly trajectories across Jan-Dec.
  if (inherits(dates, "Date") &&
      date_granularity == "monthly" &&
      as.integer(seasonal_frequency) == 12L) {
    seasonal_df <- data.frame(
      month_num = as.integer(format(dates, "%m")),
      year_label = factor(format(dates, "%Y")),
      value = numeric_values
    )

    return(
      ggplot2::ggplot(
        seasonal_df,
        ggplot2::aes(
          x = month_num,
          y = value,
          group = year_label,
          colour = year_label
        )
      ) +
        ggplot2::geom_line(linewidth = 0.65) +
        ggplot2::geom_point(size = 1.2) +
        ggplot2::scale_x_continuous(breaks = 1:12, labels = month.abb) +
        ggplot2::labs(
          title = title,
          x = "Month",
          y = y_label,
          colour = "Year"
        ) +
        ggplot2::theme_minimal()
    )
  }

  # Daily series with weekly seasonality: aggregate day-of-week profiles by year
  # (or year-month on short sub-2-year series) using locale-independent ISO weekdays
  # (%u: 1 = Mon .. 7 = Sun) to avoid 300+ overlapping weekly lines.
  if (inherits(dates, "Date") &&
      date_granularity == "daily" &&
      as.integer(seasonal_frequency) == 7L) {
    iso_weekday <- as.integer(format(dates, "%u"))
    distinct_years <- unique(format(dates, "%Y"))
    group_key <- if (length(distinct_years) >= 3L) {
      format(dates, "%Y")
    } else {
      format(dates, "%Y-%m")
    }
    group_legend_title <- if (length(distinct_years) >= 3L) "Year" else "Month"

    grouped_means <- aggregate(
      numeric_values,
      by = list(weekday = iso_weekday, period_group = group_key),
      FUN = mean
    )
    names(grouped_means)[names(grouped_means) == "x"] <- "mean_value"

    overall_means <- aggregate(
      numeric_values,
      by = list(weekday = iso_weekday),
      FUN = mean
    )
    names(overall_means)[names(overall_means) == "x"] <- "mean_value"

    weekday_labels <- c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")

    return(
      ggplot2::ggplot(
        grouped_means,
        ggplot2::aes(
          x = weekday,
          y = mean_value,
          group = period_group,
          colour = period_group
        )
      ) +
        ggplot2::geom_line(linewidth = 0.6, alpha = 0.8) +
        ggplot2::geom_line(
          data = overall_means,
          mapping = ggplot2::aes(x = weekday, y = mean_value),
          inherit.aes = FALSE,
          colour = "#111827",
          linewidth = 1.1,
          linetype = "dashed"
        ) +
        ggplot2::scale_x_continuous(breaks = 1:7, labels = weekday_labels) +
        ggplot2::labs(
          title = title,
          subtitle = "Colored lines: period averages | Dashed black line: overall weekday mean",
          x = "Day of week",
          y = y_label,
          colour = group_legend_title
        ) +
        ggplot2::theme_minimal()
    )
  }

  # Generic fallback for arbitrary seasonal periods or manual index series.
  series_ts <- ts(numeric_values, frequency = as.integer(seasonal_frequency))
  cycle_count <- ceiling(length(numeric_values) / as.integer(seasonal_frequency))
  show_cycle_labels <- cycle_count <= 20L

  forecast::ggseasonplot(
    series_ts,
    year.labels = show_cycle_labels,
    year.labels.left = show_cycle_labels
  ) +
    ggplot2::labs(
      title = title,
      x = "Cycle position",
      y = y_label
    ) +
    ggplot2::theme_minimal()
}

# ------------------------------------------------------------
# 2.2. Dated 4-panel STL decomposition plot
# ------------------------------------------------------------

plot_dated_stl <- function(stl_obj, dates, title, subtitle = NULL) {
  stl_matrix <- stl_obj$time.series
  if (nrow(stl_matrix) != length(dates)) {
    stop("Length mismatch between stl_obj rows and dates in plot_dated_stl().")
  }

  observed_vec <- as.numeric(rowSums(stl_matrix))
  trend_vec <- as.numeric(stl_matrix[, "trend"])
  seasonal_vec <- as.numeric(stl_matrix[, "seasonal"])
  remainder_vec <- as.numeric(stl_matrix[, "remainder"])

  component_levels <- c("Observed", "Trend", "Seasonal", "Remainder")
  stl_long <- data.frame(
    time_index = rep(dates, times = 4L),
    value = c(observed_vec, trend_vec, seasonal_vec, remainder_vec),
    component = factor(
      rep(component_levels, each = length(dates)),
      levels = component_levels
    )
  )

  chart <- ggplot2::ggplot(stl_long, ggplot2::aes(x = time_index, y = value)) +
    ggplot2::geom_line(linewidth = 0.55, colour = "#1f2937") +
    ggplot2::facet_grid(component ~ ., scales = "free_y") +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      x = resolve_time_axis_label(dates),
      y = NULL
    ) +
    ggplot2::theme_minimal()

  apply_time_axis_scale(chart, dates)
}

# ============================================================
# 3. HOLDOUT AND FUTURE FORECAST PLOTS
# ============================================================

# ------------------------------------------------------------
# 3.1. Extract 80% and 95% prediction interval bounds safely
# ------------------------------------------------------------

extract_forecast_ribbons <- function(forecast_obj, forecast_dates) {
  if (is.null(forecast_obj$lower) || is.null(forecast_obj$upper)) {
    return(NULL)
  }

  lower_mat <- as.matrix(forecast_obj$lower)
  upper_mat <- as.matrix(forecast_obj$upper)
  if (nrow(lower_mat) != length(forecast_dates) ||
      nrow(upper_mat) != length(forecast_dates)) {
    return(NULL)
  }

  col_names <- colnames(lower_mat)
  idx_80 <- if (!is.null(col_names) && "80%" %in% col_names) {
    match("80%", col_names)
  } else {
    1L
  }
  idx_95 <- if (!is.null(col_names) && "95%" %in% col_names) {
    match("95%", col_names)
  } else if (ncol(lower_mat) >= 2L) {
    2L
  } else {
    NA_integer_
  }

  list(
    ribbon_80 = data.frame(
      time_index = forecast_dates,
      ymin = as.numeric(lower_mat[, idx_80]),
      ymax = as.numeric(upper_mat[, idx_80])
    ),
    ribbon_95 = if (!is.na(idx_95)) {
      data.frame(
        time_index = forecast_dates,
        ymin = as.numeric(lower_mat[, idx_95]),
        ymax = as.numeric(upper_mat[, idx_95])
      )
    } else {
      NULL
    }
  )
}

# ------------------------------------------------------------
# 3.2. Dated holdout test forecast comparison plot
# ------------------------------------------------------------

plot_dated_holdout_forecast <- function(train_values,
                                        train_dates,
                                        test_values,
                                        test_dates,
                                        forecast_obj,
                                        model_label,
                                        title,
                                        subtitle,
                                        y_label,
                                        train_label = "Training",
                                        test_label = "Final test",
                                        show_intervals = FALSE) {
  train_num <- as.numeric(train_values)
  test_num <- as.numeric(test_values)
  forecast_mean <- as.numeric(forecast_obj$mean)

  if (length(train_num) != length(train_dates) ||
      length(test_num) != length(test_dates) ||
      length(forecast_mean) != length(test_dates)) {
    stop("Length mismatch between series, forecasts, and dates in plot_dated_holdout_forecast().")
  }

  last_train_date <- tail(train_dates, 1L)
  last_train_val <- tail(train_num, 1L)

  line_df <- rbind(
    data.frame(time_index = train_dates, value = train_num, series = train_label, stringsAsFactors = FALSE),
    data.frame(
      time_index = c(last_train_date, test_dates),
      value = c(last_train_val, test_num),
      series = test_label,
      stringsAsFactors = FALSE
    ),
    data.frame(
      time_index = c(last_train_date, test_dates),
      value = c(last_train_val, forecast_mean),
      series = model_label,
      stringsAsFactors = FALSE
    )
  )
  line_df$series <- factor(line_df$series, levels = c(train_label, test_label, model_label))

  chart <- ggplot2::ggplot()

  if (isTRUE(show_intervals)) {
    ribbons <- extract_forecast_ribbons(forecast_obj, test_dates)
    if (!is.null(ribbons)) {
      if (!is.null(ribbons$ribbon_95)) {
        chart <- chart +
          ggplot2::geom_ribbon(
            data = ribbons$ribbon_95,
            mapping = ggplot2::aes(x = time_index, ymin = ymin, ymax = ymax),
            fill = "#93c5fd",
            alpha = 0.30
          )
      }
      chart <- chart +
        ggplot2::geom_ribbon(
          data = ribbons$ribbon_80,
          mapping = ggplot2::aes(x = time_index, ymin = ymin, ymax = ymax),
          fill = "#3b82f6",
          alpha = 0.35
        )
    }
  }

  all_dates <- c(train_dates, test_dates)
  chart <- chart +
    ggplot2::geom_line(
      data = line_df,
      mapping = ggplot2::aes(x = time_index, y = value, colour = series),
      linewidth = 0.65
    ) +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      x = resolve_time_axis_label(all_dates),
      y = y_label,
      colour = NULL
    ) +
    ggplot2::theme_minimal()

  apply_time_axis_scale(chart, all_dates)
}

# ------------------------------------------------------------
# 3.3. Dated full-series future forecast plot with prediction ribbons
# ------------------------------------------------------------

plot_dated_future_forecast <- function(history_values,
                                       history_dates,
                                       forecast_obj,
                                       future_dates,
                                       title,
                                       subtitle,
                                       y_label,
                                       observed_label = "Observed",
                                       forecast_label = "Forecast") {
  history_num <- as.numeric(history_values)
  forecast_mean <- as.numeric(forecast_obj$mean)

  if (length(history_num) != length(history_dates) ||
      length(forecast_mean) != length(future_dates)) {
    stop("Length mismatch between history/forecast values and dates in plot_dated_future_forecast().")
  }

  last_hist_date <- tail(history_dates, 1L)
  last_hist_val <- tail(history_num, 1L)

  line_df <- rbind(
    data.frame(
      time_index = history_dates,
      value = history_num,
      series = observed_label,
      stringsAsFactors = FALSE
    ),
    data.frame(
      time_index = c(last_hist_date, future_dates),
      value = c(last_hist_val, forecast_mean),
      series = forecast_label,
      stringsAsFactors = FALSE
    )
  )
  line_df$series <- factor(line_df$series, levels = c(observed_label, forecast_label))

  chart <- ggplot2::ggplot()
  ribbons <- extract_forecast_ribbons(forecast_obj, future_dates)
  if (!is.null(ribbons)) {
    if (!is.null(ribbons$ribbon_95)) {
      chart <- chart +
        ggplot2::geom_ribbon(
          data = ribbons$ribbon_95,
          mapping = ggplot2::aes(x = time_index, ymin = ymin, ymax = ymax),
          fill = "#93c5fd",
          alpha = 0.30
        )
    }
    chart <- chart +
      ggplot2::geom_ribbon(
        data = ribbons$ribbon_80,
        mapping = ggplot2::aes(x = time_index, ymin = ymin, ymax = ymax),
        fill = "#3b82f6",
        alpha = 0.35
      )
  }

  all_dates <- c(history_dates, future_dates)
  chart <- chart +
    ggplot2::geom_line(
      data = line_df,
      mapping = ggplot2::aes(x = time_index, y = value, colour = series),
      linewidth = 0.65
    ) +
    ggplot2::scale_colour_manual(
      values = setNames(c("#ef4444", "#1d4ed8"), c(observed_label, forecast_label))
    ) +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      x = resolve_time_axis_label(all_dates),
      y = y_label,
      colour = NULL
    ) +
    ggplot2::theme_minimal()

  apply_time_axis_scale(chart, all_dates)
}
