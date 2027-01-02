# ============================================================
# 1. SEASONAL PERIOD RESOLUTION
# ============================================================

# ------------------------------------------------------------
# 1.1. Validate and resolve seasonal period on training data
# ------------------------------------------------------------

# Resolve the seasonal period configured by a workflow (-1 estimates the dominant
# cycle automatically via forecast::findfrequency() on the training series).
resolve_seasonal_frequency <- function(train_series_raw, configured_frequency) {
  is_valid_integer_scalar <- function(value) {
    is.numeric(value) && length(value) == 1L && !is.na(value) &&
      is.finite(value) && value == as.integer(value)
  }

  if (!is_valid_integer_scalar(configured_frequency) ||
      configured_frequency == 0 || configured_frequency < -1) {
    stop("seasonal_frequency must be -1 (automatic) or a positive integer.")
  }

  if (!is.numeric(train_series_raw) || length(train_series_raw) < 4L ||
      anyNA(train_series_raw) || any(!is.finite(train_series_raw))) {
    stop("The training series must contain at least four finite numeric values to resolve seasonal_frequency.")
  }

  is_automatic <- configured_frequency == -1
  # forecast::findfrequency() detrends the series and identifies the dominant
  # spectral frequency; SARIMA requires period >= 2 and at least two full cycles.
  resolved_period <- if (is_automatic) {
    forecast::findfrequency(train_series_raw)
  } else {
    configured_frequency
  }

  if (!is_valid_integer_scalar(resolved_period) ||
      resolved_period < 2 ||
      resolved_period > floor(length(train_series_raw) / 2)) {
    stop(
      "Invalid estimated/configured seasonal_frequency: ",
      if (length(resolved_period) == 1L && !is.na(resolved_period)) {
        as.character(resolved_period)
      } else {
        "NA"
      },
      ". The seasonal period must be an integer >= 2 allowing at least two complete cycles in the training series."
    )
  }

  if (is_automatic) {
    message("seasonal_frequency estimated via forecast::findfrequency: ", resolved_period)
  } else {
    message("seasonal_frequency configured in workflow: ", resolved_period)
  }

  as.integer(resolved_period)
}
