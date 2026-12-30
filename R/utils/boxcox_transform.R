# ============================================================
# 1. BOX-COX CONFIGURATION AND SERIES TRANSFORMATION
# ============================================================

# ------------------------------------------------------------
# 1.1. Configure Box-Cox parameter from training data
# ------------------------------------------------------------

# Estimate or select the Box-Cox lambda using only the raw training series
# so holdout test observations never leak into transformation selection.
configure_boxcox <- function(train_series_raw, mode = "none") {
  valid_modes <- c("none", "auto", "log")
  if (!is.character(mode) || length(mode) != 1L || is.na(mode) ||
      !mode %in% valid_modes) {
    stop("boxcox_transformation must be 'none', 'auto', or 'log'.")
  }

  if (mode == "none") {
    message("Box-Cox transformation disabled.")
    return(list(mode = mode, lambda = NA_real_))
  }

  train_values <- as.numeric(train_series_raw)
  if (!length(train_values) || anyNA(train_values) ||
      any(!is.finite(train_values)) || any(train_values <= 0)) {
    stop("Box-Cox and log modes require finite, strictly positive training values.")
  }

  # lambda = 0 corresponds to natural log; forecast::BoxCox.lambda() uses
  # Guerrero's variance-stabilizing method on the training series by default.
  lambda <- if (mode == "log") {
    0
  } else {
    forecast::BoxCox.lambda(train_series_raw)
  }

  if (length(lambda) != 1L || is.na(lambda) || !is.finite(lambda)) {
    stop("Could not estimate a finite Box-Cox lambda from the training series.")
  }

  message("Box-Cox configured: mode = ", mode, "; lambda = ", signif(lambda, 6))
  list(mode = mode, lambda = as.numeric(lambda))
}

# ------------------------------------------------------------
# 1.2. Apply Box-Cox transformation to a series
# ------------------------------------------------------------

boxcox_transform_series <- function(series, lambda) {
  if (is.na(lambda)) {
    return(series)
  }

  series_values <- as.numeric(series)
  if (!length(series_values) || anyNA(series_values) ||
      any(!is.finite(series_values)) || any(series_values <= 0)) {
    stop("Box-Cox and log transformations require finite, strictly positive values across the series.")
  }

  transformed_values <- forecast::BoxCox(series_values, lambda)
  if (is.ts(series)) {
    return(ts(
      transformed_values,
      start = start(series),
      frequency = frequency(series)
    ))
  }

  transformed_values
}

# ------------------------------------------------------------
# 1.3. Build shared raw and transformed series bundle
# ------------------------------------------------------------

# Centralize Box-Cox transformation into a single setup call so downstream
# analysis stages consume shared series objects without re-transforming data.
build_boxcox_series_bundle <- function(full_series_raw,
                                       train_series_raw,
                                       test_series_raw,
                                       mode = "none") {
  boxcox_config <- configure_boxcox(train_series_raw, mode)
  is_applied <- !is.na(boxcox_config$lambda)

  if (!is_applied) {
    return(list(
      mode = boxcox_config$mode,
      lambda = NA_real_,
      is_applied = FALSE,
      full_boxcox = NULL,
      train_boxcox = NULL,
      test_boxcox = NULL,
      train_modeling = train_series_raw,
      test_modeling = test_series_raw,
      full_modeling = full_series_raw
    ))
  }

  # Transform full, training, and test series once using the training-fixed lambda.
  # full_boxcox is reserved strictly for visualization and post-selection future refits.
  full_boxcox <- boxcox_transform_series(full_series_raw, boxcox_config$lambda)
  train_boxcox <- boxcox_transform_series(train_series_raw, boxcox_config$lambda)
  test_boxcox <- boxcox_transform_series(test_series_raw, boxcox_config$lambda)

  list(
    mode = boxcox_config$mode,
    lambda = boxcox_config$lambda,
    is_applied = TRUE,
    full_boxcox = full_boxcox,
    train_boxcox = train_boxcox,
    test_boxcox = test_boxcox,
    train_modeling = train_boxcox,
    test_modeling = test_boxcox,
    full_modeling = full_boxcox
  )
}

# ============================================================
# 2. FORECAST BACK-TRANSFORMATION FOR VISUALIZATION
# ============================================================

# ------------------------------------------------------------
# 2.1. Invert Box-Cox forecast object to original scale
# ------------------------------------------------------------

# Back-transform a forecast object fitted on the Box-Cox scale to the original
# scale for dual-scale plotting. Uses forecast::InvBoxCox() with biasadj = FALSE
# so point forecasts and prediction interval quantiles remain monotonically aligned.
invert_boxcox_forecast <- function(forecast_obj, lambda) {
  if (is.na(lambda)) {
    return(forecast_obj)
  }

  inverted_forecast <- forecast_obj
  if (!is.null(inverted_forecast$mean)) {
    inverted_forecast$mean <- forecast::InvBoxCox(
      inverted_forecast$mean,
      lambda,
      biasadj = FALSE
    )
  }
  if (!is.null(inverted_forecast$lower)) {
    inverted_forecast$lower <- forecast::InvBoxCox(
      inverted_forecast$lower,
      lambda,
      biasadj = FALSE
    )
  }
  if (!is.null(inverted_forecast$upper)) {
    inverted_forecast$upper <- forecast::InvBoxCox(
      inverted_forecast$upper,
      lambda,
      biasadj = FALSE
    )
  }
  if (!is.null(inverted_forecast$x)) {
    inverted_forecast$x <- forecast::InvBoxCox(
      inverted_forecast$x,
      lambda,
      biasadj = FALSE
    )
  }
  if (!is.null(inverted_forecast$fitted)) {
    inverted_forecast$fitted <- forecast::InvBoxCox(
      inverted_forecast$fitted,
      lambda,
      biasadj = FALSE
    )
  }

  inverted_forecast
}
