# ============================================================
# 1. EXPANDING-WINDOW TEMPORAL CROSS-VALIDATION
# ============================================================

# ------------------------------------------------------------
# 1.1. Input validation and rolling-origin evaluation
# ------------------------------------------------------------

# Run expanding-window temporal cross-validation across multiple candidate models.
# At each forecast origin, fits each candidate strictly on observations up to that
# origin and collects multi-step forecast errors over 1..horizon.
run_rolling_origin_cv <- function(
  train_series,
  candidate_models,
  initial_window,
  horizon,
  origin_count,
  fit_and_forecast,
  model_name_col = "model",
  preserve_ts = FALSE
) {
  train_length <- length(train_series)

  if (length(initial_window) != 1L || is.na(initial_window) ||
      initial_window < 1L || initial_window != as.integer(initial_window)) {
    stop("initial_window must be a positive integer.")
  }
  if (length(horizon) != 1L || is.na(horizon) ||
      horizon < 1L || horizon != as.integer(horizon)) {
    stop("horizon must be a positive integer.")
  }
  if (length(origin_count) != 1L || is.na(origin_count) ||
      origin_count < 1L || origin_count != as.integer(origin_count)) {
    stop("origin_count must be a positive integer.")
  }
  if (train_length < initial_window + horizon) {
    stop("Training series is too short for the selected initial_window and horizon.")
  }
  if (!is.data.frame(candidate_models) || !nrow(candidate_models) ||
      !model_name_col %in% names(candidate_models)) {
    stop("candidate_models must be a non-empty data.frame containing model_name_col.")
  }
  if (!is.function(fit_and_forecast)) {
    stop("fit_and_forecast must be a function.")
  }

  # Space origins evenly across [initial_window, train_length - horizon];
  # unique() removes duplicates when rounding on short training windows.
  cv_origins <- unique(round(seq(
    initial_window,
    train_length - horizon,
    length.out = as.integer(origin_count)
  )))
  model_names <- as.character(candidate_models[[model_name_col]])

  cv_errors <- array(
    NA_real_,
    dim = c(nrow(candidate_models), length(cv_origins), as.integer(horizon)),
    dimnames = list(
      model = model_names,
      origin = paste0("origin_", cv_origins),
      horizon = paste0("h", seq_len(horizon))
    )
  )

  total_evaluations <- nrow(candidate_models) * length(cv_origins)
  evaluation_counter <- 0L

  for (model_idx in seq_len(nrow(candidate_models))) {
    for (origin_idx in seq_along(cv_origins)) {
      origin_point <- cv_origins[origin_idx]
      has_valid_forecast <- FALSE

      # preserve_ts = TRUE uses window() so forecast::ets() retains ts frequency;
      # preserve_ts = FALSE uses integer indexing to avoid floating-point time()
      # rounding issues in forecast::Arima() on high-frequency series (e.g., 365).
      origin_train_slice <- if (preserve_ts) {
        window(train_series, end = time(train_series)[origin_point])
      } else {
        train_series[seq_len(origin_point)]
      }

      observed_values <- as.numeric(
        train_series[(origin_point + 1L):(origin_point + horizon)]
      )

      predicted_values <- tryCatch(
        as.numeric(fit_and_forecast(
          origin_train_slice,
          candidate_models[model_idx, , drop = FALSE],
          horizon
        )),
        error = function(err) {
          message(
            "Fit failed for ", model_names[model_idx],
            " at origin ", origin_point, ": ",
            conditionMessage(err)
          )
          NULL
        }
      )

      if (!is.null(predicted_values) &&
          length(predicted_values) == horizon &&
          length(observed_values) == horizon) {
        cv_errors[model_idx, origin_idx, ] <- observed_values - predicted_values
        has_valid_forecast <- TRUE
      } else if (!is.null(predicted_values)) {
        message(
          "Invalid forecast length for ", model_names[model_idx],
          " at origin ", origin_point,
          ": expected ", horizon, " steps."
        )
      }

      evaluation_counter <- evaluation_counter + 1L
      message(
        "CV evaluation ", evaluation_counter, "/", total_evaluations,
        " completed: ", model_names[model_idx], ", origin ", origin_point,
        if (has_valid_forecast) " (valid forecast)." else " (no valid forecast)."
      )
    }
  }

  list(errors = cv_errors, origins = cv_origins)
}
