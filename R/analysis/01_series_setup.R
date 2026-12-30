# ============================================================
# 1. SHARED ENVIRONMENT AND WORKFLOW CONFIGURATION
# ============================================================

# ------------------------------------------------------------
# 1.1. Initialize output directory and shared utility scripts
# ------------------------------------------------------------

output_dir <- if (exists("output_dir", inherits = TRUE)) output_dir else "data/processed"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

if (!exists("series_file_prefix", inherits = TRUE) || !nzchar(series_file_prefix)) {
  stop("Workflow must define a non-empty series_file_prefix.")
}
if (!exists("series_name", inherits = TRUE) || !nzchar(series_name)) {
  stop("Workflow must define a non-empty series_name.")
}
if (!exists("series_value_label", inherits = TRUE) || !nzchar(series_value_label)) {
  series_value_label <- "Value"
}

series_output_path <- function(file_name) {
  file.path(output_dir, paste0(series_file_prefix, "_", file_name))
}

# Remove stale generated report/plot/table artifacts for this series prefix
# (preserving prepared *_filtered.csv input files) so switching Box-Cox modes
# or stage layouts never mixes leftover files into the HTML report.
existing_prefix_files <- list.files(
  output_dir,
  pattern = paste0("^", gsub("([.\\^$|()*+?{}\\[\\]\\\\])", "\\\\\\1", series_file_prefix), "_"),
  full.names = TRUE
)
stale_artifacts <- existing_prefix_files[
  grepl(
    paste0(
      "^", gsub("([.\\^$|()*+?{}\\[\\]\\\\])", "\\\\\\1", series_file_prefix), "_",
      "(grafico_|resultado_etapa_|ets_cv_summary|resumo_ets|arima_|sarima_|relatorio\\.html$)"
    ),
    basename(existing_prefix_files)
  )
]
if (length(stale_artifacts)) {
  invisible(file.remove(stale_artifacts))
}

source(file.path("R", "utils", "plot_output.R"), local = .GlobalEnv)
source(file.path("R", "utils", "report_output.R"), local = .GlobalEnv)
source(file.path("R", "utils", "boxcox_transform.R"), local = .GlobalEnv)
source(file.path("R", "utils", "seasonal_frequency.R"), local = .GlobalEnv)
source(file.path("R", "utils", "time_series_cv.R"), local = .GlobalEnv)

# ------------------------------------------------------------
# 1.2. Default optional workflow modeling flags
# ------------------------------------------------------------

if (!exists("boxcox_transformation", inherits = TRUE)) {
  boxcox_transformation <- "none"
}
if (!exists("nonseasonal_differencing", inherits = TRUE)) {
  nonseasonal_differencing <- -1
}
if (!exists("pre_cv_model_count", inherits = TRUE)) {
  pre_cv_model_count <- 12
}
if (!exists("cv_model_count", inherits = TRUE)) {
  cv_model_count <- 8
}
if (!exists("max_cv_origins", inherits = TRUE)) {
  max_cv_origins <- 8
}

configured_seasonal_frequency <- seasonal_frequency

# ============================================================
# 2. TIME-SERIES CONSTRUCTION AND TRAIN/TEST SPLIT
# ============================================================

# ------------------------------------------------------------
# 2.1. Load prepared dataset and build full raw time series
# ------------------------------------------------------------

if (!exists("full_series_raw", inherits = FALSE)) {
  if (!exists("input_file", inherits = TRUE) || !file.exists(input_file)) {
    prep_hint <- if (exists("preparation_script", inherits = TRUE) && nzchar(preparation_script)) {
      paste0(" Run ", preparation_script, " first.")
    } else {
      ""
    }
    stop("Prepared input file not found: ", input_file, ".", prep_hint)
  }

  input_table <- read.csv(input_file, stringsAsFactors = FALSE)
  if (!value_column %in% names(input_table)) {
    stop("Value column not found in input file: ", value_column)
  }

  series_values <- as.numeric(input_table[[value_column]])
  if (!length(series_values) || anyNA(series_values) || any(!is.finite(series_values))) {
    stop("The input series contains missing or non-finite numeric values.")
  }

  date_granularity <- if (exists("date_granularity", inherits = TRUE)) {
    date_granularity
  } else {
    "manual"
  }

  if (date_granularity %in% c("daily", "monthly")) {
    if (!exists("date_column", inherits = TRUE) || !date_column %in% names(input_table)) {
      stop("Date column not found in input file: ", date_column)
    }
    series_dates <- as.Date(input_table[[date_column]])
    if (anyNA(series_dates)) {
      stop("The date column contains invalid dates in ", input_file, ".")
    }
    if (anyDuplicated(series_dates)) {
      stop("Duplicate dates detected in ", input_file, ".")
    }

    if (date_granularity == "daily") {
      if (length(series_dates) > 1L && any(as.integer(diff(series_dates)) != 1L)) {
        stop("Expected consecutive daily observations in ", input_file, ".")
      }
      series_start <- c(
        as.integer(format(series_dates[1L], "%Y")),
        as.integer(format(series_dates[1L], "%j"))
      )
    } else if (date_granularity == "monthly") {
      if (any(format(series_dates, "%d") != "01")) {
        stop("Monthly dates must represent the first day of each month in ", input_file, ".")
      }
      month_index <- as.integer(format(series_dates, "%Y")) * 12L +
        as.integer(format(series_dates, "%m"))
      if (length(series_dates) > 1L && any(diff(month_index) != 1L)) {
        stop("Expected consecutive monthly observations in ", input_file, ".")
      }
      series_start <- c(
        as.integer(format(series_dates[1L], "%Y")),
        as.integer(format(series_dates[1L], "%m"))
      )
    }
  } else if (!exists("series_start", inherits = TRUE)) {
    stop("Workflow must provide series_start when date_granularity is 'manual'.")
  }

  full_series_raw <- ts(
    series_values,
    start = series_start,
    frequency = series_frequency
  )
}

series_length <- length(full_series_raw)
min_required_length <- if (exists("min_series_length", inherits = TRUE)) {
  as.integer(min_series_length)
} else {
  max(8L, 2L * as.integer(series_frequency))
}

if (series_length < min_required_length) {
  stop("Series is too short for analysis (", series_length, " observations).")
}

# ------------------------------------------------------------
# 2.2. Split raw training and untouched final test series
# ------------------------------------------------------------

min_train_observations <- if (exists("min_train_size", inherits = TRUE)) {
  as.integer(min_train_size)
} else {
  max(8L, 2L * as.integer(series_frequency))
}

if (!exists("test_size", inherits = FALSE)) {
  if (!exists("test_ratio", inherits = TRUE)) {
    stop("Workflow must define either test_ratio or test_size.")
  }
  if (!is.numeric(test_ratio) || length(test_ratio) != 1L ||
      is.na(test_ratio) || !is.finite(test_ratio) ||
      test_ratio <= 0 || test_ratio >= 1) {
    stop("test_ratio must be a finite numeric value strictly between 0 and 1.")
  }
  test_size <- min(
    max(1L, as.integer(floor(series_length * test_ratio))),
    max(1L, series_length - min_train_observations)
  )
}

train_size <- series_length - as.integer(test_size)
if (train_size <= 0L || test_size <= 0L) {
  stop("Invalid train/test split: train_size = ", train_size, ", test_size = ", test_size, ".")
}

train_series_raw <- window(full_series_raw, end = time(full_series_raw)[train_size])
test_series_raw <- window(full_series_raw, start = time(full_series_raw)[train_size + 1L])

# ============================================================
# 3. BOX-COX BUNDLE AND MODELING PARAMETERS
# ============================================================

# ------------------------------------------------------------
# 3.1. Build shared Box-Cox series objects once from training data
# ------------------------------------------------------------

boxcox_bundle <- build_boxcox_series_bundle(
  full_series_raw = full_series_raw,
  train_series_raw = train_series_raw,
  test_series_raw = test_series_raw,
  mode = boxcox_transformation
)

boxcox_mode <- boxcox_bundle$mode
boxcox_lambda <- boxcox_bundle$lambda
is_boxcox_applied <- boxcox_bundle$is_applied

# Dedicated transformed objects (NULL when boxcox_transformation == "none").
full_series_boxcox <- boxcox_bundle$full_boxcox
train_series_boxcox <- boxcox_bundle$train_boxcox
test_series_boxcox <- boxcox_bundle$test_boxcox

# Active modeling series consumed directly by downstream stages 03-10.
train_series <- boxcox_bundle$train_modeling
test_series <- boxcox_bundle$test_modeling
full_series_modeling <- boxcox_bundle$full_modeling

original_value_label <- series_value_label
modeling_value_label <- if (is_boxcox_applied) {
  sprintf("%s (Box-Cox, lambda = %.3g)", series_value_label, boxcox_lambda)
} else {
  series_value_label
}

# ------------------------------------------------------------
# 3.2. Resolve seasonal period and differencing orders on training data
# ------------------------------------------------------------

seasonal_frequency <- resolve_seasonal_frequency(
  train_series_raw,
  configured_seasonal_frequency
)

if (!is.numeric(nonseasonal_differencing) ||
    length(nonseasonal_differencing) != 1L ||
    is.na(nonseasonal_differencing) ||
    !is.finite(nonseasonal_differencing) ||
    nonseasonal_differencing < -1 ||
    nonseasonal_differencing != as.integer(nonseasonal_differencing)) {
  stop("nonseasonal_differencing must be -1 (automatic) or a non-negative integer.")
}

# forecast::ndiffs() and forecast::nsdiffs() estimate non-seasonal (d) and
# seasonal (D) integration orders strictly on the active training series.
d_order <- if (nonseasonal_differencing == -1) {
  forecast::ndiffs(train_series, max.d = 2)
} else {
  as.integer(nonseasonal_differencing)
}

seasonal_d_order <- if (frequency(train_series) > 1L) {
  forecast::nsdiffs(train_series, max.D = 1)
} else {
  0L
}

message(
  "Differencing orders selected on training data: d = ", d_order,
  if (nonseasonal_differencing == -1) " (automatic)" else " (forced)",
  ", D = ", seasonal_d_order
)

# ------------------------------------------------------------
# 3.3. Derive shared temporal cross-validation and forecast horizons
# ------------------------------------------------------------

holdout_candidate_sizes <- sort(unique(pmax(1L, floor(train_size * c(0.10, 0.20, 0.30)))))
holdout_candidate_sizes <- holdout_candidate_sizes[
  train_size - holdout_candidate_sizes >= max(8L, 2L * seasonal_frequency)
]

cv_horizon <- as.integer(test_size)
cv_initial_window <- min(
  max(2L * seasonal_frequency, as.integer(floor(train_size * 0.50))),
  train_size - cv_horizon
)
cv_origin_count <- min(
  as.integer(max_cv_origins),
  max(1L, train_size - cv_initial_window - cv_horizon + 1L)
)
future_horizon <- 2L * as.integer(series_frequency)

# ------------------------------------------------------------
# 3.4. Persist Stage 01 series configuration table
# ------------------------------------------------------------

series_configuration <- data.frame(
  series = series_name,
  observations = series_length,
  series_frequency = frequency(full_series_raw),
  start_time = as.numeric(
    start(full_series_raw)[1L] +
      (start(full_series_raw)[2L] - 1) / frequency(full_series_raw)
  ),
  end_time = as.numeric(
    end(full_series_raw)[1L] +
      (end(full_series_raw)[2L] - 1) / frequency(full_series_raw)
  ),
  train_observations = train_size,
  test_observations = test_size,
  configured_test_ratio = if (exists("test_ratio", inherits = TRUE)) as.numeric(test_ratio) else NA_real_,
  configured_d_order = nonseasonal_differencing,
  selected_d_order = d_order,
  forced_nonseasonal_d = nonseasonal_differencing >= 0,
  configured_seasonal_frequency = configured_seasonal_frequency,
  selected_seasonal_frequency = seasonal_frequency,
  automatic_seasonal_frequency = configured_seasonal_frequency == -1,
  configured_boxcox_mode = boxcox_transformation,
  selected_boxcox_mode = boxcox_mode,
  boxcox_lambda = boxcox_lambda,
  selected_seasonal_d_order = seasonal_d_order,
  forced_seasonal_d = FALSE,
  cv_initial_window = cv_initial_window,
  cv_horizon = cv_horizon,
  cv_origin_count = cv_origin_count,
  future_horizon = future_horizon,
  stringsAsFactors = FALSE
)

print(series_configuration)
save_stage_table(series_configuration, 1, "series_configuration")
