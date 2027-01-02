# ============================================================
# 1. SHARED ENVIRONMENT AND WORKFLOW CONFIGURATION
# ============================================================

# ------------------------------------------------------------
# 1.1. Initialize output directory, artifact cleanup, and helpers
# ------------------------------------------------------------

# Clear derived pipeline objects from any previous workflow run in the same
# interactive R session so stale splits or shortlists never carry over.
stale_session_objects <- intersect(
  ls(envir = .GlobalEnv),
  c(
    "test_size", "train_size", "series_length",
    "full_series_raw", "train_series_raw", "test_series_raw",
    "full_series_boxcox", "train_series_boxcox", "test_series_boxcox",
    "train_series", "test_series", "full_series_modeling",
    "full_dates", "train_dates", "test_dates", "future_dates",
    "arima_d_order", "seasonal_d_order", "sarima_d_order",
    "arima_shortlist", "sarima_shortlist"
  )
)
if (length(stale_session_objects)) {
  rm(list = stale_session_objects, envir = .GlobalEnv)
}

output_dir <- if (exists("output_dir", inherits = TRUE)) output_dir else "data/processed"
output_subdirs <- c(
  prepared_series = "prepared_series",
  tables = "tables",
  summaries = "summaries",
  plots = "plots",
  reports = "reports"
)
for (subdir in output_subdirs) {
  dir.create(file.path(output_dir, subdir), recursive = TRUE, showWarnings = FALSE)
}

if (!exists("series_file_prefix", inherits = TRUE) || !nzchar(series_file_prefix)) {
  stop("Workflow must define a non-empty series_file_prefix.")
}
if (!exists("series_name", inherits = TRUE) || !nzchar(series_name)) {
  stop("Workflow must define a non-empty series_name.")
}
if (!exists("series_value_label", inherits = TRUE) || !nzchar(series_value_label)) {
  series_value_label <- "Value"
}

series_output_path <- function(file_name, category = NULL) {
  subdir <- if (!is.null(category) && category %in% names(output_subdirs)) {
    output_subdirs[[category]]
  } else if (grepl("\\.png$", file_name, ignore.case = TRUE)) {
    output_subdirs[["plots"]]
  } else if (grepl("\\.csv$", file_name, ignore.case = TRUE)) {
    output_subdirs[["tables"]]
  } else if (grepl("\\.txt$", file_name, ignore.case = TRUE)) {
    output_subdirs[["summaries"]]
  } else if (grepl("\\.html$", file_name, ignore.case = TRUE)) {
    output_subdirs[["reports"]]
  } else {
    ""
  }

  target_dir <- if (nzchar(subdir)) file.path(output_dir, subdir) else output_dir
  dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)
  file.path(target_dir, paste0(series_file_prefix, "_", file_name))
}

# Remove stale generated report/plot/table/summary artifacts for this series prefix
# (never touching prepared_series/) so switching Box-Cox modes or stage settings
# never mixes leftover files into the HTML report.
escaped_prefix <- gsub("([.\\^$|()*+?{}\\[\\]\\\\])", "\\\\\\1", series_file_prefix)
artifact_dirs <- file.path(output_dir, unname(output_subdirs[c("tables", "summaries", "plots", "reports")]))
existing_prefix_files <- unlist(lapply(artifact_dirs, function(d) {
  if (!dir.exists(d)) return(character())
  list.files(d, pattern = paste0("^", escaped_prefix, "_"), full.names = TRUE)
}), use.names = FALSE)
stale_artifacts <- existing_prefix_files[
  grepl(
    paste0(
      "^", escaped_prefix, "_",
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
source(file.path("R", "visualization", "time_series_plots.R"), local = .GlobalEnv)

# ------------------------------------------------------------
# 1.2. Default optional workflow modeling flags
# ------------------------------------------------------------

if (!exists("boxcox_transformation", inherits = TRUE)) {
  boxcox_transformation <- "none"
}

# Support explicit ARIMA, seasonal, and conditional SARIMA differencing flags,
# falling back to legacy nonseasonal_differencing for ARIMA if provided.
if (!exists("arima_differencing", inherits = TRUE)) {
  arima_differencing <- if (exists("nonseasonal_differencing", inherits = TRUE)) {
    nonseasonal_differencing
  } else {
    -1L
  }
}
if (!exists("seasonal_differencing", inherits = TRUE)) {
  seasonal_differencing <- -1L
}
if (!exists("sarima_differencing", inherits = TRUE)) {
  sarima_differencing <- -1L
}

configured_future_horizon <- if (exists("future_horizon", inherits = TRUE)) {
  future_horizon
} else {
  -1L
}

if (!exists("pre_cv_model_count", inherits = TRUE)) {
  pre_cv_model_count <- 12L
}
if (!exists("cv_model_count", inherits = TRUE)) {
  cv_model_count <- 8L
}
if (!exists("max_cv_origins", inherits = TRUE)) {
  max_cv_origins <- 8L
}

configured_seasonal_frequency <- seasonal_frequency

# ============================================================
# 2. DATA LOADING, CALENDAR DATES, AND RAW TRAIN/TEST SPLIT
# ============================================================

# ------------------------------------------------------------
# 2.1. Load prepared dataset and validate calendar dates
# ------------------------------------------------------------

date_granularity <- if (exists("date_granularity", inherits = TRUE)) {
  date_granularity
} else {
  "manual"
}
valid_granularities <- c("daily", "weekly", "monthly", "quarterly", "yearly", "manual")
if (!is.character(date_granularity) || length(date_granularity) != 1L ||
    !date_granularity %in% valid_granularities) {
  stop(
    "date_granularity must be one of: ",
    paste(valid_granularities, collapse = ", "), "."
  )
}

if (!exists("input_file", inherits = TRUE) || !file.exists(input_file)) {
  stop("Prepared input file not found: ", input_file, ".")
}

input_table <- read.csv(input_file, stringsAsFactors = FALSE)
if (!value_column %in% names(input_table)) {
  stop("Value column not found in input file: ", value_column)
}

series_values <- as.numeric(input_table[[value_column]])
if (!length(series_values) || anyNA(series_values) || any(!is.finite(series_values))) {
  stop("The input series contains missing or non-finite numeric values.")
}

if (date_granularity != "manual") {
  if (!exists("date_column", inherits = TRUE) || !date_column %in% names(input_table)) {
    stop("Date column not found in input file: ", date_column)
  }
  full_dates <- as.Date(input_table[[date_column]])
  if (anyNA(full_dates)) {
    stop("The date column contains invalid dates in ", input_file, ".")
  }
  if (anyDuplicated(full_dates)) {
    stop("Duplicate dates detected in ", input_file, ".")
  }
  if (length(full_dates) > 1L && any(diff(full_dates) <= 0)) {
    stop("Dates must be strictly increasing in ", input_file, ".")
  }

  if (date_granularity == "daily") {
    if (length(full_dates) > 1L && any(as.integer(diff(full_dates)) != 1L)) {
      stop("Expected consecutive daily observations in ", input_file, ".")
    }
  } else if (date_granularity == "monthly") {
    if (any(format(full_dates, "%d") != "01")) {
      stop("Monthly dates must represent the first day of each month in ", input_file, ".")
    }
    month_index <- as.integer(format(full_dates, "%Y")) * 12L +
      as.integer(format(full_dates, "%m"))
    if (length(full_dates) > 1L && any(diff(month_index) != 1L)) {
      stop("Expected consecutive monthly observations in ", input_file, ".")
    }
  }
} else {
  full_dates <- seq_along(series_values)
}

# ------------------------------------------------------------
# 2.2. Split raw numeric vectors and calendar dates first
# ------------------------------------------------------------

series_length <- length(series_values)
min_train_observations <- if (exists("min_train_size", inherits = TRUE)) {
  as.integer(min_train_size)
} else if (is.numeric(configured_seasonal_frequency) &&
           length(configured_seasonal_frequency) == 1L &&
           !is.na(configured_seasonal_frequency) &&
           configured_seasonal_frequency > 0) {
  max(8L, 2L * as.integer(configured_seasonal_frequency))
} else {
  8L
}

min_required_length <- if (exists("min_series_length", inherits = TRUE)) {
  as.integer(min_series_length)
} else {
  min_train_observations + 1L
}
if (series_length < min_required_length) {
  stop("Series is too short for analysis (", series_length, " observations).")
}

if (!exists("test_ratio", inherits = TRUE)) {
  stop("Workflow must define test_ratio.")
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

train_size <- series_length - as.integer(test_size)
if (train_size <= 0L || test_size <= 0L) {
  stop("Invalid train/test split: train_size = ", train_size, ", test_size = ", test_size, ".")
}

train_values_raw <- series_values[seq_len(train_size)]
test_values_raw <- series_values[(train_size + 1L):series_length]
train_dates <- full_dates[seq_len(train_size)]
test_dates <- full_dates[(train_size + 1L):series_length]

# ------------------------------------------------------------
# 2.3. Resolve seasonal period on training data and build ts objects
# ------------------------------------------------------------

# Resolve seasonal_frequency strictly on raw training values BEFORE building ts
# objects so ts(..., frequency = seasonal_frequency) serves purely as the seasonal
# modeling cycle (while full_dates/train_dates/test_dates carry calendar time).
seasonal_frequency <- resolve_seasonal_frequency(
  train_values_raw,
  configured_seasonal_frequency
)

full_series_raw <- ts(series_values, start = 1, frequency = seasonal_frequency)
train_series_raw <- window(full_series_raw, end = time(full_series_raw)[train_size])
test_series_raw <- window(full_series_raw, start = time(full_series_raw)[train_size + 1L])

# ============================================================
# 3. BOX-COX BUNDLE AND POST-BOX-COX DIFFERENCING ORDERS
# ============================================================

# ------------------------------------------------------------
# 3.1. Apply Box-Cox transformation once (before any differencing)
# ------------------------------------------------------------

# Box-Cox variance stabilization MUST happen before differencing: Box-Cox is only
# defined on strictly positive level values, and heteroscedasticity distorts unit-root
# tests if ndiffs()/nsdiffs() are evaluated prior to stabilizing variance.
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
# 3.2. Estimate separate ARIMA and SARIMA differencing orders post-Box-Cox
# ------------------------------------------------------------

validate_differencing_flag <- function(flag_value, flag_name) {
  if (!is.numeric(flag_value) || length(flag_value) != 1L ||
      is.na(flag_value) || !is.finite(flag_value) ||
      flag_value < -1 || flag_value != as.integer(flag_value)) {
    stop(flag_name, " must be -1 (automatic) or a non-negative integer.")
  }
  as.integer(flag_value)
}

arima_differencing <- validate_differencing_flag(arima_differencing, "arima_differencing")
seasonal_differencing <- validate_differencing_flag(seasonal_differencing, "seasonal_differencing")
sarima_differencing <- validate_differencing_flag(sarima_differencing, "sarima_differencing")

# 1. Pure non-seasonal ARIMA(p, d, q): estimate d directly on post-Box-Cox train_series.
arima_d_order <- if (arima_differencing == -1L) {
  forecast::ndiffs(train_series, max.d = 2)
} else {
  arima_differencing
}

# 2. SARIMA(p, d, q)(P, D, Q)[s]: estimate seasonal D first at seasonal_frequency,
# apply the seasonal difference (when D > 0), and only then estimate SARIMA's d via
# forecast::ndiffs() on the seasonally differenced series (Hyndman & Khandakar, 2008).
seasonal_d_order <- if (seasonal_differencing == -1L) {
  if (seasonal_frequency > 1L) {
    forecast::nsdiffs(train_series, max.D = 1)
  } else {
    0L
  }
} else {
  seasonal_differencing
}

train_series_seasonal_diff <- if (seasonal_d_order > 0L) {
  diff(train_series, lag = seasonal_frequency, differences = seasonal_d_order)
} else {
  train_series
}

sarima_d_order <- if (sarima_differencing == -1L) {
  forecast::ndiffs(train_series_seasonal_diff, max.d = 2)
} else {
  sarima_differencing
}

message(
  "Post-Box-Cox differencing orders on training data: ",
  "ARIMA d = ", arima_d_order,
  if (arima_differencing == -1L) " (auto)" else " (forced)",
  " | SARIMA D = ", seasonal_d_order,
  if (seasonal_differencing == -1L) " (auto)" else " (forced)",
  ", SARIMA d = ", sarima_d_order,
  if (sarima_differencing == -1L) " (auto after D)" else " (forced)"
)

# ------------------------------------------------------------
# 3.3. Derive cross-validation parameters, future_horizon, and future_dates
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

if (!is.numeric(configured_future_horizon) || length(configured_future_horizon) != 1L ||
    is.na(configured_future_horizon) || !is.finite(configured_future_horizon) ||
    configured_future_horizon == 0 || configured_future_horizon < -1 ||
    configured_future_horizon != as.integer(configured_future_horizon)) {
  stop("future_horizon must be -1 (automatic default) or a positive integer.")
}
configured_future_horizon <- as.integer(configured_future_horizon)

# Resolve future_horizon: -1 selects calendar defaults (30 daily, 12 monthly,
# 2 * seasonal_frequency otherwise); positive integer uses the workflow override.
future_horizon <- if (configured_future_horizon == -1L) {
  if (date_granularity == "daily") {
    30L
  } else if (date_granularity == "monthly") {
    12L
  } else {
    2L * as.integer(seasonal_frequency)
  }
} else {
  configured_future_horizon
}

if (inherits(full_dates, "Date")) {
  calendar_step <- switch(
    date_granularity,
    daily = "day",
    weekly = "week",
    monthly = "month",
    quarterly = "quarter",
    yearly = "year"
  )
  future_dates <- seq.Date(
    from = tail(full_dates, 1L),
    by = calendar_step,
    length.out = future_horizon + 1L
  )[-1L]
} else {
  future_dates <- seq.int(
    from = as.integer(tail(full_dates, 1L)) + 1L,
    by = 1L,
    length.out = future_horizon
  )
}

# ------------------------------------------------------------
# 3.4. Persist Stage 01 series configuration table
# ------------------------------------------------------------

series_configuration <- data.frame(
  series = series_name,
  observations = series_length,
  date_granularity = date_granularity,
  start_date = as.character(full_dates[1L]),
  end_date = as.character(tail(full_dates, 1L)),
  train_observations = train_size,
  test_observations = test_size,
  configured_test_ratio = if (exists("test_ratio", inherits = TRUE)) as.numeric(test_ratio) else NA_real_,
  configured_seasonal_frequency = configured_seasonal_frequency,
  selected_seasonal_frequency = seasonal_frequency,
  automatic_seasonal_frequency = configured_seasonal_frequency == -1,
  configured_boxcox_mode = boxcox_transformation,
  selected_boxcox_mode = boxcox_mode,
  boxcox_lambda = boxcox_lambda,
  configured_arima_d = arima_differencing,
  selected_arima_d = arima_d_order,
  configured_seasonal_d = seasonal_differencing,
  selected_seasonal_d = seasonal_d_order,
  configured_sarima_d = sarima_differencing,
  selected_sarima_d = sarima_d_order,
  cv_initial_window = cv_initial_window,
  cv_horizon = cv_horizon,
  cv_origin_count = cv_origin_count,
  configured_future_horizon = configured_future_horizon,
  future_horizon = future_horizon,
  stringsAsFactors = FALSE
)

print(series_configuration)
save_stage_table(series_configuration, 1, "series_configuration")
