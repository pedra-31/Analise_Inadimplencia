# ============================================================
# 1. HTML ESCAPING, LABELING, AND NUMERIC FORMATTING
# ============================================================

# ------------------------------------------------------------
# 1.1. Escaping and human-readable labels
# ------------------------------------------------------------

escape_html <- function(text) {
  text <- as.character(text)
  text <- gsub("&", "&amp;", text, fixed = TRUE)
  text <- gsub("<", "&lt;", text, fixed = TRUE)
  text <- gsub(">", "&gt;", text, fixed = TRUE)
  text <- gsub('"', "&quot;", text, fixed = TRUE)
  text <- gsub("'", "&#39;", text, fixed = TRUE)
  text[is.na(text)] <- ""
  text
}

humanize_column_name <- function(col_name) {
  overrides <- c(
    model = "Model",
    scale = "Scale",
    mean = "Mean",
    median = "Median",
    sd = "SD",
    min = "Min",
    max = "Max",
    q1 = "Q1",
    q3 = "Q3",
    test = "Test",
    method = "Method",
    statistic = "Statistic",
    parameter = "Parameter",
    p_value = "p-value",
    alternative = "Alternative",
    status = "Status",
    decision = "Decision (alpha = 0.05)",
    aicc = "AICc",
    aic = "AIC",
    bic = "BIC",
    rmse = "RMSE",
    mae = "MAE",
    rmse_cv = "CV RMSE",
    mae_cv = "CV MAE",
    error_sd_cv = "CV Error SD",
    error_variance_cv = "CV Error Variance",
    valid_forecasts = "Valid Forecasts",
    valid_origins = "Valid Origins",
    mean_origin_rmse = "Mean Origin RMSE",
    sd_origin_rmse = "SD Origin RMSE",
    min_origin_rmse = "Min Origin RMSE",
    max_origin_rmse = "Max Origin RMSE",
    cv_origin_rmse = "CV of Origin RMSE",
    test_rmse = "Test RMSE",
    horizon = "Horizon",
    date = "Date",
    observed = "Observed",
    predicted = "Predicted",
    error = "Error",
    seasonal_p = "P",
    seasonal_d = "D",
    seasonal_q = "Q",
    seasonal_period = "m",
    Theil.s.U = "Theil's U"
  )

  vapply(col_name, function(name) {
    if (name %in% names(overrides)) {
      return(unname(overrides[[name]]))
    }
    if (grepl("^(Holdout |h = |Mean)", name)) {
      return(name)
    }
    if (name %in% c("ME", "RMSE", "MAE", "MPE", "MAPE", "MASE", "ACF1", "Theil's U", "p", "d", "q")) {
      return(name)
    }
    cleaned <- gsub("[_.]+", " ", name)
    words <- strsplit(cleaned, " ", fixed = TRUE)[[1L]]
    words <- paste0(toupper(substr(words, 1L, 1L)), substring(words, 2L))
    paste(words, collapse = " ")
  }, character(1), USE.NAMES = FALSE)
}

humanize_artifact_title <- function(relative_name) {
  stem <- sub("\\.(csv|txt|png)$", "", relative_name, ignore.case = TRUE)
  stem <- sub("^resultado_etapa_[0-9]{2}_", "", stem)
  stem <- sub("^grafico_[0-9]{2}_", "", stem)

  overrides <- c(
    series_configuration = "Series Configuration Summary",
    descriptive_statistics = "Descriptive Statistics",
    full_series_summary = "Full-Series Statistical Summary",
    stationarity_and_differencing_tests = "Stationarity and Differencing Tests (ADF & KPSS)",
    regression_summary = "Linear Trend Regression Summary",
    regression_residual_diagnostics = "Regression Residual Diagnostics",
    regression_residual_normality = "Regression Residual Normality Test",
    ets_training_aicc_comparison = "ETS Candidate Comparison (Training AICc)",
    ets_final_test_metrics = "ETS Holdout Test Metrics",
    ets_residual_normality = "ETS Residual Normality Test",
    ets_candidate_summaries = "ETS Candidate Model Summaries",
    ets_residual_diagnostics = "ETS Residual Diagnostics",
    ets_cv_origin_summary = "ETS Rolling-Origin Cross-Validation Summary",
    summary_ets_full_series_refit = "ETS Full-Series Refit Summary",
    arima_aic_comparison = "ARIMA Candidate Comparison (AIC / BIC)",
    arima_shortlist = "ARIMA Pre-CV Shortlist",
    arima_holdout_size_analysis = "ARIMA Internal Holdout Size Analysis (Wide Format — RMSE)",
    summary_best_arima_pre_cv = "Best Pre-CV ARIMA Summary",
    arima_cross_validation = "ARIMA Rolling-Origin Cross-Validation Summary",
    arima_cv_by_horizon = "ARIMA Cross-Validation Metrics by Horizon (Wide Format)",
    arima_final_test = "ARIMA Final Holdout Forecasts vs. Observed",
    arima_final_test_metrics = "ARIMA Final Holdout Test Metrics",
    arima_residual_normality = "ARIMA Residual Normality Test",
    arima_residual_diagnostics = "ARIMA Residual Diagnostics",
    summary_arima_selected_cv = "CV-Selected ARIMA Model Summary",
    summary_arima_full_series_refit = "ARIMA Full-Series Refit Summary",
    sarima_aic_comparison = "SARIMA Candidate Comparison (AIC / BIC)",
    sarima_shortlist = "SARIMA Pre-CV Shortlist",
    sarima_holdout_size_analysis = "SARIMA Internal Holdout Size Analysis (Wide Format — RMSE)",
    best_sarima_pre_cv_metrics = "Best Pre-CV SARIMA Metrics",
    sarima_pre_cv_residual_normality = "Pre-CV SARIMA Residual Normality Test",
    sarima_pre_cv_residual_diagnostics = "Pre-CV SARIMA Residual Diagnostics",
    summary_best_sarima_pre_cv = "Best Pre-CV SARIMA Summary",
    sarima_cross_validation = "SARIMA Rolling-Origin Cross-Validation Summary",
    sarima_cv_by_horizon = "SARIMA Cross-Validation Metrics by Horizon (Wide Format)",
    sarima_final_test = "SARIMA Final Holdout Forecasts vs. Observed",
    sarima_final_test_metrics = "SARIMA Final Holdout Test Metrics",
    sarima_residual_normality = "SARIMA Residual Normality Test",
    sarima_residual_diagnostics = "SARIMA Residual Diagnostics",
    summary_sarima_selected_cv = "CV-Selected SARIMA Model Summary",
    summary_sarima_full_series_refit = "SARIMA Full-Series Refit Summary"
  )

  if (stem %in% names(overrides)) {
    return(unname(overrides[[stem]]))
  }

  cleaned <- gsub("_+", " ", stem)
  words <- strsplit(cleaned, " ", fixed = TRUE)[[1L]]
  acronyms <- c("ets", "arima", "sarima", "cv", "aic", "aicc", "bic", "adf", "kpss", "stl", "acf", "pacf", "rmse", "mae", "qq")
  words <- vapply(words, function(w) {
    if (tolower(w) %in% acronyms) {
      toupper(w)
    } else if (tolower(w) == "boxcox") {
      "Box-Cox"
    } else {
      paste0(toupper(substr(w, 1L, 1L)), substring(w, 2L))
    }
  }, character(1))
  paste(words, collapse = " ")
}

# ------------------------------------------------------------
# 1.2. Numeric formatting and best-row detection
# ------------------------------------------------------------

is_integer_like <- function(values) {
  non_na <- values[!is.na(values)]
  if (!length(non_na)) {
    return(FALSE)
  }
  all(abs(non_na - round(non_na)) < 1e-9)
}

format_numeric_column <- function(values, col_name = "") {
  num_values <- suppressWarnings(as.numeric(values))
  if (all(is.na(num_values))) {
    return(as.character(values))
  }

  lower_name <- tolower(col_name)
  is_pvalue <- lower_name %in% c("p_value", "p-value", "pvalue")
  is_int_col <- lower_name %in% c(
    "p", "d", "q", "seasonal_p", "seasonal_d", "seasonal_q", "seasonal_period",
    "horizon", "valid_forecasts", "valid_origins", "observations",
    "train_observations", "test_observations"
  ) || is_integer_like(num_values)

  vapply(seq_along(num_values), function(idx) {
    val <- num_values[idx]
    if (is.na(val)) {
      return("—")
    }
    if (is_int_col && !is_pvalue) {
      return(formatC(round(val), format = "d"))
    }
    if (is_pvalue) {
      if (val < 1e-4 && val > 0) {
        return(formatC(val, format = "e", digits = 2))
      }
      return(formatC(val, format = "f", digits = 4))
    }
    if (abs(val) >= 1000) {
      return(formatC(val, format = "f", digits = 2, big.mark = ","))
    }
    if (abs(val) > 0 && abs(val) < 1e-4) {
      return(formatC(val, format = "e", digits = 2))
    }
    formatC(val, format = "f", digits = 4)
  }, character(1))
}

find_best_row_index <- function(table_data) {
  if (!is.data.frame(table_data) || nrow(table_data) < 2L) {
    return(NA_integer_)
  }
  if (!"model" %in% tolower(names(table_data))) {
    return(NA_integer_)
  }

  priority_cols <- c(
    "rmse_cv", "mean_origin_rmse", "Mean RMSE", "Mean",
    "rmse", "RMSE", "test_rmse", "aicc", "aic", "bic"
  )
  matched_col <- priority_cols[priority_cols %in% names(table_data)]
  if (!length(matched_col)) {
    return(NA_integer_)
  }

  vals <- suppressWarnings(as.numeric(table_data[[matched_col[1L]]]))
  if (all(is.na(vals))) {
    return(NA_integer_)
  }
  which.min(vals)
}

# ============================================================
# 2. STAGE METADATA, EXPLANATIONS, AND LATEX FORMULAS
# ============================================================

get_report_stage_metadata <- function() {
  list(
    list(
      stage = 1L,
      short_title = "01. Setup & Box-Cox",
      title = "Series Setup, Split, and Transformation Configuration",
      description = paste(
        "Validates calendar timestamps, splits the series chronologically into an untouched",
        "training set and final holdout test set, estimates seasonal frequency and Box-Cox",
        "parameters strictly on training data, and determines post-transformation differencing",
        "orders for ARIMA and SARIMA to prevent any data leakage."
      ),
      formulas = c(
        "Box-Cox Transformation (FPP3, Sec. 3.1; forecast::BoxCox)" = "$$w_t = \\begin{cases} \\log(y_t), & \\text{if } \\lambda = 0 \\\\[6pt] \\dfrac{\\operatorname{sign}(y_t)|y_t|^{\\lambda} - 1}{\\lambda}, & \\text{otherwise} \\end{cases}$$",
        "Back-Transformation (Original Scale)" = "$$\\hat{y}_t = \\begin{cases} \\exp(\\hat{w}_t), & \\text{if } \\lambda = 0 \\\\[6pt] \\operatorname{sign}(\\lambda \\hat{w}_t + 1)\\,|\\lambda \\hat{w}_t + 1|^{1/\\lambda}, & \\text{otherwise} \\end{cases}$$"
      )
    ),
    list(
      stage = 2L,
      short_title = "02. Full Series & STL",
      title = "Full-Series Visualization, Seasonality, and Descriptive Statistics",
      description = paste(
        "Inspects the overall trajectory, train/test boundary, seasonal cycle structure,",
        "and STL (Seasonal-Trend decomposition using Loess) components across calendar dates.",
        "When Box-Cox is active, dual-scale plots compare the original and variance-stabilized views."
      ),
      formulas = c(
        "Additive STL Decomposition (FPP3, Sec. 3.2)" = "$$y_t = S_t + T_t + R_t$$",
        "Sample Mean & Standard Deviation" = "$$\\bar{y} = \\frac{1}{T}\\sum_{t=1}^{T} y_t, \\qquad s = \\sqrt{\\frac{1}{T-1}\\sum_{t=1}^{T}(y_t - \\bar{y})^2}$$"
      )
    ),
    list(
      stage = 3L,
      short_title = "03. Stationarity & Diff",
      title = "Training Autocorrelation, Differencing, and Stationarity Diagnostics",
      description = paste(
        "Evaluates serial dependence (ACF/PACF) and unit-root stationarity strictly on the",
        "active training series after Box-Cox transformation. Combines Augmented Dickey-Fuller",
        "(ADF, null hypothesis of a unit root) and KPSS (null hypothesis of level stationarity)",
        "across level, non-seasonal differences, and seasonal differences."
      ),
      formulas = c(
        "Non-Seasonal & Seasonal Differencing (Backshift Operator B)" = "$$y'_t = (1 - B)^d y_t, \\qquad (1 - B^m)^D y_t$$",
        "Sample Autocorrelation at Lag k (FPP3, Sec. 2.8)" = "$$r_k = \\frac{\\sum_{t=k+1}^{T}(y_t - \\bar{y})(y_{t-k} - \\bar{y})}{\\sum_{t=1}^{T}(y_t - \\bar{y})^2}$$"
      )
    ),
    list(
      stage = 4L,
      short_title = "04. Linear Regression",
      title = "Linear Trend Regression and Residual Diagnostics",
      description = paste(
        "Fits a deterministic linear trend baseline on the training series and inspects",
        "residual autocorrelation, homoscedasticity, and normality (Shapiro-Wilk and Q-Q plot)",
        "to verify whether a simple parametric trend suffices or stochastic dynamics remain."
      ),
      formulas = c(
        "Linear Trend Model (FPP3, Sec. 7.4)" = "$$y_t = \\beta_0 + \\beta_1 t + \\varepsilon_t, \\qquad \\varepsilon_t \\sim \\mathcal{N}(0, \\sigma^2)$$"
      )
    ),
    list(
      stage = 5L,
      short_title = "05. Initial ETS",
      title = "Initial ETS Modeling and Holdout Evaluation",
      description = paste(
        "Fits candidate Error-Trend-Seasonal (ETS) state-space specifications on the training",
        "series, ranks candidates by corrected Akaike Information Criterion (AICc), checks",
        "residual white-noise diagnostics, and evaluates the pre-CV benchmark on the holdout set."
      ),
      formulas = c(
        "Innovations State-Space ETS Formulation (FPP3, Sec. 8.5)" = "$$y_t = w(\\mathbf{x}_{t-1}) + r(\\mathbf{x}_{t-1})\\varepsilon_t, \\qquad \\mathbf{x}_t = f(\\mathbf{x}_{t-1}) + g(\\mathbf{x}_{t-1})\\varepsilon_t, \\qquad \\varepsilon_t \\sim \\mathrm{NID}(0, \\sigma^2)$$",
        "Corrected AIC (FPP3, Sec. 8.6)" = "$$\\mathrm{AIC} = -2\\log(L) + 2k, \\qquad \\mathrm{AIC}_c = \\mathrm{AIC} + \\frac{2k(k + 1)}{T - k - 1}$$"
      )
    ),
    list(
      stage = 6L,
      short_title = "06. ETS Cross-Val",
      title = "ETS Rolling-Origin Cross-Validation and Full-Series Future Forecast",
      description = paste(
        "Selects the best ETS specification using expanding-window rolling-origin",
        "cross-validation drawn strictly from training data. The CV-selected model is",
        "evaluated once on the untouched final test set and then refit on the full series",
        "to generate post-selection future forecasts."
      ),
      formulas = c(
        "Rolling-Origin Forecast Error & Origin RMSE (FPP3, Sec. 5.8 & 5.10)" = "$$e_{t+h} = y_{t+h} - \\hat{y}_{t+h \\mid t}, \\qquad \\mathrm{RMSE}_t = \\sqrt{\\frac{1}{H}\\sum_{h=1}^{H} e_{t+h}^2}$$"
      )
    ),
    list(
      stage = 7L,
      short_title = "07. Initial ARIMA",
      title = "Initial ARIMA Search and Shortlist Selection",
      description = paste(
        "Explores non-seasonal ARIMA(p, d, q) candidates with training-estimated differencing",
        "order d, compares internal holdout RMSE across multiple window sizes, ranks",
        "candidates by AIC/BIC, and builds a shortlist for rolling-origin cross-validation."
      ),
      formulas = c(
        "ARIMA(p, d, q) Backshift Form (FPP3, Sec. 9.5)" = "$$\\phi(B)(1 - B)^d y_t = c + \\theta(B)\\varepsilon_t$$",
        "AR & MA Polynomials in B" = "$$\\phi(B) = 1 - \\phi_1 B - \\dots - \\phi_p B^p, \\qquad \\theta(B) = 1 + \\theta_1 B + \\dots + \\theta_q B^q$$"
      )
    ),
    list(
      stage = 8L,
      short_title = "08. ARIMA Cross-Val",
      title = "ARIMA Rolling-Origin Cross-Validation and Full-Series Future Forecast",
      description = paste(
        "Evaluates the ARIMA shortlist over expanding-window origins on training data across",
        "horizons h = 1, ..., H. The lowest-RMSE specification is checked for residual",
        "diagnostics, scored once on the final holdout test set, and refit on the full series."
      ),
      formulas = c(
        "Pooled Cross-Validation RMSE & MAE (FPP3, Sec. 5.8)" = "$$\\mathrm{RMSE}_{\\mathrm{CV}} = \\sqrt{\\operatorname{mean}(e_{t+h}^2)}, \\qquad \\mathrm{MAE}_{\\mathrm{CV}} = \\operatorname{mean}(|e_{t+h}|)$$"
      )
    ),
    list(
      stage = 9L,
      short_title = "09. Initial SARIMA",
      title = "Initial SARIMA Search and Shortlist Selection",
      description = paste(
        "Extends the ARIMA search with seasonal autoregressive, differencing, and moving-average",
        "terms at frequency m. Seasonal differencing D is estimated first, followed by non-seasonal",
        "d on the seasonally differenced training series to avoid over-differencing."
      ),
      formulas = c(
        "Seasonal ARIMA(p, d, q)(P, D, Q)[m] (FPP3, Sec. 9.9)" = "$$\\phi(B)\\Phi(B^m)(1 - B)^d(1 - B^m)^D y_t = c + \\theta(B)\\Theta(B^m)\\varepsilon_t$$"
      )
    ),
    list(
      stage = 10L,
      short_title = "10. SARIMA Cross-Val",
      title = "SARIMA Rolling-Origin Cross-Validation and Full-Series Future Forecast",
      description = paste(
        "Compares the SARIMA shortlist via expanding-window rolling-origin cross-validation,",
        "diagnoses residuals of the winning specification, evaluates final holdout accuracy once,",
        "and refits the fixed specification on the full series for multi-step future forecasting."
      ),
      formulas = c(
        "Holdout Forecast Error & Ljung-Box Q* Statistic (FPP3, Sec. 5.4)" = "$$e_{T+h} = y_{T+h} - \\hat{y}_{T+h \\mid T}, \\qquad Q^* = T(T + 2)\\sum_{k=1}^{\\ell}(T - k)^{-1} r_k^2$$"
      )
    )
  )
}

# ============================================================
# 3. DEDUPLICATION, WIDE PIVOTING, AND ARTIFACT RENDERING
# ============================================================

# ------------------------------------------------------------
# 3.1. Deduplicate alias CSVs when canonical stage CSV exists
# ------------------------------------------------------------

deduplicate_stage_csvs <- function(csv_paths, stage_relative_names) {
  if (!length(csv_paths)) {
    return(csv_paths)
  }

  alias_to_canonical <- c(
    "ets_cv_summary.csv" = "resultado_etapa_06_ets_cv_origin_summary.csv",
    "resumo_ets.csv" = "resultado_etapa_06_ets_cv_origin_summary.csv",
    "arima_shortlist.csv" = "resultado_etapa_07_arima_shortlist.csv",
    "arima_cv_summary.csv" = "resultado_etapa_08_arima_cross_validation.csv",
    "sarima_shortlist.csv" = "resultado_etapa_09_sarima_shortlist.csv",
    "sarima_cv_summary.csv" = "resultado_etapa_10_sarima_cross_validation.csv"
  )

  keep_mask <- !vapply(stage_relative_names, function(rel) {
    rel %in% names(alias_to_canonical) &&
      alias_to_canonical[[rel]] %in% stage_relative_names
  }, logical(1))

  csv_paths[keep_mask]
}

# ------------------------------------------------------------
# 3.2. Executive banner badges and Stage 01 configuration cards
# ------------------------------------------------------------

render_executive_badges <- function(config_df, series_file_prefix) {
  badges <- c(
    sprintf("<span class=\"meta-pill\"><strong>Prefix:</strong> <code>%s</code></span>", escape_html(series_file_prefix))
  )

  if (!is.null(config_df) && is.data.frame(config_df) && nrow(config_df) >= 1L) {
    row <- config_df[1L, , drop = FALSE]
    get_val <- function(col) {
      if (col %in% names(row) && !is.na(row[[col]][1L]) && nzchar(as.character(row[[col]][1L]))) {
        as.character(row[[col]][1L])
      } else {
        NULL
      }
    }

    start_d <- get_val("start_date")
    end_d <- get_val("end_date")
    if (!is.null(start_d) && !is.null(end_d)) {
      badges <- c(badges, sprintf(
        "<span class=\"meta-pill\"><strong>Period:</strong> %s &rarr; %s</span>",
        escape_html(start_d), escape_html(end_d)
      ))
    }

    gran <- get_val("date_granularity")
    n_obs <- get_val("observations")
    if (!is.null(gran) || !is.null(n_obs)) {
      label <- paste(c(
        if (!is.null(n_obs)) paste0(n_obs, " obs"),
        if (!is.null(gran)) gran
      ), collapse = " &middot; ")
      badges <- c(badges, sprintf("<span class=\"meta-pill\"><strong>Series:</strong> %s</span>", label))
    }

    freq <- get_val("selected_seasonal_frequency")
    if (!is.null(freq)) {
      badges <- c(badges, sprintf("<span class=\"meta-pill\"><strong>Seasonality:</strong> m = %s</span>", escape_html(freq)))
    }

    bc_mode <- get_val("selected_boxcox_mode")
    bc_lambda <- get_val("boxcox_lambda")
    if (!is.null(bc_mode)) {
      bc_text <- if (!is.null(bc_lambda) && bc_mode != "none") {
        sprintf("%s (&lambda; = %s)", escape_html(bc_mode), escape_html(format_numeric_column(bc_lambda, "lambda")))
      } else {
        escape_html(bc_mode)
      }
      badges <- c(badges, sprintf("<span class=\"meta-pill\"><strong>Box-Cox:</strong> %s</span>", bc_text))
    }
  }

  paste0("<div class=\"meta-badges\">", paste(badges, collapse = ""), "</div>")
}

render_config_summary <- function(table_data) {
  if (!is.data.frame(table_data) || nrow(table_data) < 1L) {
    return("<p class=\"empty-note\">No configuration rows available.</p>")
  }
  row <- table_data[1L, , drop = FALSE]

  pick_val <- function(col, digits = NULL) {
    if (!col %in% names(row)) {
      return("—")
    }
    val <- row[[col]][1L]
    if (is.na(val) || !nzchar(as.character(val))) {
      return("—")
    }
    if (!is.null(digits) && is.numeric(val)) {
      return(formatC(val, format = "f", digits = digits))
    }
    as.character(val)
  }

  make_topic_block <- function(topic_title, items) {
    list_items <- vapply(names(items), function(label) {
      sprintf(
        "<li><strong>%s:</strong> <code>%s</code></li>",
        escape_html(label), escape_html(items[[label]])
      )
    }, character(1))
    paste0(
      "<div class=\"config-topic\">",
      "<h4>", escape_html(topic_title), "</h4>",
      "<ul>", paste(list_items, collapse = ""), "</ul>",
      "</div>"
    )
  }

  topics <- c(
    make_topic_block("Series & Calendar", list(
      "Series Name" = pick_val("series"),
      "Observations" = pick_val("observations"),
      "Granularity" = pick_val("date_granularity"),
      "Date Range" = paste(pick_val("start_date"), "to", pick_val("end_date")),
      "Seasonal Frequency (m)" = paste0(
        pick_val("selected_seasonal_frequency"),
        if (identical(as.character(pick_val("automatic_seasonal_frequency")), "TRUE")) " (auto)" else " (configured)"
      )
    )),
    make_topic_block("Train / Holdout Split", list(
      "Training Observations" = pick_val("train_observations"),
      "Holdout Test Observations" = pick_val("test_observations"),
      "Configured Test Ratio" = pick_val("configured_test_ratio", digits = 2)
    )),
    make_topic_block("Transformation & Differencing", list(
      "Box-Cox Mode" = pick_val("selected_boxcox_mode"),
      "Box-Cox Lambda" = pick_val("boxcox_lambda", digits = 4),
      "ARIMA Order d" = pick_val("selected_arima_d"),
      "SARIMA Seasonal Order D" = pick_val("selected_seasonal_d"),
      "SARIMA Non-Seasonal Order d" = pick_val("selected_sarima_d")
    )),
    make_topic_block("Cross-Validation & Future Horizon", list(
      "CV Initial Window" = pick_val("cv_initial_window"),
      "CV Forecast Horizon" = pick_val("cv_horizon"),
      "CV Rolling Origins" = pick_val("cv_origin_count"),
      "Future Forecast Horizon" = pick_val("future_horizon")
    ))
  )

  paste0(
    "<div class=\"artifact\">",
    "<h3>Series Configuration Summary</h3>",
    "<div class=\"config-summary\">", paste(topics, collapse = ""), "</div>",
    "</div>"
  )
}

# Render residual normality test table with an explicit hypothesis-test decision
# at the specified confidence level (default 95%, alpha = 0.05).
render_normality_test_artifact <- function(table_data, title, alpha = 0.05) {
  conf_pct <- round((1 - alpha) * 100)
  augmented <- table_data

  p_vals <- suppressWarnings(as.numeric(augmented$p_value))
  statuses <- if ("status" %in% names(augmented)) as.character(augmented$status) else rep("Executed", nrow(augmented))

  decisions <- vapply(seq_len(nrow(augmented)), function(idx) {
    if (!identical(statuses[idx], "Executed") || is.na(p_vals[idx])) {
      return("Not evaluated")
    }
    if (p_vals[idx] < alpha) {
      sprintf("Reject H0 (non-normal at %d%% confidence)", conf_pct)
    } else {
      sprintf("Do not reject H0 (consistent with normality at %d%% confidence)", conf_pct)
    }
  }, character(1))

  augmented$decision <- decisions

  # Build concise conclusion callout lines for each evaluated test row.
  summary_items <- vapply(seq_len(nrow(augmented)), function(idx) {
    test_label <- if ("test" %in% names(augmented)) as.character(augmented$test[idx]) else "Normality test"
    if (!identical(statuses[idx], "Executed") || is.na(p_vals[idx])) {
      return(sprintf(
        "<div class=\"decision-line decision-neutral\"><strong>%s:</strong> %s.</div>",
        escape_html(test_label), escape_html(statuses[idx])
      ))
    }
    p_str <- format_numeric_column(p_vals[idx], "p_value")
    if (p_vals[idx] < alpha) {
      sprintf(
        "<div class=\"decision-line decision-reject\"><strong>%s:</strong> $p = %s &lt; %.2f$ &rarr; <strong>Reject $H_0$</strong> at the %d%% confidence level (statistically significant departure from normality).</div>",
        escape_html(test_label), escape_html(p_str), alpha, conf_pct
      )
    } else {
      sprintf(
        "<div class=\"decision-line decision-retain\"><strong>%s:</strong> $p = %s \\ge %.2f$ &rarr; <strong>Do not reject $H_0$</strong> at the %d%% confidence level (no statistically significant evidence against normality).</div>",
        escape_html(test_label), escape_html(p_str), alpha, conf_pct
      )
    }
  }, character(1))

  paste0(
    "<div class=\"artifact\">",
    "<h3>", escape_html(title), "</h3>",
    "<p class=\"table-note\">Null hypothesis $H_0$: residuals follow a normal distribution (evaluated at ",
    conf_pct, "% confidence level, $\\alpha = ", sprintf("%.2f", alpha), "$).</p>",
    "<div class=\"decision-box\">", paste(summary_items, collapse = ""), "</div>",
    render_html_table(augmented, highlight_best = FALSE),
    "</div>"
  )
}

# ------------------------------------------------------------
# 3.3. Long-to-wide pivoting (pure base R)
# ------------------------------------------------------------

# Pivot holdout_size_analysis (model, holdout_size, rmse) to wide format:
# rows = model, columns = each holdout size + Mean RMSE, sorted ascending.
pivot_holdout_size_wide <- function(table_data) {
  models <- unique(as.character(table_data$model))
  sizes <- sort(unique(as.numeric(table_data$holdout_size)))

  wide_df <- data.frame(model = models, stringsAsFactors = FALSE)
  size_col_names <- character(length(sizes))

  for (idx in seq_along(sizes)) {
    sz <- sizes[idx]
    col_label <- paste0("Holdout ", formatC(sz, format = "d"))
    size_col_names[idx] <- col_label
    vals <- vapply(models, function(m) {
      matched <- table_data$rmse[
        as.character(table_data$model) == m &
          as.numeric(table_data$holdout_size) == sz
      ]
      if (!length(matched)) NA_real_ else mean(as.numeric(matched), na.rm = TRUE)
    }, numeric(1))
    wide_df[[col_label]] <- vals
  }

  metric_matrix <- as.matrix(wide_df[, size_col_names, drop = FALSE])
  wide_df[["Mean RMSE"]] <- apply(metric_matrix, 1L, function(r) {
    if (all(is.na(r))) NA_real_ else mean(r, na.rm = TRUE)
  })

  wide_df <- wide_df[order(wide_df[["Mean RMSE"]], na.last = TRUE), , drop = FALSE]
  rownames(wide_df) <- NULL
  wide_df
}

# Pivot cv_by_horizon (model, horizon, <metric>) for one metric into wide format:
# rows = model, columns = h = 1 .. h = H + Mean, sorted ascending by Mean.
pivot_cv_metric_wide <- function(table_data, metric_col) {
  models <- unique(as.character(table_data$model))
  horizons <- sort(unique(as.numeric(table_data$horizon)))

  wide_df <- data.frame(model = models, stringsAsFactors = FALSE)
  horizon_cols <- character(length(horizons))

  for (idx in seq_along(horizons)) {
    h_val <- horizons[idx]
    col_label <- paste0("h = ", formatC(h_val, format = "d"))
    horizon_cols[idx] <- col_label
    vals <- vapply(models, function(m) {
      matched <- table_data[[metric_col]][
        as.character(table_data$model) == m &
          as.numeric(table_data$horizon) == h_val
      ]
      if (!length(matched)) NA_real_ else mean(as.numeric(matched), na.rm = TRUE)
    }, numeric(1))
    wide_df[[col_label]] <- vals
  }

  metric_matrix <- as.matrix(wide_df[, horizon_cols, drop = FALSE])
  wide_df[["Mean"]] <- apply(metric_matrix, 1L, function(r) {
    if (all(is.na(r))) NA_real_ else mean(r, na.rm = TRUE)
  })

  wide_df <- wide_df[order(wide_df[["Mean"]], na.last = TRUE), , drop = FALSE]
  rownames(wide_df) <- NULL
  wide_df
}

# ------------------------------------------------------------
# 3.4. Standard HTML table and tabbed CV-by-horizon renderers
# ------------------------------------------------------------

render_html_table <- function(table_data, highlight_best = TRUE) {
  if (!is.data.frame(table_data) || !ncol(table_data)) {
    return("<p class=\"empty-note\">No columns to display.</p>")
  }

  # Place "model" column first when it appears at the end (e.g., forecast::accuracy() output).
  if ("model" %in% names(table_data) && names(table_data)[1L] != "model") {
    ordered_cols <- c("model", setdiff(names(table_data), "model"))
    table_data <- table_data[, ordered_cols, drop = FALSE]
  }

  col_names <- names(table_data)
  display_headers <- humanize_column_name(col_names)
  is_num_col <- vapply(table_data, function(col) {
    is.numeric(col) || is.integer(col)
  }, logical(1))

  formatted_cols <- lapply(seq_along(col_names), function(idx) {
    if (is_num_col[idx]) {
      format_numeric_column(table_data[[idx]], col_names[idx])
    } else {
      vals <- as.character(table_data[[idx]])
      vals[is.na(vals) | !nzchar(vals)] <- "—"
      vals
    }
  })

  best_row <- if (highlight_best) find_best_row_index(table_data) else NA_integer_

  header_cells <- vapply(seq_along(col_names), function(idx) {
    cls <- if (is_num_col[idx]) " class=\"num\"" else ""
    paste0("<th", cls, ">", escape_html(display_headers[idx]), "</th>")
  }, character(1))

  body_rows <- if (nrow(table_data) > 0L) {
    vapply(seq_len(nrow(table_data)), function(row_idx) {
      cells <- vapply(seq_along(col_names), function(col_idx) {
        cls <- if (is_num_col[col_idx]) " class=\"num\"" else ""
        cell_text <- escape_html(formatted_cols[[col_idx]][row_idx])
        if (col_idx == 1L && !is.na(best_row) && row_idx == best_row) {
          cell_text <- paste0(cell_text, " <span class=\"best-badge\">Best</span>")
        }
        paste0("<td", cls, ">", cell_text, "</td>")
      }, character(1))
      row_cls <- if (!is.na(best_row) && row_idx == best_row) " class=\"best-row\"" else ""
      paste0("<tr", row_cls, ">", paste(cells, collapse = ""), "</tr>")
    }, character(1))
  } else {
    "<tr><td colspan=\"100\" class=\"empty-note\">No rows to display.</td></tr>"
  }

  paste0(
    "<div class=\"table-wrap\"><table><thead><tr>",
    paste(header_cells, collapse = ""),
    "</tr></thead><tbody>",
    paste(body_rows, collapse = ""),
    "</tbody></table></div>"
  )
}

render_cv_by_horizon_tabset <- function(table_data, title, tabset_id) {
  metric_specs <- list(
    list(col = "rmse", label = "RMSE"),
    list(col = "mae", label = "MAE"),
    list(col = "error_sd", label = "Error SD"),
    list(col = "error_variance", label = "Error Variance")
  )
  available_specs <- Filter(function(spec) spec$col %in% names(table_data), metric_specs)

  if (!length(available_specs)) {
    return(paste0(
      "<div class=\"artifact\"><h3>", escape_html(title), "</h3>",
      render_html_table(table_data), "</div>"
    ))
  }

  tab_buttons <- vapply(seq_along(available_specs), function(idx) {
    spec <- available_specs[[idx]]
    active_cls <- if (idx == 1L) " active" else ""
    aria_sel <- if (idx == 1L) "true" else "false"
    panel_id <- paste0(tabset_id, "-", spec$col)
    sprintf(
      "<button type=\"button\" class=\"tab-btn%s\" role=\"tab\" aria-selected=\"%s\" data-tab-target=\"%s\">%s</button>",
      active_cls, aria_sel, escape_html(panel_id), escape_html(spec$label)
    )
  }, character(1))

  tab_panels <- vapply(seq_along(available_specs), function(idx) {
    spec <- available_specs[[idx]]
    active_cls <- if (idx == 1L) " active" else ""
    panel_id <- paste0(tabset_id, "-", spec$col)
    wide_df <- pivot_cv_metric_wide(table_data, spec$col)
    sprintf(
      "<div id=\"%s\" class=\"tab-panel%s\" role=\"tabpanel\">%s</div>",
      escape_html(panel_id), active_cls, render_html_table(wide_df, highlight_best = TRUE)
    )
  }, character(1))

  origin_note <- ""
  if ("valid_origins" %in% names(table_data)) {
    origins_vals <- unique(stats::na.omit(as.numeric(table_data$valid_origins)))
    if (length(origins_vals) == 1L) {
      origin_note <- sprintf(
        "<p class=\"table-note\">Evaluated across %s valid rolling origins per horizon. Models are sorted by ascending mean metric.</p>",
        formatC(origins_vals[1L], format = "d")
      )
    }
  }

  paste0(
    "<div class=\"artifact\">",
    "<h3>", escape_html(title), "</h3>",
    origin_note,
    "<div class=\"panel-tabset\" data-tabset=\"", escape_html(tabset_id), "\">",
    "<div class=\"tab-nav\" role=\"tablist\">", paste(tab_buttons, collapse = ""), "</div>",
    paste(tab_panels, collapse = ""),
    "</div></div>"
  )
}

# ------------------------------------------------------------
# 3.5. Bibliography / References section
# ------------------------------------------------------------

render_references_section <- function() {
  paste0(
    "<section class=\"stage references-section\" id=\"references\">",
    "<div class=\"stage-header\"><h2>References</h2></div>",
    "<p class=\"table-note\">Mathematical notation and forecasting methodology follow Hyndman &amp; Athanasopoulos (FPP3), with Box-Cox transformations grounded in Box &amp; Cox (1964) and the R <code>forecast</code> package.</p>",
    "<ul class=\"references-list\">",
    "<li><strong>Box-Cox Transformation (Foundational Paper):</strong> ",
    "Box, G. E. P., &amp; Cox, D. R. (1964). <em>An Analysis of Transformations</em>. ",
    "Journal of the Royal Statistical Society: Series B (Methodological), 26(2), 211&ndash;252.</li>",
    "<li><strong>Box-Cox Implementation in R (<code>forecast</code> package):</strong> ",
    "Hyndman, R. J., Athanasopoulos, G., Bergmeir, C., Caceres, G., Chhay, L., O&apos;Hara-Wild, M., Petropoulos, F., Razbash, S., Wang, E., &amp; Yasmeen, F. ",
    "<em>forecast (v9.0.1): Box-Cox Transformation (<code>BoxCox</code>, <code>InvBoxCox</code>, <code>BoxCox.lambda</code>)</em>. RDocumentation. ",
    "<a href=\"https://www.rdocumentation.org/packages/forecast/versions/9.0.1/topics/BoxCox\" target=\"_blank\" rel=\"noopener noreferrer\">https://www.rdocumentation.org/packages/forecast/versions/9.0.1/topics/BoxCox</a></li>",
    "<li><strong>Time Series Analysis &amp; Forecasting Reference:</strong> ",
    "Hyndman, R. J., &amp; Athanasopoulos, G. (2021). <em>Forecasting: Principles and Practice</em> (3rd ed.). OTexts: Melbourne, Australia. ",
    "<a href=\"https://otexts.com/fpp3/\" target=\"_blank\" rel=\"noopener noreferrer\">https://otexts.com/fpp3/</a></li>",
    "</ul>",
    "</section>"
  )
}

# ============================================================
# 4. QUARTO-INSPIRED CSS, KATEX HEAD, AND VANILLA JS
# ============================================================

build_quarto_style_css <- function() {
  paste(c(
    ":root {",
    "  --bg: #ffffff;",
    "  --bg-subtle: #f8fafc;",
    "  --bg-callout: #f1f5f9;",
    "  --bg-formula: #f8faff;",
    "  --border: #e2e8f0;",
    "  --border-strong: #cbd5e1;",
    "  --text: #1e293b;",
    "  --text-muted: #64748b;",
    "  --primary: #17365d;",
    "  --accent: #2563eb;",
    "  --accent-soft: #eff6ff;",
    "  --best-bg: #ecfdf5;",
    "  --best-text: #065f46;",
    "  --best-border: #a7f3d0;",
    "  --reject-bg: #fef2f2;",
    "  --reject-border: #fca5a5;",
    "  --reject-text: #991b1b;",
    "  --retain-bg: #ecfdf5;",
    "  --retain-border: #6ee7b7;",
    "  --retain-text: #065f46;",
    "  --btn-radius: 6px;",
    "  --font-sans: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, 'Helvetica Neue', Arial, sans-serif;",
    "  --font-mono: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, 'Liberation Mono', monospace;",
    "}",
    "* { box-sizing: border-box; }",
    "html { scroll-behavior: smooth; }",
    "body { margin: 0; font-family: var(--font-sans); font-size: 15.5px; line-height: 1.65; color: var(--text); background: var(--bg); }",
    ".main-content { max-width: 1140px; width: 100%; margin: 0 auto; padding: 2.25rem 2rem 4rem; }",
    ".report-header { padding-bottom: 1.4rem; margin-bottom: 1.75rem; border-bottom: 2px solid var(--border); }",
    ".report-kicker { font-size: 0.8rem; font-weight: 700; text-transform: uppercase; letter-spacing: 0.08em; color: var(--accent); margin: 0 0 0.35rem; }",
    ".report-header h1 { margin: 0 0 0.85rem; font-size: 2rem; line-height: 1.2; color: var(--primary); letter-spacing: -0.02em; }",
    ".meta-badges { display: flex; flex-wrap: wrap; gap: 0.5rem; }",
    ".meta-pill { display: inline-flex; align-items: center; gap: 0.3rem; padding: 0.25rem 0.65rem; font-size: 0.84rem; background: var(--bg-subtle); border: 1px solid var(--border); border-radius: 0; color: var(--text); }",
    ".meta-pill code { font-family: var(--font-mono); font-size: 0.82rem; color: var(--primary); }",
    ".toc-top { margin: 0 0 2.25rem; padding: 1.15rem 1.35rem; background: var(--bg-subtle); border: 1px solid var(--border); border-radius: 0; }",
    ".toc-top-header { display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between; gap: 0.75rem; margin-bottom: 0.85rem; padding-bottom: 0.65rem; border-bottom: 1px solid var(--border); }",
    ".toc-brand { font-size: 0.82rem; font-weight: 700; text-transform: uppercase; letter-spacing: 0.08em; color: var(--primary); }",
    ".toc-list { list-style: none; padding: 0; margin: 0; display: grid; grid-template-columns: repeat(auto-fit, minmax(260px, 1fr)); gap: 0.25rem 1.5rem; }",
    ".toc-link { display: block; padding: 0.3rem 0.45rem; color: var(--text); text-decoration: none; font-size: 0.9rem; line-height: 1.35; border-left: 2px solid transparent; transition: background 0.15s, color 0.15s, border-color 0.15s; }",
    ".toc-link:hover { color: var(--accent); background: var(--accent-soft); border-left-color: var(--accent); }",
    ".btn-subtle { padding: 0.42rem 0.85rem; font-size: 0.82rem; font-weight: 600; font-family: inherit; color: var(--primary); background: #fff; border: 1px solid var(--border-strong); border-radius: var(--btn-radius); cursor: pointer; transition: background 0.15s, border-color 0.15s, color 0.15s; }",
    ".btn-subtle:hover { background: var(--accent-soft); border-color: var(--accent); color: var(--accent); }",
    "section.stage { margin: 2.75rem 0; scroll-margin-top: 1.25rem; }",
    "section.stage + section.stage { padding-top: 2rem; border-top: 1px solid var(--border); }",
    ".stage-header { margin-bottom: 1rem; }",
    ".stage-header h2 { margin: 0; font-size: 1.42rem; color: var(--primary); line-height: 1.3; }",
    ".callout { border-left: 4px solid var(--accent); background: var(--bg-callout); border-radius: 0; padding: 0.9rem 1.15rem; margin: 0.9rem 0 1.25rem; }",
    ".callout-title { font-size: 0.78rem; font-weight: 700; text-transform: uppercase; letter-spacing: 0.06em; color: var(--primary); margin-bottom: 0.35rem; }",
    ".callout p { margin: 0; font-size: 0.95rem; color: var(--text); }",
    ".callout-formula { border-left-color: #4f46e5; background: var(--bg-formula); }",
    ".formula-grid { display: flex; flex-direction: column; gap: 0.65rem; }",
    ".formula-item { overflow-x: auto; padding: 0.2rem 0; }",
    ".formula-label { font-size: 0.8rem; font-weight: 600; color: var(--text-muted); margin-bottom: 0.15rem; }",
    ".formula-math { font-size: 0.98rem; }",
    ".artifact { margin: 1.65rem 0; }",
    ".artifact h3 { font-size: 1.05rem; font-weight: 600; color: var(--primary); margin: 0 0 0.55rem; }",
    ".table-note { font-size: 0.86rem; color: var(--text-muted); margin: 0 0 0.6rem; }",
    ".table-wrap { overflow-x: auto; border: 1px solid var(--border); border-radius: 0; background: #fff; }",
    "table { border-collapse: collapse; width: 100%; font-size: 0.87rem; }",
    "th, td { padding: 0.52rem 0.72rem; border-bottom: 1px solid var(--border); text-align: left; vertical-align: middle; white-space: nowrap; }",
    "th { background: var(--bg-subtle); color: var(--primary); font-weight: 600; border-bottom: 2px solid var(--border-strong); }",
    "tbody tr:last-child td { border-bottom: none; }",
    "tbody tr:hover { background: #f8fafc; }",
    "th.num, td.num { text-align: right; font-variant-numeric: tabular-nums; font-family: var(--font-mono); font-size: 0.84rem; }",
    "tr.best-row { background: var(--best-bg); }",
    "tr.best-row:hover { background: #d1fae5; }",
    "tr.best-row td { font-weight: 600; color: var(--best-text); }",
    ".best-badge { display: inline-block; margin-left: 0.4rem; padding: 0.08rem 0.42rem; font-size: 0.7rem; font-weight: 700; text-transform: uppercase; letter-spacing: 0.04em; color: var(--best-text); background: #fff; border: 1px solid var(--best-border); border-radius: 0; }",
    ".config-summary { padding: 0.25rem 0; }",
    ".config-topic { margin: 0.9rem 0; }",
    ".config-topic h4 { margin: 0 0 0.35rem; font-size: 0.94rem; font-weight: 700; color: var(--primary); }",
    ".config-topic ul { margin: 0; padding-left: 1.35rem; }",
    ".config-topic li { margin: 0.2rem 0; font-size: 0.92rem; color: var(--text); }",
    ".config-topic li code { font-family: var(--font-mono); font-size: 0.86rem; background: var(--bg-subtle); padding: 0.05rem 0.3rem; border: 1px solid var(--border); }",
    ".decision-box { margin: 0 0 0.8rem; display: flex; flex-direction: column; gap: 0.45rem; }",
    ".decision-line { padding: 0.6rem 0.85rem; font-size: 0.91rem; border-left: 4px solid var(--border-strong); background: var(--bg-subtle); border-radius: 0; }",
    ".decision-reject { border-left-color: var(--reject-border); background: var(--reject-bg); color: var(--reject-text); }",
    ".decision-retain { border-left-color: var(--retain-border); background: var(--retain-bg); color: var(--retain-text); }",
    ".decision-neutral { border-left-color: var(--border-strong); color: var(--text-muted); }",
    ".panel-tabset { border: 1px solid var(--border); border-radius: 0; overflow: hidden; background: #fff; }",
    ".tab-nav { display: flex; flex-wrap: wrap; gap: 0.35rem; padding: 0.5rem 0.65rem; background: var(--bg-subtle); border-bottom: 1px solid var(--border); }",
    ".tab-btn { padding: 0.38rem 0.85rem; font-size: 0.84rem; font-weight: 600; font-family: inherit; color: var(--text-muted); background: #fff; border: 1px solid var(--border-strong); border-radius: var(--btn-radius); cursor: pointer; transition: background 0.15s, color 0.15s, border-color 0.15s; }",
    ".tab-btn:hover { color: var(--primary); border-color: var(--accent); }",
    ".tab-btn.active { color: #fff; background: var(--accent); border-color: var(--accent); }",
    ".tab-panel { display: none; padding: 0.75rem; }",
    ".tab-panel.active { display: block; }",
    ".tab-panel .table-wrap { border: none; }",
    "details.text-artifact { margin: 1.15rem 0; border: 1px solid var(--border); border-radius: 0; background: var(--bg-subtle); }",
    "details.text-artifact summary { cursor: pointer; padding: 0.68rem 1rem; font-weight: 600; font-size: 0.94rem; color: var(--primary); list-style: none; display: flex; align-items: center; justify-content: space-between; }",
    "details.text-artifact summary::-webkit-details-marker { display: none; }",
    "details.text-artifact summary::after { content: 'Show output'; font-size: 0.78rem; font-weight: 500; color: var(--accent); }",
    "details.text-artifact[open] summary::after { content: 'Hide output'; }",
    "details.text-artifact pre { margin: 0; padding: 1rem; border-top: 1px solid var(--border); background: #ffffff; font-family: var(--font-mono); font-size: 0.81rem; line-height: 1.48; white-space: pre-wrap; overflow-x: auto; border-radius: 0; }",
    "figure { margin: 1.35rem 0; padding: 0.75rem; background: #fff; border: 1px solid var(--border); border-radius: 0; }",
    "figure img { display: block; max-width: 100%; height: auto; margin: 0 auto; cursor: zoom-in; border-radius: 0; }",
    "figcaption { margin-top: 0.55rem; font-size: 0.85rem; color: var(--text-muted); text-align: center; }",
    ".plot-pair { display: grid; grid-template-columns: repeat(auto-fit, minmax(420px, 1fr)); gap: 1rem; margin: 1.35rem 0; padding: 0.85rem; background: var(--bg-subtle); border: 1px solid var(--border); border-radius: 0; }",
    ".plot-pair figure { margin: 0; }",
    ".lightbox { position: fixed; inset: 0; z-index: 9999; display: none; align-items: center; justify-content: center; padding: 2rem; background: rgba(15, 23, 42, 0.86); cursor: zoom-out; }",
    ".lightbox.open { display: flex; }",
    ".lightbox img { max-width: 95vw; max-height: 90vh; border-radius: 0; box-shadow: 0 20px 50px rgba(0,0,0,0.45); background: #fff; }",
    ".empty-note { color: var(--text-muted); font-style: italic; font-size: 0.9rem; }",
    ".references-list { margin: 0.75rem 0 0; padding-left: 1.35rem; }",
    ".references-list li { margin: 0.55rem 0; font-size: 0.93rem; line-height: 1.55; }",
    ".references-list a { color: var(--accent); text-decoration: none; word-break: break-word; }",
    ".references-list a:hover { text-decoration: underline; }",
    ".error { color: #b91c1c; background: #fef2f2; border: 1px solid #fecaca; padding: 0.6rem 0.85rem; border-radius: 0; }",
    "@media (max-width: 768px) {",
    "  .main-content { padding: 1.5rem 1rem 3rem; }",
    "  .plot-pair { grid-template-columns: 1fr; }",
    "}",
    "@media print {",
    "  .lightbox, .tab-nav, #toggle-details-btn { display: none !important; }",
    "  .main-content { padding: 0; max-width: none; }",
    "  .tab-panel { display: block !important; }",
    "  section.stage { break-inside: avoid-page; }",
    "  figure, .callout, .decision-box { break-inside: avoid; }",
    "}"
  ), collapse = "\n")
}

build_report_js <- function() {
  paste(c(
    "(function () {",
    "  // 1. Quarto-style tabsets for wide CV-by-horizon tables",
    "  document.querySelectorAll('.panel-tabset').forEach(function (tabset) {",
    "    var buttons = tabset.querySelectorAll('.tab-btn');",
    "    var panels = tabset.querySelectorAll('.tab-panel');",
    "    buttons.forEach(function (btn) {",
    "      btn.addEventListener('click', function () {",
    "        var targetId = btn.getAttribute('data-tab-target');",
    "        buttons.forEach(function (b) {",
    "          var isTarget = b === btn;",
    "          b.classList.toggle('active', isTarget);",
    "          b.setAttribute('aria-selected', isTarget ? 'true' : 'false');",
    "        });",
    "        panels.forEach(function (p) {",
    "          p.classList.toggle('active', p.id === targetId);",
    "        });",
    "      });",
    "    });",
    "  });",
    "",
    "  // 2. Expand / collapse all text diagnostic panels (expanded by default)",
    "  var toggleBtn = document.getElementById('toggle-details-btn');",
    "  if (toggleBtn) {",
    "    var expanded = true;",
    "    toggleBtn.addEventListener('click', function () {",
    "      expanded = !expanded;",
    "      document.querySelectorAll('details.text-artifact').forEach(function (d) {",
    "        d.open = expanded;",
    "      });",
    "      toggleBtn.textContent = expanded ? 'Collapse all text outputs' : 'Expand all text outputs';",
    "    });",
    "  }",
    "",
    "  // 3. Click-to-zoom lightbox for figures",
    "  var lightbox = document.getElementById('chart-lightbox');",
    "  var lightboxImg = document.getElementById('chart-lightbox-img');",
    "  if (lightbox && lightboxImg) {",
    "    document.querySelectorAll('figure img').forEach(function (img) {",
    "      img.addEventListener('click', function () {",
    "        lightboxImg.src = img.src;",
    "        lightboxImg.alt = img.alt;",
    "        lightbox.classList.add('open');",
    "      });",
    "    });",
    "    lightbox.addEventListener('click', function () {",
    "      lightbox.classList.remove('open');",
    "    });",
    "    document.addEventListener('keydown', function (ev) {",
    "      if (ev.key === 'Escape') lightbox.classList.remove('open');",
    "    });",
    "  }",
    "",
    "  // 4. Render LaTeX formulas via KaTeX when loaded",
    "  var renderMath = function () {",
    "    if (typeof window.renderMathInElement === 'function') {",
    "      window.renderMathInElement(document.body, {",
    "        delimiters: [",
    "          { left: '$$', right: '$$', display: true },",
    "          { left: '$', right: '$', display: false }",
    "        ],",
    "        throwOnError: false",
    "      });",
    "    }",
    "  };",
    "  if (document.readyState === 'loading') {",
    "    document.addEventListener('DOMContentLoaded', renderMath);",
    "  } else {",
    "    renderMath();",
    "  }",
    "})();"
  ), collapse = "\n")
}
