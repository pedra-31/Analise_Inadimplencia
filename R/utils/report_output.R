# ============================================================
# 1. TABULAR AND TEXTUAL ARTIFACT HELPERS
# ============================================================

# ------------------------------------------------------------
# 1.1. Stage output path builder and writers
# ------------------------------------------------------------

report_stage_path <- function(stage_number, artifact_name, extension) {
  if (!exists("series_output_path", mode = "function", inherits = TRUE)) {
    stop("Define series_output_path() before saving analysis results.")
  }
  series_output_path(
    sprintf("resultado_etapa_%02d_%s.%s", stage_number, artifact_name, extension)
  )
}

save_stage_table <- function(table_data, stage_number, artifact_name) {
  output_path <- report_stage_path(stage_number, artifact_name, "csv")
  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
  write.csv(table_data, output_path, row.names = FALSE, na = "")
  invisible(output_path)
}

save_stage_text <- function(text_lines, stage_number, artifact_name) {
  output_path <- report_stage_path(stage_number, artifact_name, "txt")
  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
  writeLines(as.character(text_lines), output_path, useBytes = TRUE)
  invisible(output_path)
}

# ------------------------------------------------------------
# 1.2. Hypothesis test summary formatter
# ------------------------------------------------------------

format_test_component <- function(component) {
  if (is.null(component) || !length(component)) {
    return("")
  }
  formatted_values <- format(as.numeric(component), digits = 7, trim = TRUE, scientific = TRUE)
  component_labels <- names(component)
  if (is.null(component_labels) || any(!nzchar(component_labels))) {
    component_labels <- seq_along(formatted_values)
  }
  paste(paste0(component_labels, " = ", formatted_values), collapse = "; ")
}

test_result_row <- function(test_name, test_result = NULL, skip_reason = NULL) {
  if (is.null(test_result)) {
    return(data.frame(
      test = test_name,
      method = "",
      statistic = "",
      parameter = "",
      p_value = NA_real_,
      alternative = "",
      status = skip_reason,
      stringsAsFactors = FALSE
    ))
  }

  data.frame(
    test = test_name,
    method = if (is.null(test_result$method)) "" else test_result$method,
    statistic = format_test_component(test_result$statistic),
    parameter = format_test_component(test_result$parameter),
    p_value = if (is.null(test_result$p.value)) NA_real_ else as.numeric(test_result$p.value),
    alternative = if (is.null(test_result$alternative)) "" else test_result$alternative,
    status = "Executed",
    stringsAsFactors = FALSE
  )
}
