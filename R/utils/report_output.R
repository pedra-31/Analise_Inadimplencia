# Helpers to persist textual and tabular analysis results for the HTML report.
report_stage_path <- function(stage, name, extension) {
  if (!exists("series_output_path", mode = "function", inherits = TRUE)) {
    stop("Defina series_output_path antes de salvar resultados.")
  }
  series_output_path(sprintf("resultado_etapa_%02d_%s.%s", stage, name, extension))
}

save_stage_table <- function(data, stage, name) {
  path <- report_stage_path(stage, name, "csv")
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  write.csv(data, path, row.names = FALSE, na = "")
  invisible(path)
}

save_stage_text <- function(lines, stage, name) {
  path <- report_stage_path(stage, name, "txt")
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(as.character(lines), path, useBytes = TRUE)
  invisible(path)
}

format_test_component <- function(x) {
  if (is.null(x) || !length(x)) return("")
  values <- format(as.numeric(x), digits = 7, trim = TRUE, scientific = TRUE)
  labels <- names(x)
  if (is.null(labels) || any(!nzchar(labels))) labels <- seq_along(values)
  paste(paste0(labels, " = ", values), collapse = "; ")
}

test_result_row <- function(name, result = NULL, reason = NULL) {
  if (is.null(result)) {
    return(data.frame(
      teste = name, metodo = "", estatistica = "", parametro = "",
      p_valor = NA_real_, alternativa = "", resultado = reason,
      stringsAsFactors = FALSE
    ))
  }
  data.frame(
    teste = name,
    metodo = if (is.null(result$method)) "" else result$method,
    estatistica = format_test_component(result$statistic),
    parametro = format_test_component(result$parameter),
    p_valor = if (is.null(result$p.value)) NA_real_ else as.numeric(result$p.value),
    alternativa = if (is.null(result$alternative)) "" else result$alternative,
    resultado = "Executado",
    stringsAsFactors = FALSE
  )
}
