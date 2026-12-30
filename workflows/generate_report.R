# ============================================================
# 1. HTML REPORT GENERATION FOR STAGES 01 TO 10
# ============================================================

# ------------------------------------------------------------
# 1.1. Assemble stage artifacts and paired original/Box-Cox plots
# ------------------------------------------------------------

generate_series_report <- function(series_file_prefix,
                                   series_name,
                                   output_dir = "data/processed") {
  if (missing(series_file_prefix) || !nzchar(series_file_prefix)) {
    stop("Provide a valid series_file_prefix.")
  }
  if (missing(series_name) || !nzchar(series_name)) {
    stop("Provide a valid series_name.")
  }
  if (!dir.exists(output_dir)) {
    stop("Results directory not found: ", output_dir)
  }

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

  stage_titles <- c(
    "Series setup, split, and transformation configuration",
    "Full-series visualization, seasonality, and descriptive statistics",
    "Training autocorrelation, differencing, and stationarity diagnostics",
    "Linear trend regression and residual diagnostics",
    "Initial ETS modeling and holdout evaluation",
    "ETS rolling-origin cross-validation and full-series future forecast",
    "Initial ARIMA search and shortlist selection",
    "ARIMA rolling-origin cross-validation and full-series future forecast",
    "Initial SARIMA search and shortlist selection",
    "SARIMA rolling-origin cross-validation and full-series future forecast"
  )

  all_paths <- list.files(output_dir, full.names = TRUE)
  matching_paths <- all_paths[startsWith(
    basename(all_paths),
    paste0(series_file_prefix, "_")
  )]
  relative_names <- substring(
    basename(matching_paths),
    nchar(series_file_prefix) + 2L
  )

  resolve_output_stage <- function(file_name) {
    if (grepl("^resultado_etapa_[0-9]{2}_", file_name)) {
      return(as.integer(substr(file_name, 17L, 18L)))
    }
    if (grepl("^grafico_[0-9]{2}_", file_name)) {
      return(as.integer(substr(file_name, 9L, 10L)))
    }
    if (grepl("^(ets_cv_summary|resumo_ets)\\.csv$", file_name)) return(6L)
    if (grepl("^arima_(holdout_size_analysis|analise_por_tamanho_teste|shortlist)\\.csv$", file_name)) return(7L)
    if (grepl("^arima_(cv_|final_test|teste_final)", file_name)) return(8L)
    if (grepl("^sarima_(holdout_size_analysis|analise_por_tamanho_teste|shortlist)\\.csv$", file_name)) return(9L)
    if (grepl("^sarima_(cv_|final_test|teste_final)", file_name)) return(10L)
    NA_integer_
  }

  artifact_stages <- vapply(relative_names, resolve_output_stage, integer(1))

  render_table <- function(path) {
    table_data <- tryCatch(read.csv(path, stringsAsFactors = FALSE), error = function(err) NULL)
    if (is.null(table_data)) {
      return(paste0(
        "<p class=\"error\">Could not read ",
        escape_html(basename(path)), ".</p>"
      ))
    }
    headers <- paste0("<th>", escape_html(names(table_data)), "</th>", collapse = "")
    rows <- if (nrow(table_data) > 0L) {
      vapply(seq_len(nrow(table_data)), function(row_idx) {
        row_values <- as.character(unlist(table_data[row_idx, , drop = FALSE], use.names = FALSE))
        paste0(
          "<tr><td>",
          paste(escape_html(row_values), collapse = "</td><td>"),
          "</td></tr>"
        )
      }, character(1))
    } else {
      "<tr><td colspan=\"100\">No rows to display.</td></tr>"
    }

    relative_name <- relative_names[match(path, matching_paths)]
    title <- sub("\\.(csv|txt)$", "", relative_name)
    title <- sub("^resultado_etapa_[0-9]{2}_", "", title)
    title <- gsub("_", " ", title, fixed = TRUE)
    paste0(
      "<div class=\"artifact\"><h3>", escape_html(title),
      "</h3><div class=\"table-wrap\"><table><thead><tr>", headers,
      "</tr></thead><tbody>", paste(rows, collapse = ""),
      "</tbody></table></div></div>"
    )
  }

  render_text <- function(path) {
    text_lines <- tryCatch(
      readLines(path, warn = FALSE, encoding = "UTF-8"),
      error = function(err) character()
    )
    relative_name <- relative_names[match(path, matching_paths)]
    title <- sub("^resultado_etapa_[0-9]{2}_", "", sub("\\.txt$", "", relative_name))
    title <- gsub("_", " ", title, fixed = TRUE)
    paste0(
      "<div class=\"artifact\"><h3>", escape_html(title),
      "</h3><pre>", escape_html(paste(text_lines, collapse = "\n")), "</pre></div>"
    )
  }

  render_single_figure <- function(path) {
    relative_name <- relative_names[match(path, matching_paths)]
    caption <- sub("\\.png$", "", sub("^grafico_[0-9]{2}_", "", relative_name))
    caption <- gsub("_", " ", caption, fixed = TRUE)
    paste0(
      "<figure><img src=\"", escape_html(basename(path)),
      "\" alt=\"", escape_html(caption), "\"><figcaption>",
      escape_html(caption), "</figcaption></figure>"
    )
  }

  # Group *_original.png and *_boxcox.png plots sharing the same stem into a
  # dedicated paired container slot so original and transformed views sit together.
  render_stage_charts <- function(chart_paths) {
    if (!length(chart_paths)) {
      return(character())
    }
    chart_rel <- relative_names[match(chart_paths, matching_paths)]
    chart_stems <- sub("_(original|boxcox)\\.png$", ".png", chart_rel, ignore.case = TRUE)
    unique_stems <- unique(chart_stems)

    vapply(unique_stems, function(stem) {
      group_paths <- chart_paths[chart_stems == stem]
      if (length(group_paths) > 1L) {
        # Order original scale first, followed by Box-Cox scale.
        is_orig <- grepl("_original\\.png$", group_paths, ignore.case = TRUE)
        ordered_paths <- c(group_paths[is_orig], group_paths[!is_orig])
        figures_html <- paste(vapply(ordered_paths, render_single_figure, character(1)), collapse = "\n")
        paste0("<div class=\"plot-pair\">\n", figures_html, "\n</div>")
      } else {
        render_single_figure(group_paths[1L])
      }
    }, character(1))
  }

  sections <- lapply(seq_along(stage_titles), function(stage_num) {
    in_stage <- !is.na(artifact_stages) & artifact_stages == stage_num
    csv_paths <- sort(matching_paths[in_stage & grepl("\\.csv$", relative_names, ignore.case = TRUE)])
    text_paths <- sort(matching_paths[in_stage & grepl("\\.txt$", relative_names, ignore.case = TRUE)])
    chart_paths <- sort(matching_paths[in_stage & grepl("^grafico_[0-9]{2}_.*\\.png$", relative_names, ignore.case = TRUE)])

    section_items <- c(
      vapply(csv_paths, render_table, character(1)),
      vapply(text_paths, render_text, character(1)),
      render_stage_charts(chart_paths)
    )
    if (!length(section_items)) {
      section_items <- "<p>No saved artifacts for this stage.</p>"
    }

    paste0(
      "<section id=\"stage-", sprintf("%02d", stage_num), "\"><h2>",
      sprintf("%02d", stage_num), ". ", stage_titles[stage_num], "</h2>",
      paste(section_items, collapse = "\n"), "</section>"
    )
  })

  report_path <- file.path(output_dir, paste0(series_file_prefix, "_relatorio.html"))
  html_lines <- c(
    "<!doctype html>",
    "<html lang=\"en\"><head><meta charset=\"utf-8\">",
    paste0("<title>Report - ", escape_html(series_name), "</title>"),
    "<style>body{font:16px Arial,sans-serif;max-width:1200px;margin:2rem auto;padding:0 1rem;color:#222}h1,h2{color:#17365d}section{margin:2.5rem 0;padding-top:.5rem;border-top:2px solid #dce4ed}.artifact{margin:1.5rem 0}.table-wrap{overflow-x:auto}table{border-collapse:collapse;width:100%;font-size:14px}th,td{border:1px solid #ccc;padding:.45rem;text-align:left;vertical-align:top}th{background:#edf2f7}figure{margin:1.5rem 0}img{max-width:100%;height:auto}figcaption{color:#555;margin-top:.4rem}.plot-pair{display:grid;grid-template-columns:repeat(auto-fit,minmax(440px,1fr));gap:1.25rem;align-items:start;margin:1.5rem 0;padding:1rem;background:#fafbfc;border:1px dashed #cbd5e1;border-radius:6px}.plot-pair figure{margin:0}pre{white-space:pre-wrap;background:#f5f7fa;border:1px solid #dce4ed;padding:1rem;overflow-x:auto}.error{color:#a00}</style>",
    "</head><body>",
    paste0("<h1>Time-Series Report: ", escape_html(series_name), "</h1>"),
    paste0("<p>Artifact prefix: <code>", escape_html(series_file_prefix), "</code></p>"),
    unlist(sections, use.names = FALSE),
    "</body></html>"
  )

  writeLines(html_lines, report_path, useBytes = TRUE)
  message("Report generated: ", report_path)
  invisible(report_path)
}
