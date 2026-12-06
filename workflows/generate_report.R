# Gera um relatorio HTML organizado pelas etapas 01 a 08 da analise.
generate_series_report <- function(series_file_prefix, series_name,
                                   output_dir = "data/processed") {
  if (missing(series_file_prefix) || !nzchar(series_file_prefix)) {
    stop("Informe um series_file_prefix valido.")
  }
  if (missing(series_name) || !nzchar(series_name)) {
    stop("Informe um series_name valido.")
  }
  if (!dir.exists(output_dir)) {
    stop("Pasta de resultados nao encontrada: ", output_dir)
  }

  escape_html <- function(x) {
    x <- as.character(x)
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    x <- gsub('"', "&quot;", x, fixed = TRUE)
    x <- gsub("'", "&#39;", x, fixed = TRUE)
    x[is.na(x)] <- ""
    x
  }

  stage_titles <- c(
    "Analise descritiva, diferenciacao e estacionariedade",
    "Regressao linear e diagnosticos dos residuos",
    "Modelos ETS e avaliacao inicial",
    "Validacao cruzada e previsao ETS",
    "Busca e selecao inicial de modelos ARIMA",
    "Validacao cruzada e previsao ARIMA",
    "Busca e selecao inicial de modelos SARIMA",
    "Validacao cruzada e previsao SARIMA"
  )

  all_paths <- list.files(output_dir, full.names = TRUE)
  matching_paths <- all_paths[startsWith(basename(all_paths),
                                         paste0(series_file_prefix, "_"))]
  relative_names <- substring(basename(matching_paths), nchar(series_file_prefix) + 2L)

  output_stage <- function(name) {
    if (grepl("^resultado_etapa_[0-9]{2}_", name)) {
      return(as.integer(substr(name, 17L, 18L)))
    }
    if (grepl("^grafico_[0-9]{2}_", name)) {
      return(as.integer(substr(name, 9L, 10L)))
    }
    if (grepl("^resumo_ets\\.csv$", name)) return(4L)
    if (grepl("^arima_(analise_por_tamanho_teste|shortlist)\\.csv$", name)) return(5L)
    if (grepl("^arima_(cv_|teste_final)", name)) return(6L)
    if (grepl("^sarima_(analise_por_tamanho_teste|shortlist)\\.csv$", name)) return(7L)
    if (grepl("^sarima_(cv_|teste_final)", name)) return(8L)
    NA_integer_
  }
  stages <- vapply(relative_names, output_stage, integer(1))

  render_table <- function(path) {
    data <- tryCatch(read.csv(path, stringsAsFactors = FALSE), error = function(e) NULL)
    if (is.null(data)) {
      return(paste0("<p class=\"error\">Nao foi possivel ler ",
                    escape_html(basename(path)), ".</p>"))
    }
    headers <- paste0("<th>", escape_html(names(data)), "</th>", collapse = "")
    rows <- if (nrow(data) > 0L) {
      vapply(seq_len(nrow(data)), function(i) {
        values <- as.character(unlist(data[i, , drop = FALSE], use.names = FALSE))
        paste0("<tr><td>", paste(escape_html(values), collapse = "</td><td>"),
               "</td></tr>")
      }, character(1))
    } else {
      "<tr><td colspan=\"100\">Sem linhas para exibir.</td></tr>"
    }
    title <- sub("\\.(csv|txt)$", "", relative_names[match(path, matching_paths)])
    title <- sub("^resultado_etapa_[0-9]{2}_", "", title)
    title <- gsub("_", " ", title, fixed = TRUE)
    paste0("<div class=\"artifact\"><h3>", escape_html(title),
           "</h3><div class=\"table-wrap\"><table><thead><tr>", headers,
           "</tr></thead><tbody>", paste(rows, collapse = ""),
           "</tbody></table></div></div>")
  }

  render_text <- function(path) {
    lines <- tryCatch(readLines(path, warn = FALSE, encoding = "UTF-8"),
                      error = function(e) character())
    relative <- relative_names[match(path, matching_paths)]
    title <- sub("^resultado_etapa_[0-9]{2}_", "", sub("\\.txt$", "", relative))
    title <- gsub("_", " ", title, fixed = TRUE)
    paste0("<div class=\"artifact\"><h3>", escape_html(title),
           "</h3><pre>", escape_html(paste(lines, collapse = "\n")), "</pre></div>")
  }

  sections <- lapply(seq_along(stage_titles), function(stage) {
    is_stage <- stages == stage
    csv_paths <- matching_paths[is_stage & grepl("\\.csv$", relative_names, ignore.case = TRUE)]
    text_paths <- matching_paths[is_stage & grepl("\\.txt$", relative_names, ignore.case = TRUE)]
    chart_paths <- matching_paths[is_stage & grepl("^grafico_[0-9]{2}_.*\\.png$", relative_names, ignore.case = TRUE)]
    csv_paths <- sort(csv_paths)
    text_paths <- sort(text_paths)
    chart_paths <- sort(chart_paths)

    content <- c(vapply(csv_paths, render_table, character(1)),
                 vapply(text_paths, render_text, character(1)),
                 vapply(chart_paths, function(path) {
                   relative <- relative_names[match(path, matching_paths)]
                   title <- sub("\\.png$", "", sub("^grafico_[0-9]{2}_", "", relative))
                   title <- gsub("_", " ", title, fixed = TRUE)
                   paste0("<figure><img src=\"", escape_html(basename(path)),
                          "\" alt=\"", escape_html(title), "\"><figcaption>",
                          escape_html(title), "</figcaption></figure>")
                 }, character(1)))
    if (!length(content)) content <- "<p>Sem resultados salvos para esta etapa.</p>"
    paste0("<section id=\"etapa-", sprintf("%02d", stage), "\"><h2>",
           sprintf("%02d", stage), ". ", stage_titles[stage], "</h2>",
           paste(content, collapse = "\n"), "</section>")
  })

  report_path <- file.path(output_dir,
                           paste0(series_file_prefix, "_relatorio.html"))
  html <- c(
    "<!doctype html>", "<html lang=\"pt-BR\"><head><meta charset=\"utf-8\">",
    paste0("<title>Relatorio - ", escape_html(series_name), "</title>"),
    "<style>body{font:16px Arial,sans-serif;max-width:1100px;margin:2rem auto;padding:0 1rem;color:#222}h1,h2{color:#17365d}section{margin:2.5rem 0;padding-top:.5rem;border-top:2px solid #dce4ed}.artifact{margin:1.5rem 0}.table-wrap{overflow-x:auto}table{border-collapse:collapse;width:100%;font-size:14px}th,td{border:1px solid #ccc;padding:.45rem;text-align:left;vertical-align:top}th{background:#edf2f7}figure{margin:2rem 0}img{max-width:100%;height:auto}figcaption{color:#555;margin-top:.4rem}pre{white-space:pre-wrap;background:#f5f7fa;border:1px solid #dce4ed;padding:1rem;overflow-x:auto}.error{color:#a00}</style>",
    "</head><body>",
    paste0("<h1>Relatorio da serie: ", escape_html(series_name), "</h1>"),
    paste0("<p>Prefixo dos arquivos: <code>", escape_html(series_file_prefix), "</code></p>"),
    unlist(sections, use.names = FALSE),
    "</body></html>"
  )
  writeLines(html, report_path, useBytes = TRUE)
  message("Relatorio gerado: ", report_path)
  invisible(report_path)
}
