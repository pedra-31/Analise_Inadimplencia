# ============================================================
# 1. QUARTO-INSPIRED HTML REPORT GENERATION (STAGES 01 TO 10)
# ============================================================

# ------------------------------------------------------------
# 1.1. Assemble stage artifacts, wide tables, formulas, and plots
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

  helpers_path <- file.path("R", "utils", "html_report_helpers.R")
  if (!file.exists(helpers_path)) {
    stop("Report helpers not found: ", helpers_path)
  }
  source(helpers_path, local = TRUE)

  stage_meta_list <- get_report_stage_metadata()

  artifact_dirs <- file.path(output_dir, c("tables", "summaries", "plots"))
  all_paths <- unlist(lapply(artifact_dirs, function(d) {
    if (!dir.exists(d)) return(character())
    list.files(d, full.names = TRUE)
  }), use.names = FALSE)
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

  # Read Stage 01 configuration CSV (if available) for the executive header badges.
  config_idx <- which(relative_names == "resultado_etapa_01_series_configuration.csv")
  config_df <- if (length(config_idx)) {
    tryCatch(read.csv(matching_paths[config_idx[1L]], stringsAsFactors = FALSE), error = function(err) NULL)
  } else {
    NULL
  }

  render_table_artifact <- function(path, stage_num) {
    table_data <- tryCatch(read.csv(path, stringsAsFactors = FALSE), error = function(err) NULL)
    if (is.null(table_data)) {
      return(paste0(
        "<p class=\"error\">Could not read ",
        escape_html(basename(path)), ".</p>"
      ))
    }

    relative_name <- relative_names[match(path, matching_paths)]
    title <- humanize_artifact_title(relative_name)

    # 1. Stage 01 single-row configuration -> simple topic bullet list.
    if (relative_name == "resultado_etapa_01_series_configuration.csv" && nrow(table_data) == 1L) {
      return(render_config_summary(table_data))
    }

    # 2. Residual normality tests -> explicit H0 reject / do-not-reject decision at 95% confidence.
    if (grepl("normality\\.csv$", relative_name, ignore.case = TRUE) &&
        all(c("test", "p_value") %in% names(table_data))) {
      return(render_normality_test_artifact(table_data, title, alpha = 0.05))
    }

    # 3. Long-format holdout-size analysis -> wide comparison matrix (rows = model, cols = holdout sizes).
    if (grepl("_(holdout_size_analysis|analise_por_tamanho_teste)\\.csv$", relative_name) &&
        all(c("model", "holdout_size", "rmse") %in% names(table_data))) {
      wide_df <- pivot_holdout_size_wide(table_data)
      return(paste0(
        "<div class=\"artifact\">",
        "<h3>", escape_html(title), "</h3>",
        "<p class=\"table-note\">Pivoted from long format to wide format (RMSE per internal holdout window). Sorted by ascending mean RMSE.</p>",
        render_html_table(wide_df, highlight_best = TRUE),
        "</div>"
      ))
    }

    # 3. Long-format CV by horizon -> tabbed wide matrices per metric (RMSE, MAE, Error SD, Error Variance).
    if (grepl("_cv_(by_horizon|por_horizonte)\\.csv$", relative_name) &&
        all(c("model", "horizon") %in% names(table_data))) {
      tabset_id <- sprintf("stage-%02d-%s", stage_num, gsub("[^a-zA-Z0-9]+", "-", sub("\\.csv$", "", relative_name)))
      return(render_cv_by_horizon_tabset(table_data, title, tabset_id))
    }

    # 4. Standard tabular artifact.
    paste0(
      "<div class=\"artifact\"><h3>", escape_html(title), "</h3>",
      render_html_table(table_data, highlight_best = TRUE),
      "</div>"
    )
  }

  render_text_artifact <- function(path) {
    text_lines <- tryCatch(
      readLines(path, warn = FALSE, encoding = "UTF-8"),
      error = function(err) character()
    )
    relative_name <- relative_names[match(path, matching_paths)]
    title <- humanize_artifact_title(relative_name)
    paste0(
      "<details class=\"text-artifact\" open><summary>", escape_html(title),
      "</summary><pre>", escape_html(paste(text_lines, collapse = "\n")),
      "</pre></details>"
    )
  }

  render_single_figure <- function(path) {
    relative_name <- relative_names[match(path, matching_paths)]
    caption <- humanize_artifact_title(relative_name)
    # HTML reports live in reports/ and reference charts in ../plots/.
    img_src <- paste0("../plots/", basename(path))
    paste0(
      "<figure><img src=\"", escape_html(img_src),
      "\" alt=\"", escape_html(caption), "\" loading=\"lazy\"><figcaption>",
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
        is_orig <- grepl("_original\\.png$", group_paths, ignore.case = TRUE)
        ordered_paths <- c(group_paths[is_orig], group_paths[!is_orig])
        figures_html <- paste(vapply(ordered_paths, render_single_figure, character(1)), collapse = "\n")
        paste0("<div class=\"plot-pair\">\n", figures_html, "\n</div>")
      } else {
        render_single_figure(group_paths[1L])
      }
    }, character(1))
  }

  render_stage_callouts <- function(meta) {
    desc_html <- paste0(
      "<div class=\"callout\">",
      "<div class=\"callout-title\">Stage Overview</div>",
      "<p>", escape_html(meta$description), "</p>",
      "</div>"
    )

    formula_html <- ""
    if (length(meta$formulas)) {
      formula_items <- vapply(names(meta$formulas), function(label) {
        paste0(
          "<div class=\"formula-item\">",
          "<div class=\"formula-label\">", escape_html(label), "</div>",
          "<div class=\"formula-math\">", meta$formulas[[label]], "</div>",
          "</div>"
        )
      }, character(1))
      formula_html <- paste0(
        "<div class=\"callout callout-formula\">",
        "<div class=\"callout-title\">Mathematical Formulation</div>",
        "<div class=\"formula-grid\">", paste(formula_items, collapse = ""), "</div>",
        "</div>"
      )
    }

    c(desc_html, formula_html)
  }

  toc_items <- c(
    vapply(stage_meta_list, function(meta) {
      stage_id <- sprintf("stage-%02d", meta$stage)
      sprintf(
        "<li><a class=\"toc-link\" href=\"#%s\">%02d. %s</a></li>",
        stage_id, meta$stage, escape_html(meta$title)
      )
    }, character(1)),
    "<li><a class=\"toc-link\" href=\"#references\">References</a></li>"
  )

  sections <- lapply(stage_meta_list, function(meta) {
    stage_num <- meta$stage
    in_stage <- !is.na(artifact_stages) & artifact_stages == stage_num

    csv_indices <- which(in_stage & grepl("\\.csv$", relative_names, ignore.case = TRUE))
    csv_order <- order(matching_paths[csv_indices])
    csv_paths <- matching_paths[csv_indices[csv_order]]
    csv_rels <- relative_names[csv_indices[csv_order]]
    csv_paths <- deduplicate_stage_csvs(csv_paths, csv_rels)

    text_paths <- sort(matching_paths[in_stage & grepl("\\.txt$", relative_names, ignore.case = TRUE)])
    chart_paths <- sort(matching_paths[in_stage & grepl("^grafico_[0-9]{2}_.*\\.png$", relative_names, ignore.case = TRUE)])

    artifact_items <- c(
      vapply(csv_paths, render_table_artifact, character(1), stage_num = stage_num),
      vapply(text_paths, render_text_artifact, character(1)),
      render_stage_charts(chart_paths)
    )
    if (!length(artifact_items)) {
      artifact_items <- "<p class=\"empty-note\">No saved artifacts for this stage.</p>"
    }

    paste0(
      "<section class=\"stage\" id=\"stage-", sprintf("%02d", stage_num), "\">",
      "<div class=\"stage-header\">",
      "<h2>Stage ", sprintf("%02d", stage_num), " - ", escape_html(meta$title), "</h2>",
      "</div>",
      paste(render_stage_callouts(meta), collapse = "\n"),
      "\n",
      paste(artifact_items, collapse = "\n"),
      "</section>"
    )
  })

  reports_dir <- file.path(output_dir, "reports")
  dir.create(reports_dir, recursive = TRUE, showWarnings = FALSE)
  report_path <- file.path(reports_dir, paste0(series_file_prefix, "_relatorio.html"))
  html_lines <- c(
    "<!doctype html>",
    "<html lang=\"en\">",
    "<head>",
    "<meta charset=\"utf-8\">",
    "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
    paste0("<title>Time-Series Report &mdash; ", escape_html(series_name), "</title>"),
    "<link rel=\"stylesheet\" href=\"https://cdn.jsdelivr.net/npm/katex@0.16.11/dist/katex.min.css\" crossorigin=\"anonymous\">",
    "<script defer src=\"https://cdn.jsdelivr.net/npm/katex@0.16.11/dist/katex.min.js\" crossorigin=\"anonymous\"></script>",
    "<script defer src=\"https://cdn.jsdelivr.net/npm/katex@0.16.11/dist/contrib/auto-render.min.js\" crossorigin=\"anonymous\"></script>",
    "<style>",
    build_quarto_style_css(),
    "</style>",
    "</head>",
    "<body>",
    "<main class=\"main-content\">",
    "<header class=\"report-header\">",
    "<p class=\"report-kicker\">Automated Time-Series Analysis Pipeline</p>",
    paste0("<h1>", escape_html(series_name), "</h1>"),
    render_executive_badges(config_df, series_file_prefix),
    "</header>",
    "<nav class=\"toc-top\" aria-label=\"Table of contents\">",
    "<div class=\"toc-top-header\">",
    "<span class=\"toc-brand\">Table of Contents</span>",
    "<button type=\"button\" id=\"toggle-details-btn\" class=\"btn-subtle\">Collapse all text outputs</button>",
    "</div>",
    "<ul class=\"toc-list\">",
    paste(toc_items, collapse = "\n"),
    "</ul>",
    "</nav>",
    unlist(sections, use.names = FALSE),
    render_references_section(),
    "</main>",
    "<div id=\"chart-lightbox\" class=\"lightbox\" role=\"dialog\" aria-label=\"Enlarged figure\"><img id=\"chart-lightbox-img\" src=\"\" alt=\"\"></div>",
    "<script>",
    build_report_js(),
    "</script>",
    "</body>",
    "</html>"
  )

  writeLines(html_lines, report_path, useBytes = TRUE)
  message("Report generated: ", report_path)
  invisible(report_path)
}
