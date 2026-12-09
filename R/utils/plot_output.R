# Helpers shared by the analysis scripts to persist their figures.
save_series_plot <- function(plot, name, width = 10, height = 6, dpi = 150) {
  if (!exists("series_output_path", mode = "function", inherits = TRUE)) {
    stop("Defina series_output_path antes de salvar graficos.")
  }
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("O pacote ggplot2 e necessario para salvar graficos.")
  }

  path <- series_output_path(paste0("grafico_", name, ".png"))
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(path, plot = plot, width = width, height = height, dpi = dpi)
  invisible(path)
}

save_last_series_plot <- function(name, width = 10, height = 6, dpi = 150) {
  save_series_plot(ggplot2::last_plot(), name, width, height, dpi)
}

save_last_base_plot <- function(name, width = 1400, height = 900, res = 150) {
  if (!exists("series_output_path", mode = "function", inherits = TRUE)) {
    stop("Defina series_output_path antes de salvar graficos.")
  }
  path <- series_output_path(paste0("grafico_", name, ".png"))
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  recorded <- grDevices::recordPlot()
  grDevices::png(path, width = width, height = height, res = res)
  on.exit(grDevices::dev.off(), add = TRUE)
  grDevices::replayPlot(recorded)
  invisible(path)
}
