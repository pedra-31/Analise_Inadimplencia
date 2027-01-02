# ============================================================
# 1. PLOT PERSISTENCE HELPERS
# ============================================================

# ------------------------------------------------------------
# 1.1. Save ggplot2 figures
# ------------------------------------------------------------

save_series_plot <- function(plot_obj, plot_name, width = 10, height = 6, dpi = 150) {
  if (!exists("series_output_path", mode = "function", inherits = TRUE)) {
    stop("Define series_output_path() before saving plots.")
  }
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package ggplot2 is required to save plots.")
  }

  output_path <- series_output_path(paste0("grafico_", plot_name, ".png"))
  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(output_path, plot = plot_obj, width = width, height = height, dpi = dpi)
  invisible(output_path)
}

save_last_series_plot <- function(plot_name, width = 10, height = 6, dpi = 150) {
  save_series_plot(ggplot2::last_plot(), plot_name, width, height, dpi)
}

# ------------------------------------------------------------
# 1.2. Save base R graphics figures
# ------------------------------------------------------------

# Capture the active base R graphics display list (e.g., from acf(), qqnorm(), or
# forecast::checkresiduals()) and replay it into a PNG file device.
save_last_base_plot <- function(plot_name, width = 1400, height = 900, res = 150) {
  if (!exists("series_output_path", mode = "function", inherits = TRUE)) {
    stop("Define series_output_path() before saving plots.")
  }

  output_path <- series_output_path(paste0("grafico_", plot_name, ".png"))
  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
  recorded_plot <- grDevices::recordPlot()
  grDevices::png(output_path, width = width, height = height, res = res)
  on.exit(grDevices::dev.off(), add = TRUE)
  grDevices::replayPlot(recorded_plot)
  invisible(output_path)
}
