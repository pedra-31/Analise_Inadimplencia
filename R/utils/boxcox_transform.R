# Configure Box-Cox using only the primary training series.
configure_boxcox <- function(training_series, mode = "none") {
  modes <- c("none", "auto", "log")
  if (!is.character(mode) || length(mode) != 1L || is.na(mode) ||
      !mode %in% modes) {
    stop("boxcox_transformation deve ser 'none', 'auto' ou 'log'.")
  }

  if (mode == "none") {
    message("Box-Cox desativado.")
    return(list(mode = mode, lambda = NA_real_))
  }

  values <- as.numeric(training_series)
  if (!length(values) || anyNA(values) || any(!is.finite(values)) || any(values <= 0)) {
    stop("Box-Cox e log requerem valores de treino positivos e finitos.")
  }

  lambda <- if (mode == "log") {
    0
  } else {
    forecast::BoxCox.lambda(training_series)
  }
  if (length(lambda) != 1L || is.na(lambda) || !is.finite(lambda)) {
    stop("Nao foi possivel estimar um lambda Box-Cox finito com a serie de treino.")
  }
  message("Box-Cox: modo = ", mode, "; lambda = ", signif(lambda, 6))
  list(mode = mode, lambda = as.numeric(lambda))
}

boxcox_transform_series <- function(x, lambda) {
  if (is.na(lambda)) return(x)
  values <- as.numeric(x)
  if (!length(values) || anyNA(values) || any(!is.finite(values)) || any(values <= 0)) {
    stop("Box-Cox e log requerem valores positivos e finitos em toda a serie analisada.")
  }
  transformed <- forecast::BoxCox(values, lambda)
  if (is.ts(x)) {
    return(ts(transformed, start = start(x), frequency = frequency(x)))
  }
  transformed
}
