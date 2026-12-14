# Resolve the SARIMA seasonal period configured by a workflow.
resolve_seasonal_frequency <- function(x, configured_frequency) {
  valid_scalar <- function(value) {
    is.numeric(value) && length(value) == 1L && !is.na(value) &&
      is.finite(value) && value == as.integer(value)
  }

  if (!valid_scalar(configured_frequency) || configured_frequency == 0 ||
      configured_frequency < -1) {
    stop("seasonal_frequency deve ser -1 (automatico) ou um inteiro maior que zero.")
  }
  if (!is.numeric(x) || length(x) < 4L || anyNA(x) || any(!is.finite(x))) {
    stop("A serie deve conter ao menos quatro valores numericos finitos para estimar seasonal_frequency.")
  }

  automatic <- configured_frequency == -1
  period <- if (automatic) forecast::findfrequency(x) else configured_frequency
  if (!valid_scalar(period) || period < 2 || period > floor(length(x) / 2)) {
    stop(
      "seasonal_frequency estimado/configurado invalido: ",
      if (length(period) == 1L && !is.na(period)) as.character(period) else "NA",
      ". O periodo precisa ser inteiro >= 2 e permitir ao menos dois ciclos completos na serie."
    )
  }

  if (automatic) {
    message("seasonal_frequency estimado por forecast::findfrequency: ", period)
  } else {
    message("seasonal_frequency configurado no workflow: ", period)
  }
  as.integer(period)
}
