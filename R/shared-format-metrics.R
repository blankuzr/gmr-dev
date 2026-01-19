# Shared helpers - Format Model Metrics ----------------------------------------------------------------
#' @keywords internal
#' @noRd
empty_model_fit_metrics <- function() {
  c('', '')
}

#' @keywords internal
#' @noRd
format_model_dispersion_ratio <- function(x) {
  x <- as.numeric(x)
  value_rounded <- prettyunits::pretty_round(
    x,
    digits = 2
  )
  # Custom coloring scale for dispersion
  #  ratios (closer to 1 is better)
  if (x >= 0.8 && x <= 1.2) {
    value_display <- cli::col_green(value_rounded)
  }
  if ((x >= 0.6 && x < 0.8) || (x > 1.2 && x <= 2)) {
    value_display <- cli::col_yellow(value_rounded)
  }
  if (x < 0.6 || x > 2) {
    value_display <- cli::col_red(value_rounded)
  }
  value_display
}

#' @keywords internal
#' @noRd
format_model_adjr2 <- function(x) {
  x <- as.numeric(x)
  value_rounded <- prettyunits::pretty_round(
    x,
    digits = 2
  )
  # Custom coloring scale for Adj.R2's on scale of 0-1
  if (x >= 0.75) {
    value_display <- cli::col_green(value_rounded)
  }
  if (x < 0.75 && x >= 0.50) {
    value_display <- cli::col_yellow(value_rounded)
  }
  if (x < 0.5) {
    value_display <- cli::col_red(value_rounded)
  }
  value_display
}

#' @keywords internal
#' @noRd
format_model_auc <- function(x) {
  x <- as.numeric(x)
  value_rounded <- prettyunits::pretty_round(
    x,
    digits = 2
  )
  # Custom coloring scale for AUC on scale of 0-1
  if (x >= 0.8) {
    value_display <- cli::col_green(value_rounded)
  }
  if (x < 0.8 && x >= 0.6) {
    value_display <- cli::col_yellow(value_rounded)
  }
  if (x < 0.6) {
    value_display <- cli::col_red(value_rounded)
  }
  value_display
}

#' @keywords internal
#' @noRd
format_model_brier <- function(x) {
  x <- as.numeric(x)
  value_rounded <- prettyunits::pretty_round(
    x,
    digits = 2
  )
  # Custom coloring scale for Brier score (lower is better)
  if (x <= 0.1) {
    value_display <- cli::col_green(value_rounded)
  }
  if (x > 0.1 && x <= 0.25) {
    value_display <- cli::col_yellow(value_rounded)
  }
  if (x > 0.25) {
    value_display <- cli::col_red(value_rounded)
  }
  value_display
}

#' @keywords internal
#' @noRd
format_model_residual_deviance_ratio <- function(x) {
  format_model_dispersion_ratio(x)
}

#' @keywords internal
#' @noRd
format_model_overdispersion <- function(x) {
  format_model_dispersion_ratio(x)
}

