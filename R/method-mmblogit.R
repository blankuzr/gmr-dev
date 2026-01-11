#' @export
#' @describeIn gmr Method for `mmblogit` models. Supports `exponentiate` in `...`
#'   to return exponentiated estimates and confidence intervals.
gmr.mmblogit <- function(model, ...) {
  gmr_core(model, ...)
}

#' @export
#' @describeIn gmr Method for `mblogit` models. Supports `exponentiate` in `...`
#'   to return exponentiated estimates and confidence intervals.
gmr.mblogit <- function(model, ...) {
  gmr_core(model, ...)
}

#' @keywords internal
#' @noRd
gmr_formula.mmblogit <- function(model) {
  model$formula
}

#' @keywords internal
#' @noRd
gmr_formula.mblogit <- function(model) {
  gmr_formula.mmblogit(model)
}

#' @keywords internal
#' @noRd
gmr_response_type.mmblogit <- function(model) {
  "Classification"
}

#' @keywords internal
#' @noRd
gmr_response_event.mmblogit <- function(model) {
  response_name <- all.vars(gmr_formula(model))[1]
  response <- model$model[[response_name]]
  classification_event(response)
}

#' @keywords internal
#' @noRd
gmr_response_type.mblogit <- function(model) {
  gmr_response_type.mmblogit(model)
}

#' @keywords internal
#' @noRd
gmr_response_event.mblogit <- function(model) {
  gmr_response_event.mmblogit(model)
}

#' @keywords internal
#' @noRd
gmr_factor_levels.mmblogit <- function(model) {
  factor_levels <- model$xlevels
  if (length(factor_levels) == 0) {
    return(empty_factor_levels())
  }

  purrr::imap_dfr(
    factor_levels,
    ~ tibble::tibble(
      term = .y,
      term.level = .x,
      x = paste0(.y, .x)
    )
  )
}

#' @keywords internal
#' @noRd
gmr_factor_levels.mblogit <- function(model) {
  gmr_factor_levels.mmblogit(model)
}

#' @keywords internal
#' @noRd
gmr_estimates.mmblogit <- function(model, exponentiate = FALSE) {
  estimates <-
    stats::coef(model) |>
    tibble::as_tibble(rownames = "x") |>
    dplyr::rename('estimate' = 'value')

  standard_errors <- sqrt(Matrix::diag(stats::vcov(model)))

  suppressWarnings(
    {
      conf_table <-
        stats::confint(model, level = 0.95) |>
        tibble::as_tibble(rownames = "x") |>
        stats::setNames(c("x", "conf.low", "conf.high"))
    }
  )

  estimates <-
    estimates |>
    dplyr::left_join(conf_table, by = "x")

  # Argument `exponentiate` available only for classification
  # model methods
  if (exponentiate) {
    estimates <-
      estimates |>
      dplyr::mutate(dplyr::across(
        tidyselect::all_of(c('estimate', 'conf.low', 'conf.high')),
        ~ exp(.)
      ))
    return(estimates)
  }
  estimates
}

#' @keywords internal
#' @noRd
gmr_pvalues.mmblogit <- function(model) {
  coef_table <- summary(model)[["coefficients"]]
  pvalue_column(coef_table)
}

#' @keywords internal
#' @noRd
gmr_estimates.mblogit <- function(model, ...) {
  gmr_estimates.mmblogit(model, ...)
}

#' @keywords internal
#' @noRd
gmr_pvalues.mblogit <- function(model) {
  gmr_pvalues.mmblogit(model)
}
