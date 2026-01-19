#' @export
#' @describeIn gmr Method for `lmerModLmerTest` models.
gmr.lmerModLmerTest <- function(model, ...) {
  gmr_core(model,...)
}

#' @keywords internal
#' @noRd
gmr_formula.lmerModLmerTest <- function(model) {
  model@call$formula
}

#' @keywords internal
#' @noRd
gmr_response_type.lmerModLmerTest <- function(model) {
  "Numeric"
}

#' @keywords internal
#' @noRd
gmr_response_event.lmerModLmerTest <- function(model) {
  ""
}

#' @keywords internal
#' @noRd
gmr_factor_levels.lmerModLmerTest <- function(model) {
  factors <- purrr::keep(model@frame, is.factor)
  if (!length(factors)) {
    return(empty_factor_levels())
  }

  purrr::imap_dfr(
    factors,
    ~ tibble::tibble(
      term = .y,
      term.level = levels(.x),
      x = paste0(.y, levels(.x))
    )
  )
}

#' @keywords internal
#' @noRd
gmr_estimates.lmerModLmerTest <- function(model) {
  estimates <-
    lme4::fixef(model) |>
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

  estimates
}

#' @keywords internal
#' @noRd
gmr_pvalues.lmerModLmerTest <- function(model) {
  coef_table <- summary(model)[["coefficients"]]
  pvalue_column(coef_table)
}



#' @keywords internal
#' @noRd
gmr_model_fit_metrics.lmerModLmerTest <- function(model) {
  empty_model_fit_metrics()
}