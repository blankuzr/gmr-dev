#' @export
#' @describeIn gmr Method for `glm` models. Supports `exponentiate` in `...` to
#'   return exponentiated estimates and confidence intervals.
gmr.glm <- function(model, ...) {
  gmr_core(model, ...)
}

#' @keywords internal
#' @noRd
gmr_formula.glm <- function(model) {
  stats::formula(model)
}

#' @keywords internal
#' @noRd
gmr_response_type.glm <- function(model) {
  family_name <- stats::family(model)$family
  if (family_name %in% c("binomial", "quasibinomial")) {
    return("Classification")
  }
  if (family_name %in% "poisson") {
    return("Count")
  }

  "Numeric"
}

#' @keywords internal
#' @noRd
gmr_response_event.glm <- function(model) {
  response_name <- all.vars(gmr_formula(model))[1]
  response <- model$model[[response_name]]
  classification_event(response)
}

#' @keywords internal
#' @noRd
gmr_factor_levels.glm <- function(model) {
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
gmr_estimates.glm <- function(model, exponentiate = FALSE) {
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
gmr_pvalues.glm <- function(model) {
  coef_table <- summary(model)[["coefficients"]]
  pvalue_column(coef_table)
}

#' @keywords internal
#' @noRd
gmr_model_fit_metrics.glm <- function(model) {
  family_name <- stats::family(model)$family
  if (family_name %in% c("binomial", "quasibinomial")) {
    metrics <- "AUC|Brier score"

    p <- stats::predict(model, type = "response")

    auc <- calculate_auc_glm(model, p)
    brier <- calculate_brier_glm(model, p)

    auc_formatted <- format_model_auc(auc)
    brier_formatted <- format_model_brier(brier)

    return(c(metrics, paste(auc_formatted, brier_formatted, sep = "|")))
  }
  if (family_name %in% "poisson") {
    # Residual deviance ratio + Overdispersion
    metrics <- "Res. Dev.Ratio|OverDisp"

    residual_deviance_ratio <- calculate_residual_deviance_ratio_glm(model)
    overdispersion <- calculate_overdispersion_glm(model)

    residual_dr_formatted <- format_model_residual_deviance_ratio(
      residual_deviance_ratio
    )
    overdisp_formatted <- format_model_overdispersion(overdispersion)

    return(c(
      metrics,
      paste(residual_dr_formatted, overdisp_formatted, sep = "|")
    ))
  }

  empty_model_fit_metrics()
}
