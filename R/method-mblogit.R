#' @export
#' @describeIn gmr Method for `mblogit` models. Supports `exponentiate` in `...`
#' to return exponentiated estimates and confidence intervals.
gmr.mblogit <- function(model, ...) {
  gmr_core(model, ...)
}

#' @keywords internal
#' @noRd
gmr_formula.mblogit <- function(model) {
  model$formula
}

#' @keywords internal
#' @noRd
gmr_response_type.mblogit <- function(model) {
  "Classification"
}

#' @keywords internal
#' @noRd
gmr_response_event.mblogit <- function(model) {
  response_name <- all.vars(gmr_formula(model))[1]
  response <- model$model[[response_name]]
  classification_event(response)
}

#' @keywords internal
#' @noRd
gmr_factor_levels.mblogit <- function(model) {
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
gmr_estimates.mblogit <- function(model, exponentiate = FALSE, ...) {
  estimates <-
    stats::coef(model) |>
    tibble::as_tibble(rownames = "x") |>
    dplyr::rename('estimate' = 'value')

  standard_errors <- sqrt(Matrix::diag(stats::vcov(model)))

  confint_args <- list(...)
  if (length(confint_args) > 0L && any(names(confint_args) == "")) {
    rlang::warn(
      paste0("gmr(", class(model)[[1]], "): ignoring unnamed confint args.")
    )
    confint_args <- confint_args[names(confint_args) != ""]
  }

  allowed <- c("level", "parm")
  unsupported <- setdiff(names(confint_args), allowed)
  if (length(unsupported) > 0L) {
    rlang::warn(
      paste0(
        "gmr(",
        class(model)[[1]],
        "): ignoring unsupported confint args: ",
        paste(unsupported, collapse = ", ")
      )
    )
    confint_args <- confint_args[setdiff(names(confint_args), unsupported)]
  }

  confint_call <- utils::modifyList(
    list(object = model, level = 0.95),
    confint_args
  )
  conf_level <- confint_call$level
  conf_method <- "Wald (z)"

  suppressWarnings(
    {
      conf_table <- do.call(stats::confint, confint_call)
    }
  )

  conf_table <-
    conf_table |>
    tibble::as_tibble(rownames = "x") |>
    stats::setNames(c("x", "conf.low", "conf.high"))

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
    attr(estimates, "gmr_confint") <- list(
      level = conf_level,
      method = conf_method,
      class = class(model)[[1]]
    )
    return(estimates)
  }
  attr(estimates, "gmr_confint") <- list(
    level = conf_level,
    method = conf_method,
    class = class(model)[[1]]
  )
  estimates
}

#' @keywords internal
#' @noRd
gmr_pvalues.mblogit <- function(model) {
  coef_table <- summary(model)[["coefficients"]]
  pvalue_column(coef_table)
}

#' @keywords internal
#' @noRd
gmr_model_fit_metrics.mblogit <- function(model) {
  empty_model_fit_metrics()
}



