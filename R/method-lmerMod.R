#' @export
#' @describeIn gmr Method for `lmerMod` models.
gmr.lmerMod <- function(model,...) {
  gmr_core(model, ...)
}

#' @keywords internal
#' @noRd
gmr_formula.lmerMod <- function(model) {
  model@call$formula
}

#' @keywords internal
#' @noRd
gmr_response_type.lmerMod <- function(model) {
  family_name <- stats::family(model)$family
  if (family_name %in% c("binomial", "quasibinomial")) {
    return("Classification")
  }

  "Numeric"
}

#' @keywords internal
#' @noRd
gmr_response_event.lmerMod <- function(model) {
  response_name <- all.vars(gmr_formula(model))[1]
  response <- model@frame[[response_name]]
  classification_event(response)
}

#' @keywords internal
#' @noRd
gmr_factor_levels.lmerMod <- function(model) {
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
gmr_estimates.lmerMod <- function(model, ...) {
  estimates <-
    lme4::fixef(model) |>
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

  allowed <- c(
    "level",
    "parm",
    "method",
    "zeta",
    "nsim",
    "boot.type",
    "FUN",
    "quiet",
    "oldNames"
  )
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
    list(object = model, level = 0.95, method = "Wald"),
    confint_args
  )
  conf_level <- confint_call$level
  conf_method <- confint_call$method
  if (identical(conf_method, "Wald")) {
    conf_method <- "Wald (z)"
  }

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

  attr(estimates, "gmr_confint") <- list(
    level = conf_level,
    method = conf_method,
    class = class(model)[[1]]
  )

  estimates
}

#' @keywords internal
#' @noRd
gmr_pvalues.lmerMod <- function(model) {
  coef_table <- summary(model)[["coefficients"]]
  pvalue_column(coef_table)
}

#' @keywords internal
#' @noRd
gmr_model_fit_metrics.lmerMod <- function(model) {
  empty_model_fit_metrics()
}
