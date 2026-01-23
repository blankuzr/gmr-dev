#' @export
#' @describeIn gmr Method for `lm` models.
gmr.lm <- function(model, ...) {
  gmr_core(model, ...)
}

#' @keywords internal
#' @noRd
gmr_formula.lm <- function(model) {
  stats::formula(model)
}

#' @keywords internal
#' @noRd
gmr_response_type.lm <- function(model) {
  "Numeric"
}

#' @keywords internal
#' @noRd
gmr_response_event.lm <- function(model) {
  ""
}

#' @keywords internal
#' @noRd
gmr_factor_levels.lm <- function(model) {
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
gmr_estimates.lm <- function(model, ...) {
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
  conf_method <- "Wald (t)"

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
gmr_pvalues.lm <- function(model) {
  coef_table <- summary(model)[["coefficients"]]
  pvalue_column(coef_table)
}


#' @keywords internal
#' @noRd
gmr_model_fit_metrics.lm <- function(model) {
  # model fit for LM is adj. r2
  metric <- "Adj.R2"
  ar2 <- summary(model)$adj.r.squared
  r2_formatted <- format_model_adjr2(ar2)
  c(metric, r2_formatted)
}
