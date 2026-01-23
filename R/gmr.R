#' General model results
#'
#' Build a coefficient table with confidence intervals, p-values, and
#' console-friendly output for supported model classes.
#'
#' @param model A supported model object (`glm`, `glmerMod`, `lmerMod`,
#'   `lmerModLmerTest`, `mblogit`, or `lm`).
#' @param ... Optional arguments passed to class-specific methods (currently
#'   `gmr_estimates()`). Named arguments that match `stats::confint()` (for
#'   example, `level` or `method`) are forwarded to confidence interval
#'   computation (defaults to `level = 0.95` and `method = "Wald"`).
#' @return A tibble containing predictors, factor levels, estimates,
#'   95% confidence interval bounds, and p-values, with class `"gmr"`
#'   for custom printing.
#' @section Additional arguments:
#' \describe{
#' \item{exponentiate}{Logical. If `TRUE`, exponentiates estimates and confidence
#' intervals (useful for odds ratios). Supported by `glm`, `glmerMod`, and
#' `mblogit` methods.}
#' \item{level, method, parm, ...}{Named arguments forwarded to
#' `stats::confint()` or model-specific methods (defaults to `level = 0.95` and
#' `method = "Wald"`; for example, `level = 0.9` or `method = "Wald"`).}
#' }
#' @examples
#' fit <- stats::glm(vs ~ hp + wt, data = mtcars, family = stats::binomial())
#' gmr(fit)
#' @export
gmr <- function(model, ...) {
  UseMethod("gmr")
}

#' @export
gmr.default <- function(model, ...) {
  rlang::abort(
    paste0(
      "Unsupported model class `",
      class(model)[[1]],
      "`. Add a gmr() method for this class."
    )
  )
}

if (getRversion() >= "2.15.1") {
  utils::globalVariables(".data")
}



# Core worker --------------------------------------------------------------------
#' @keywords internal
#' @noRd
gmr_core <- function(model, ...) {
  model_estimates <- gmr_estimates(model, ...)
  model_formula <- gmr_formula(model)
  formula_text <- rlang::expr_text(model_formula, width = 500L)

  y_type <- gmr_response_type(model)
  y_event <- gmr_response_event(model)

  model_p <- gmr_pvalues(model)
  term_levels <- gmr_factor_levels(model)

  model_report <-
    model_estimates |>
    dplyr::left_join(term_levels, by = "x") |>
    dplyr::mutate(p.value = model_p[.data$x]) |>
    dplyr::mutate(
      term = dplyr::coalesce(.data$term, .data$x)
    ) |>
    dplyr::select(-tidyselect::all_of("x")) |>
    dplyr::relocate(
      dplyr::starts_with("term"),
      .before = dplyr::everything()
    )

  # Vector with 2 values,
  # 1: Fit metric str
  # 2: Metric value str
  model_fit_metrics <- gmr_model_fit_metrics(model)

  attr(model_report, "gmr_formula") <- formula_text
  attr(model_report, "gmr_y_type") <- y_type
  attr(model_report, "gmr_y_event") <- y_event
  attr(model_report, "gmr_model_fit_metrics") <- model_fit_metrics
  class(model_report) <- c("gmr", class(model_report))

  model_report
}
