#' General model results
#'
#' Build a coefficient table with confidence intervals, p-values, and
#' console-friendly output for supported model classes.
#'
#' @param model A supported model object (`glm`, `glmerMod`, `lmerMod`,
#'   `lmerModLmerTest`, `mblogit`, or `lm`).
#' @param ... Optional arguments passed to class-specific methods (currently
#'   `gmr_estimates()`). Named arguments that match `stats::confint()` are
#'   forwarded to confidence interval computation. Unsupported confidence
#'   interval arguments are ignored with a warning that includes the model
#'   class. The confidence intervals are computed with `stats::confint()`
#'   for the underlying model class.
#' @return A tibble containing predictors, factor levels, estimates,
#'   confidence interval bounds, and p-values, with class `"gmr"` for
#'   custom printing. The return includes a `gmr_confint` attribute with
#'   the confidence level, method, and model class used.
#' @section Additional arguments:
#' \describe{
#' \item{exponentiate}{Logical. If `TRUE`, exponentiates estimates and confidence
#' intervals (useful for odds ratios). Supported by `glm`, `glmerMod`, and
#' `mblogit` methods.}
#' \item{level, method, parm, ...}{Named arguments forwarded to
#' `stats::confint()` or model-specific methods. Defaults to `level = 0.95` and
#' (where supported) `method = "Wald"`. Unsupported arguments are ignored with
#' a class-specific warning.}
#' }
#' @section Confidence intervals:
#' The confidence intervals are computed by `stats::confint()` for the model
#' class. Defaults and supported arguments differ by class. The CI metadata
#' is stored in `attr(x, "gmr_confint")` with fields `level`, `method`, and
#' `class`, and is surfaced in the CLI output.
#' @examples
#' # Linear model
#' fit_lm <- stats::lm(mpg ~ hp + wt, data = mtcars)
#' gmr(fit_lm)
#'
#' # Binomial glm with a custom confidence level
#' fit_glm <- stats::glm(vs ~ hp + wt, data = mtcars, family = stats::binomial())
#' gmr(fit_glm, level = 0.9)
#'
#' # Exponentiate for odds ratios
#' gmr(fit_glm, exponentiate = TRUE)
#'
#' # Mixed effects (requires lme4)
#' \dontrun{
#'   data("cbpp", package = "lme4")
#'   fit_glmer <- lme4::glmer(
#'     cbind(incidence, size - incidence) ~ period + (1 | herd),
#'     data = cbpp,
#'     family = stats::binomial()
#'   )
#'   gmr(fit_glmer, method = "Wald")
#' }
#'
#' # Multinomial logit (requires mclogit)
#' \dontrun{
#'   iris_bin <- subset(iris, Species != "setosa")
#'   iris_bin$Species <- factor(iris_bin$Species)
#'   fit_mb <- mclogit::mblogit(Species ~ Sepal.Length + Sepal.Width, data = iris_bin)
#'   gmr(fit_mb)
#' }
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
  confint_meta <- attr(model_estimates, "gmr_confint")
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
  attr(model_report, "gmr_confint") <- confint_meta
  class(model_report) <- c("gmr", class(model_report))

  model_report
}
