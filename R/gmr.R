#' General model results
#'
#' Build a coefficient table with confidence intervals, p-values, and
#' console-friendly output for supported model classes.
#'
#' @param model A supported model object (`glm`, `glmerMod`, `lmerMod`,
#'   `lmerModLmerTest`, `mblogit`, or `lm`).
#' @param ... Optional arguments passed to class-specific methods (currently
#'   `gmr_estimates()`).
#' @return A tibble containing predictors, factor levels, estimates,
#'   95% confidence interval bounds, and p-values, with class `"gmr"`
#'   for custom printing.
#' @section Additional arguments:
#' \describe{
#' \item{exponentiate}{Logical. If `TRUE`, exponentiates estimates and confidence
#' intervals (useful for odds ratios). Supported by `glm`, `glmerMod`,
#' `mblogit`, and `mblogit` methods.}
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
