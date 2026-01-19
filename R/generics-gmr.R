
# Generic helpers ---------------------------------------------------------------
#' @keywords internal
#' @noRd
gmr_formula <- function(model) {
  UseMethod("gmr_formula")
}

#' @keywords internal
#' @noRd
gmr_formula.default <- function(model) {
  rlang::abort(
    paste0(
      "No formula extractor for class `",
      class(model)[[1]],
      "`. Add gmr_formula() method."
    )
  )
}

#' @keywords internal
#' @noRd
gmr_response_type <- function(model) {
  UseMethod("gmr_response_type")
}

#' @keywords internal
#' @noRd
gmr_response_type.default <- function(model) {
  rlang::abort(
    paste0(
      "No response type method for class `",
      class(model)[[1]],
      "`. Add gmr_response_type() method."
    )
  )
}

#' @keywords internal
#' @noRd
gmr_response_event <- function(model) {
  UseMethod("gmr_response_event")
}

#' @keywords internal
#' @noRd
gmr_response_event.default <- function(model) {
  rlang::abort(
    paste0(
      "No response event method for class `",
      class(model)[[1]],
      "`. Add gmr_response_event() method."
    )
  )
}

#' @keywords internal
#' @noRd
gmr_factor_levels <- function(model) {
  UseMethod("gmr_factor_levels")
}

#' @keywords internal
#' @noRd
gmr_factor_levels.default <- function(model) {
  rlang::abort(
    paste0(
      "No factor level method for class `",
      class(model)[[1]],
      "`. Add gmr_factor_levels() method."
    )
  )
}

#' @keywords internal
#' @noRd
gmr_estimates <- function(model, ...) {
  UseMethod("gmr_estimates")
}

#' @keywords internal
#' @noRd
gmr_estimates.default <- function(model, ...) {
  rlang::abort(
    paste0(
      "No estimate method for class `",
      class(model)[[1]],
      "`. Add gmr_estimates() method."
    )
  )
}

#' @keywords internal
#' @noRd
gmr_pvalues <- function(model) {
  UseMethod("gmr_pvalues")
}

#' @keywords internal
#' @noRd
gmr_pvalues.default <- function(model) {
  rlang::abort(
    paste0(
      "No p-value method for class `",
      class(model)[[1]],
      "`. Add gmr_pvalues() method."
    )
  )
}

#' @keywords internal
#' @noRd
gmr_model_fit_metrics <- function(model) {
  UseMethod("gmr_model_fit_metrics")
}

#' @keywords internal
#' @noRd
gmr_model_fit_metrics.default <- function(model) {
  rlang::abort(
    paste0(
      "No model fit metric method for class `",
      class(model)[[1]],
      "`. Add gmr_model_fit_metrics() method."
    )
  )
}
