#' Print a gmr object
#'
#' @param x A gmr object.
#' @param ... Unused.
#' @export
print.gmr <- function(x, ...) {
  formula_text <- attr(x, "gmr_formula", exact = TRUE)
  y_type <- attr(x, "gmr_y_type", exact = TRUE)
  y_event <- attr(x, "gmr_y_event", exact = TRUE)
  model_fit_metrics <- attr(x, "gmr_model_fit_metrics", exact = TRUE)
  confint_meta <- attr(x, "gmr_confint", exact = TRUE)
  if (is.null(formula_text) || is.null(y_type) || is.null(y_event)) {
    return(NextMethod())
  }

  gmr_cli_output(
    formula_text = formula_text,
    y_type = y_type,
    y_event = y_event,
    model_fit_metrics = model_fit_metrics,
    confint_meta = confint_meta,
    model_report = x
  )

  invisible(x)
}
