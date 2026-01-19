
# Core worker --------------------------------------------------------------------
#' @keywords internal
#' @noRd
gmr_core <- function(model, ...) {
  model_formula <- gmr_formula(model)
  formula_text <- rlang::expr_text(model_formula, width = 500L)

  y_type <- gmr_response_type(model)
  y_event <- gmr_response_event(model)

  model_estimates <- gmr_estimates(model, ...)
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