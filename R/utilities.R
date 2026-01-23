# Shared Helpers ----------------------------------------------------------------
#' @keywords internal
#' @noRd
empty_factor_levels <- function() {
  tibble::tibble(
    term = character(),
    term.level = character(),
    x = character()
  )
}


#' @keywords internal
#' @noRd
classification_event <- function(response) {
  if (is.factor(response) && length(levels(response)) >= 2L) {
    # If classifying into groups of >2, remove ref level of response
    return(levels(response)[-1L])
  }
  if (is.logical(response)) {
    return("TRUE")
  }
  if (is.numeric(response) && all(response %in% c(0, 1))) {
    return("1")
  }

  ""
}


#' @keywords internal
#' @noRd
pvalue_column <- function(coef_table) {
  p_cols <- which(
    grepl("p", colnames(coef_table), ignore.case = TRUE) |
      grepl("pr\\(", colnames(coef_table), ignore.case = TRUE)
  )

  if (length(p_cols) > 0L) {
    target <- p_cols[[1]]
    p <- coef_table[, target, drop = TRUE]
  } else {
    # For models that do not provide p values,
    # return empty named vec
    p <- rep(NA, length(rownames(coef_table)))
  }

  stats::setNames(p, rownames(coef_table))
}


#' @keywords internal
#' @noRd
gmr_confint_table <- function(model, ...) {
  confint_args <- list(...)
  if (length(confint_args) > 0L && any(names(confint_args) == "")) {
    rlang::abort("All confint arguments must be named (e.g., level = 0.9).")
  }

  confint_call <- utils::modifyList(
    list(object = model, level = 0.95, method = "Wald"),
    confint_args
  )

  suppressWarnings(
    {
      conf_table <- do.call(stats::confint, confint_call)
    }
  )

  conf_table |>
    tibble::as_tibble(rownames = "x") |>
    stats::setNames(c("x", "conf.low", "conf.high"))
}
