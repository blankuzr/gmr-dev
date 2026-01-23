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


