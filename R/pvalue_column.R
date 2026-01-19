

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
