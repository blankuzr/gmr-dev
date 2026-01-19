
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
