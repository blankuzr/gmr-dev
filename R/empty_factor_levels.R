
#' @keywords internal
#' @noRd
empty_factor_levels <- function() {
  tibble::tibble(
    term = character(),
    term.level = character(),
    x = character()
  )
}
