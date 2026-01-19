

expect_lm_model_fit_metrics <- function(model) {
  fit_metrics <- gmr:::gmr_model_fit_metrics(model)
  testthat::expect_equal(length(fit_metrics), 2)
  testthat::expect_identical(fit_metrics[[1]], "Adj.R2")
  fit_value <- as.numeric(fit_metrics[[2]])
  testthat::expect_false(is.na(fit_value))
  testthat::expect_gte(fit_value, 0)
  testthat::expect_lte(fit_value, 1)
}



testthat::test_that("gmr handles lm models", {
  fit <- stats::lm(mpg ~ hp + wt, data = mtcars)
  capture.output(result <- gmr(fit))

  expect_gmr_columns(result)
  expect_lm_model_fit_metrics(fit)
})
