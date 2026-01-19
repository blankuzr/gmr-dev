

expect_lm_model_fit <- function(model) {
  fit <- gmr:::gmr_model_fit(model)
  testthat::expect_equal(length(fit), 2)
  testthat::expect_identical(fit[[1]], "Adj.R2")
  fit_value <- as.numeric(fit[[2]])
  testthat::expect_false(is.na(fit_value))
  testthat::expect_gte(fit_value, 0)
  testthat::expect_lte(fit_value, 1)
}



testthat::test_that("gmr handles lm models", {
  fit <- stats::lm(mpg ~ hp + wt, data = mtcars)
  capture.output(result <- gmr(fit))

  expect_gmr_columns(result)
  expect_lm_model_fit(fit)
})
