testthat::test_that("gmr handles lm models", {
  fit <- stats::lm(mpg ~ hp + wt, data = mtcars)
  capture.output(result <- gmr(fit))

  expect_gmr_columns(result)
  expect_lm_model_fit(fit)
})
