testthat::test_that("gmr handles mblogit models when mclogit is available", {
  testthat::skip_if_not_installed("mclogit")

  iris_bin <- subset(iris, Species != "setosa")
  iris_bin$Species <- factor(iris_bin$Species)

  fit <- mclogit::mblogit(Species ~ Sepal.Length + Sepal.Width, data = iris_bin)
  capture.output(result <- gmr(fit))

  expect_gmr_columns(result)
  expect_empty_model_fit_metrics(fit)
})
