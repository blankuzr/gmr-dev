
expect_glm_classification_fit_metrics <- function(model) {
  fit_metrics <- gmr:::gmr_model_fit_metrics(model)
  testthat::expect_equal(length(fit_metrics), 2)
  testthat::expect_identical(fit_metrics[[1]], "AUC|Brier score")
  fit_value <- cli::ansi_strip(fit_metrics[[2]])
  parts <- strsplit(fit_value, "\\|")[[1]]
  testthat::expect_length(parts, 2)
  auc <- as.numeric(parts[[1]])
  brier <- as.numeric(parts[[2]])
  testthat::expect_false(is.na(auc))
  testthat::expect_false(is.na(brier))
  testthat::expect_gte(auc, 0)
  testthat::expect_lte(auc, 1)
  testthat::expect_gte(brier, 0)
  testthat::expect_lte(brier, 1)
}

testthat::test_that("gmr handles binomial glm models", {
  fit <- stats::glm(vs ~ hp + wt, data = mtcars, family = stats::binomial())
  capture.output(result <- gmr(fit))

  expect_gmr_columns(result)
  expect_glm_classification_fit_metrics(fit)
})

testthat::test_that("gmr handles quasibinomial glm models", {
  fit <- stats::glm(vs ~ hp + wt, data = mtcars, family = stats::quasibinomial())
  capture.output(result <- gmr(fit))

  expect_gmr_columns(result)
  expect_glm_classification_fit_metrics(fit)
})

testthat::test_that("gmr_model_fit returns AUC and Brier for quasibinomial glm models", {
  fit <- stats::glm(vs ~ hp + wt, data = mtcars, family = stats::quasibinomial())

  expect_glm_classification_fit_metrics(fit)
})

testthat::test_that("gmr_response_type returns Count for poisson glm models", {
  fit <- stats::glm(carb ~ mpg + wt, data = mtcars, family = stats::poisson())

  testthat::expect_identical(gmr:::gmr_response_type(fit), "Count")
})

testthat::test_that("gmr_model_fit is empty for poisson glm models", {
  fit <- stats::glm(carb ~ mpg + wt, data = mtcars, family = stats::poisson())

  expect_empty_model_fit_metrics(fit)
})

testthat::test_that("gmr captures factor levels for glm", {
  mtcars_factor <- mtcars
  mtcars_factor$cyl <- factor(mtcars_factor$cyl)

  fit <- stats::glm(vs ~ cyl, data = mtcars_factor, family = stats::binomial())
  capture.output(result <- gmr(fit))

  expect_gmr_columns(result)
  expect_glm_classification_fit_metrics(fit)
  testthat::expect_true(any(!is.na(result$term.level)))
})
