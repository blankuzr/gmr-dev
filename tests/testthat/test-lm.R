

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

testthat::test_that("gmr forwards confint args to confint", {
  fit <- stats::lm(mpg ~ hp + wt, data = mtcars)
  capture.output(result <- gmr(fit, level = 0.8))

  conf_table <- stats::confint(fit, level = 0.8) |>
    tibble::as_tibble(rownames = "x") |>
    stats::setNames(c("x", "conf.low", "conf.high"))

  intercept <- conf_table[conf_table$x == "(Intercept)", , drop = FALSE]
  result_row <- result[result$term == "(Intercept)", , drop = FALSE]

  testthat::expect_equal(
    result_row$conf.low,
    intercept$conf.low,
    tolerance = 1e-8
  )
  testthat::expect_equal(
    result_row$conf.high,
    intercept$conf.high,
    tolerance = 1e-8
  )

  expect_confint_meta(result, 0.8, "Wald (t)", "lm")
})

testthat::test_that("gmr warns and ignores unsupported lm confint args", {
  fit <- stats::lm(mpg ~ hp + wt, data = mtcars)

  testthat::expect_warning(
    capture.output(result <- gmr(fit, method = "Wald", level = 0.8)),
    "gmr\\(lm\\): ignoring unsupported confint args: method"
  )

  conf_table <- stats::confint(fit, level = 0.8) |>
    tibble::as_tibble(rownames = "x") |>
    stats::setNames(c("x", "conf.low", "conf.high"))

  expect_confint_match(result, conf_table, tolerance = 1e-6)
  expect_confint_meta(result, 0.8, "Wald (t)", "lm")
})
