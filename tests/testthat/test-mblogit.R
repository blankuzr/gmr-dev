testthat::test_that("gmr handles mblogit models when mclogit is available", {
  testthat::skip_if_not_installed("mclogit")

  iris_bin <- subset(iris, Species != "setosa")
  iris_bin$Species <- factor(iris_bin$Species)

  fit <- mclogit::mblogit(Species ~ Sepal.Length + Sepal.Width, data = iris_bin)
  capture.output(result <- gmr(fit))

  expect_gmr_columns(result)
  expect_empty_model_fit_metrics(fit)
})

testthat::test_that("gmr warns and ignores unsupported mblogit confint args", {
  testthat::skip_if_not_installed("mclogit")

  iris_bin <- subset(iris, Species != "setosa")
  iris_bin$Species <- factor(iris_bin$Species)

  fit <- mclogit::mblogit(Species ~ Sepal.Length + Sepal.Width, data = iris_bin)

  testthat::expect_warning(
    capture.output(result <- gmr(fit, method = "Wald", level = 0.9)),
    "gmr\\(mblogit\\): ignoring unsupported confint args: method"
  )

  conf_table <- stats::confint(fit, level = 0.9) |>
    tibble::as_tibble(rownames = "x") |>
    stats::setNames(c("x", "conf.low", "conf.high"))

  term <- result$term[[1]]
  expect_confint_match(result, conf_table, term = term, tolerance = 1e-5)
  expect_confint_meta(result, 0.9, "Wald (z)", "mblogit")
})
