testthat::test_that("gmr handles mblogit models when mclogit is available", {
  testthat::skip_if_not_installed("mclogit")

  iris_bin <- subset(iris, Species != "setosa")
  iris_bin$Species <- factor(iris_bin$Species)

  fit <- mclogit::mblogit(Species ~ Sepal.Length + Sepal.Width, data = iris_bin)
  capture.output(result <- gmr(fit))

  expect_gmr_columns(result)
  expect_empty_model_fit_metrics(fit)
})

testthat::test_that("gmr supports mblogit confint methods when available", {
  testthat::skip_if_not_installed("mclogit")

  iris_bin <- subset(iris, Species != "setosa")
  iris_bin$Species <- factor(iris_bin$Species)

  fit <- mclogit::mblogit(Species ~ Sepal.Length + Sepal.Width, data = iris_bin)

  for (method in c("Wald", "profile", "boot")) {
    capture.output(result <- gmr(fit, method = method))

    conf_table <- stats::confint(fit, method = method, level = 0.95) |>
      tibble::as_tibble(rownames = "x") |>
      stats::setNames(c("x", "conf.low", "conf.high"))

    term <- result$term[[1]]
    expect_confint_match(result, conf_table, term = term, tolerance = 1e-5)
  }
})
