testthat::test_that("gmr handles glmerMod models when lme4 is available and family is binomial", {
  testthat::skip_if_not_installed("lme4")

  data("cbpp", package = "lme4")
  fit <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = cbpp,
    family = stats::binomial()
  )

  capture.output(result <- gmr(fit))
  expect_gmr_columns(result)
  expect_empty_model_fit_metrics(fit)
})

testthat::test_that("gmr_response_type returns Count for poisson glmerMod models", {
  testthat::skip_if_not_installed("lme4")

  data("cbpp", package = "lme4")
  fit <- lme4::glmer(
    incidence ~ period + (1 | herd),
    data = cbpp,
    family = stats::poisson()
  )

  capture.output(result <- gmr(fit))
  expect_gmr_columns(result)
  expect_empty_model_fit_metrics(fit)

  testthat::expect_identical(gmr:::gmr_response_type(fit), "Count")

})

testthat::test_that("gmr defaults glmerMod confint method to Wald", {
  testthat::skip_if_not_installed("lme4")

  data("cbpp", package = "lme4")
  fit <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = cbpp,
    family = stats::binomial()
  )

  capture.output(result <- gmr(fit))
  conf_table <- stats::confint(fit, method = "Wald", level = 0.95) |>
    tibble::as_tibble(rownames = "x") |>
    stats::setNames(c("x", "conf.low", "conf.high"))

  intercept <- conf_table[conf_table$x == "(Intercept)", , drop = FALSE]
  result_row <- result[result$term == "(Intercept)", , drop = FALSE]

  testthat::expect_equal(
    result_row$conf.low,
    intercept$conf.low,
    tolerance = 1e-6
  )
  testthat::expect_equal(
    result_row$conf.high,
    intercept$conf.high,
    tolerance = 1e-6
  )

  expect_confint_meta(result, 0.95, "Wald (z)", "glmerMod")
})

testthat::test_that("gmr warns on unsupported glmerMod confint args", {
  testthat::skip_if_not_installed("lme4")

  data("cbpp", package = "lme4")
  fit <- lme4::glmer(
    cbind(incidence, size - incidence) ~ 1 + (1 | herd),
    data = cbpp,
    family = stats::binomial()
  )

  testthat::expect_warning(
    capture.output(result <- gmr(fit, trace = TRUE)),
    "gmr\\(glmerMod\\): ignoring unsupported confint args: trace"
  )

  conf_table <- stats::confint(fit, method = "Wald", level = 0.95) |>
    tibble::as_tibble(rownames = "x") |>
    stats::setNames(c("x", "conf.low", "conf.high"))

  expect_confint_match(result, conf_table, tolerance = 1e-6)
  expect_confint_meta(result, 0.95, "Wald (z)", "glmerMod")
})

testthat::test_that("gmr supports glmerMod confint methods", {
  testthat::skip_if_not_installed("lme4")

  data("cbpp", package = "lme4")
  fit <- lme4::glmer(
    cbind(incidence, size - incidence) ~ 1 + (1 | herd),
    data = cbpp,
    family = stats::binomial()
  )

  for (method in c("Wald", "profile")) {
    capture.output(result <- gmr(fit, method = method, quiet = TRUE, oldNames = FALSE))

    conf_table <- stats::confint(
      fit,
      method = method,
      level = 0.95,
      quiet = TRUE,
      oldNames = FALSE
    ) |>
      tibble::as_tibble(rownames = "x") |>
      stats::setNames(c("x", "conf.low", "conf.high"))

    expect_confint_match(result, conf_table, tolerance = 1e-5)
  }

  set.seed(123)
  capture.output(result <- suppressWarnings(gmr(
    fit,
    method = "boot",
    nsim = 10,
    boot.type = "perc",
    quiet = TRUE,
    oldNames = FALSE
  )))
  set.seed(123)
  conf_table <- suppressWarnings(stats::confint(
    fit,
    method = "boot",
    level = 0.95,
    nsim = 10,
    boot.type = "perc",
    quiet = TRUE,
    oldNames = FALSE
  )) |>
    tibble::as_tibble(rownames = "x") |>
    stats::setNames(c("x", "conf.low", "conf.high"))

  expect_confint_match(result, conf_table, tolerance = 1e-4)
})
