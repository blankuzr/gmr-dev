testthat::test_that("gmr handles glmer models when lme4 is available", {
  testthat::skip_if_not_installed("lme4")

  data("cbpp", package = "lme4")
  fit <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = cbpp,
    family = stats::binomial()
  )

  capture.output(result <- gmr(fit))
  expect_gmr_columns(result)
  expect_empty_model_fit(fit)
})

testthat::test_that("gmr_response_type returns Count for poisson glmerMod models", {
  testthat::skip_if_not_installed("lme4")

  data("cbpp", package = "lme4")
  fit <- lme4::glmer(
    incidence ~ period + (1 | herd),
    data = cbpp,
    family = stats::poisson()
  )

  testthat::expect_identical(gmr:::gmr_response_type(fit), "Count")
})
