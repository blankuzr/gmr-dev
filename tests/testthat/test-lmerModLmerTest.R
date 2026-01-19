testthat::test_that("gmr handles lmerTest models when available", {
  testthat::skip_if_not_installed("lmerTest")
  testthat::skip_if_not_installed("lme4")

  data("sleepstudy", package = "lme4")
  fit <- lmerTest::lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)
  capture.output(result <- gmr(fit))

  expect_gmr_columns(result)
  expect_empty_model_fit_metrics(fit)
})
