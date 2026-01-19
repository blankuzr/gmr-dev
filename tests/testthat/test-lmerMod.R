testthat::test_that("gmr handles lmer models when lme4 is available", {
  testthat::skip_if_not_installed("lme4")

  data("sleepstudy", package = "lme4")
  sleepstudy$DayGroup <- factor(ifelse(sleepstudy$Days < 5, "early", "late"))

  fit <- lme4::lmer(Reaction ~ DayGroup + (1 | Subject), data = sleepstudy)
  capture.output(result <- gmr(fit))

  expect_gmr_columns(result)
  expect_empty_model_fit_metrics(fit)
  testthat::expect_true(any(!is.na(result$term.level)))
  testthat::expect_true(all(is.na(result$p.value)))
})
