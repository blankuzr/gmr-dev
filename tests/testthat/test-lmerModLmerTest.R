testthat::test_that("gmr handles lmerTest models when available", {
  testthat::skip_if_not_installed("lmerTest")
  testthat::skip_if_not_installed("lme4")

  data("sleepstudy", package = "lme4")
  fit <- lmerTest::lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)
  capture.output(result <- gmr(fit))

  expect_gmr_columns(result)
  expect_empty_model_fit_metrics(fit)
})

testthat::test_that("gmr defaults lmerModLmerTest confint method to Wald", {
  testthat::skip_if_not_installed("lmerTest")
  testthat::skip_if_not_installed("lme4")

  data("sleepstudy", package = "lme4")
  fit <- lmerTest::lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)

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

  expect_confint_meta(result, 0.95, "Wald (z)", "lmerModLmerTest")
})

testthat::test_that("gmr warns on unsupported lmerModLmerTest confint args", {
  testthat::skip_if_not_installed("lmerTest")
  testthat::skip_if_not_installed("lme4")

  data("sleepstudy", package = "lme4")
  fit <- lmerTest::lmer(Reaction ~ 1 + (1 | Subject), data = sleepstudy)

  testthat::expect_warning(
    capture.output(result <- gmr(fit, trace = TRUE)),
    "gmr\\(lmerModLmerTest\\): ignoring unsupported confint args: trace"
  )

  conf_table <- stats::confint(fit, method = "Wald", level = 0.95) |>
    tibble::as_tibble(rownames = "x") |>
    stats::setNames(c("x", "conf.low", "conf.high"))

  expect_confint_match(result, conf_table, tolerance = 1e-6)
  expect_confint_meta(result, 0.95, "Wald (z)", "lmerModLmerTest")
})

testthat::test_that("gmr supports lmerModLmerTest confint methods", {
  testthat::skip_if_not_installed("lmerTest")
  testthat::skip_if_not_installed("lme4")

  data("sleepstudy", package = "lme4")
  fit <- lmerTest::lmer(Reaction ~ 1 + (1 | Subject), data = sleepstudy)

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
