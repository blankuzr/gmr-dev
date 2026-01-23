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

testthat::test_that("gmr defaults lmerMod confint method to Wald", {
  testthat::skip_if_not_installed("lme4")

  data("sleepstudy", package = "lme4")
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)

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

  expect_confint_meta(result, 0.95, "Wald (z)", "lmerMod")
})

testthat::test_that("gmr warns on unsupported lmerMod confint args", {
  testthat::skip_if_not_installed("lme4")

  data("sleepstudy", package = "lme4")
  fit <- lme4::lmer(Reaction ~ 1 + (1 | Subject), data = sleepstudy)

  testthat::expect_warning(
    capture.output(result <- gmr(fit, trace = TRUE)),
    "gmr\\(lmerMod\\): ignoring unsupported confint args: trace"
  )

  conf_table <- stats::confint(fit, method = "Wald", level = 0.95) |>
    tibble::as_tibble(rownames = "x") |>
    stats::setNames(c("x", "conf.low", "conf.high"))

  expect_confint_match(result, conf_table, tolerance = 1e-6)
  expect_confint_meta(result, 0.95, "Wald (z)", "lmerMod")
})

testthat::test_that("gmr supports lmerMod confint methods", {
  testthat::skip_if_not_installed("lme4")

  data("sleepstudy", package = "lme4")
  fit <- lme4::lmer(Reaction ~ 1 + (1 | Subject), data = sleepstudy)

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
