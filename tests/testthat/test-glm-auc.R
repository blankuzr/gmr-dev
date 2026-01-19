
expect_auc_matches_yardstick <- function(
  truth,
  estimate,
  actual,
  case_weights = NULL
) {
  testthat::skip_if_not_installed("yardstick")

  if (!is.factor(truth)) {
    truth <- factor(truth, levels = c(0, 1), labels = c("neg", "pos"))
  }

  expected <- yardstick::roc_auc_vec(
    truth = truth,
    estimate = estimate,
    event_level = "second",
    case_weights = case_weights
  )

  testthat::expect_equal(actual, expected, tolerance = 1e-6)
}



testthat::test_that("calculate_auc_glm matches yardstick for numeric 0/1 responses", {
  fit <- stats::glm(vs ~ hp + wt, data = mtcars, family = stats::binomial())
  p <- stats::predict(fit, type = "response")
  y <- stats::model.response(stats::model.frame(fit))

  auc <- gmr:::calculate_auc_glm(fit, p)

  expect_auc_matches_yardstick(y, p, auc)
})

testthat::test_that("calculate_auc_glm matches yardstick for factor responses", {
  df <- mtcars
  df$vs <- factor(df$vs, levels = c(0, 1), labels = c("no", "yes"))

  fit <- stats::glm(vs ~ hp + wt, data = df, family = stats::binomial())
  p <- stats::predict(fit, type = "response")
  y <- stats::model.response(stats::model.frame(fit))

  auc <- gmr:::calculate_auc_glm(fit, p)

  expect_auc_matches_yardstick(y, p, auc)
})

testthat::test_that("calculate_auc_glm matches yardstick for cbind responses", {
  df <- data.frame(
    x = c(1, 2, 3, 4),
    success = c(6, 2, 5, 3),
    failure = c(1, 4, 2, 6)
  )
  fit <- stats::glm(
    cbind(success, failure) ~ x,
    data = df,
    family = stats::binomial()
  )
  p <- stats::predict(fit, type = "response")

  auc <- gmr:::calculate_auc_glm(fit, p)

  truth <- factor(
    c(rep("pos", length(p)), rep("neg", length(p))),
    levels = c("neg", "pos")
  )
  estimate <- c(p, p)
  weights <- c(df$success, df$failure)

  expect_auc_matches_yardstick(truth, estimate, auc, case_weights = weights)
})

testthat::test_that("calculate_auc_glm matches yardstick for proportions with weights", {
  df <- data.frame(
    y = c(0.2, 0.5, 0.75, 0.1),
    x = c(1, 2, 3, 4),
    w = c(10, 8, 12, 10)
  )

  fit <- stats::glm(
    y ~ x,
    data = df,
    weights = w,
    family = stats::quasibinomial()
  )
  p <- stats::predict(fit, type = "response")

  auc <- gmr:::calculate_auc_glm(fit, p)

  success <- df$y * df$w
  failure <- (1 - df$y) * df$w
  truth <- factor(
    c(rep("pos", length(p)), rep("neg", length(p))),
    levels = c("neg", "pos")
  )
  estimate <- c(p, p)
  weights <- c(success, failure)

  expect_auc_matches_yardstick(truth, estimate, auc, case_weights = weights)
})

testthat::test_that("calculate_auc_glm warns for proportions without weights", {
  df <- data.frame(
    y = c(0.1, 0.3, 0.6, 0.8),
    x = c(1, 2, 3, 4)
  )
  fit <- stats::glm(y ~ x, data = df, family = stats::quasibinomial())

  testthat::expect_warning(
    auc <- gmr:::calculate_auc_glm(fit),
    "Proportion response detected without explicit weights"
  )

  p <- stats::predict(fit, type = "response")
  success <- df$y
  failure <- 1 - df$y
  truth <- factor(
    c(rep("pos", length(p)), rep("neg", length(p))),
    levels = c("neg", "pos")
  )
  estimate <- c(p, p)
  weights <- c(success, failure)

  expect_auc_matches_yardstick(truth, estimate, auc, case_weights = weights)
})

testthat::test_that("calculate_auc_glm errors for proportions outside [0, 1]", {
  fit <- stats::glm(mpg ~ hp, data = mtcars)

  testthat::expect_error(
    gmr:::calculate_auc_glm(fit),
    "Proportion y must be in \\[0, 1\\]"
  )
})
