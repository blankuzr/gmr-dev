expand_brier_counts <- function(prob, success, failure) {
  success <- as.integer(round(success))
  failure <- as.integer(round(failure))
  purrr::pmap_dfr(
    list(prob = prob, success = success, failure = failure),
    function(prob, success, failure) {
      tibble::tibble(
        truth = factor(
          c(rep("pos", success), rep("neg", failure)),
          levels = c("pos", "neg")
        ),
        estimate = rep(prob, success + failure)
      )
    }
  )
}

expect_brier_matches_yardstick <- function(
  truth,
  estimate,
  actual
) {
  expected <- yardstick::brier_class_vec(
    truth = truth,
    estimate = estimate,
    event_level = "first"
  )
  testthat::expect_equal(actual, expected, tolerance = 1e-6)
}

testthat::test_that("calculate_brier_glm matches yardstick for numeric 0/1 responses", {
  testthat::skip_if_not_installed("yardstick")

  fit <- stats::glm(vs ~ hp + wt, data = mtcars, family = stats::binomial())
  p <- stats::predict(fit, type = "response")
  y <- stats::model.response(stats::model.frame(fit))

  brier <- gmr:::calculate_brier_glm(fit, p)
  truth <- factor(y, levels = c(1, 0), labels = c("pos", "neg"))

  expect_brier_matches_yardstick(truth, p, brier)
})

testthat::test_that("calculate_brier_glm matches yardstick for factor responses", {
  testthat::skip_if_not_installed("yardstick")

  df <- mtcars
  df$vs <- factor(df$vs, levels = c(0, 1), labels = c("no", "yes"))

  fit <- stats::glm(vs ~ hp + wt, data = df, family = stats::binomial())
  p <- stats::predict(fit, type = "response")
  y <- stats::model.response(stats::model.frame(fit))

  brier <- gmr:::calculate_brier_glm(fit, p)
  truth <- factor(y, levels = c("yes", "no"))

  expect_brier_matches_yardstick(truth, p, brier)
})

testthat::test_that("calculate_brier_glm matches yardstick for cbind responses", {
  testthat::skip_if_not_installed("yardstick")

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

  brier <- gmr:::calculate_brier_glm(fit, p)

  expanded <- expand_brier_counts(p, df$success, df$failure)
  truth <- expanded$truth
  estimate <- expanded$estimate
  
  expect_brier_matches_yardstick(truth, estimate, brier)
})

testthat::test_that("calculate_brier_glm matches yardstick for proportions with weights", {
  testthat::skip_if_not_installed("yardstick")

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

  brier <- gmr:::calculate_brier_glm(fit, p)

  success <- df$y * df$w
  failure <- (1 - df$y) * df$w
  expanded <- expand_brier_counts(p, success, failure)
  truth <- expanded$truth
  estimate <- expanded$estimate

  expect_brier_matches_yardstick(truth, estimate, brier)

})

testthat::test_that("calculate_brier_glm matches yardstick for proportions without weights", {
  testthat::skip_if_not_installed("yardstick")

  df <- data.frame(
    y = c(0.1, 0.3, 0.6, 0.8),
    x = c(1, 2, 3, 4)
  )

  fit <- stats::glm(y ~ x, data = df, family = stats::quasibinomial())
  p <- stats::predict(fit, type = "response")

  brier <- gmr:::calculate_brier_glm(fit, p)

  denom <- 10
  success <- df$y * denom
  failure <- (1 - df$y) * denom
  expanded <- expand_brier_counts(p, success, failure)
  truth <- expanded$truth
  estimate <- expanded$estimate

  expect_brier_matches_yardstick(truth, estimate, brier)
})
