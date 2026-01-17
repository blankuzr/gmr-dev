expect_gmr_columns <- function(df) {
  expect_s3_class(df, "gmr")
  expect_s3_class(df, "tbl_df")
  expect_equal(
    names(df),
    c("term", "term.level", "estimate", "conf.low", "conf.high", "p.value")
  )
  expect_gt(nrow(df), 0)
  if (is.logical(df$p.value)) {
    expect_true(all(is.na(df$p.value)))
  } else {
    expect_type(df$p.value, "double")
  }
}

expect_empty_model_fit <- function(model) {
  expect_identical(gmr:::gmr_model_fit(model), c("", ""))
}

expect_lm_model_fit <- function(model) {
  fit <- gmr:::gmr_model_fit(model)
  expect_equal(length(fit), 2)
  expect_identical(fit[[1]], "Adj.R2")
  fit_value <- as.numeric(fit[[2]])
  expect_false(is.na(fit_value))
  expect_gte(fit_value, 0)
  expect_lte(fit_value, 1)
}

expect_glm_classification_fit <- function(model) {
  fit <- gmr:::gmr_model_fit(model)
  expect_equal(length(fit), 2)
  expect_identical(fit[[1]], "AUC|Brier score")
  fit_value <- cli::ansi_strip(fit[[2]])
  parts <- strsplit(fit_value, "\\|")[[1]]
  expect_length(parts, 2)
  auc <- as.numeric(parts[[1]])
  brier <- as.numeric(parts[[2]])
  expect_false(is.na(auc))
  expect_false(is.na(brier))
  expect_gte(auc, 0)
  expect_lte(auc, 1)
  expect_gte(brier, 0)
  expect_lte(brier, 1)
}

test_that("gmr handles binomial glm models", {
  fit <- stats::glm(vs ~ hp + wt, data = mtcars, family = stats::binomial())
  capture.output(result <- gmr(fit))

  expect_gmr_columns(result)
  expect_glm_classification_fit(fit)
})

test_that("gmr_model_fit returns AUC and Brier for quasibinomial glm models", {
  fit <- stats::glm(vs ~ hp + wt, data = mtcars, family = stats::quasibinomial())

  expect_glm_classification_fit(fit)
})

test_that("calculate_auc_glm warns for proportions without weights", {
  df <- data.frame(
    y = c(0.1, 0.3, 0.6, 0.8),
    x = c(1, 2, 3, 4)
  )
  fit <- stats::glm(y ~ x, data = df, family = stats::quasibinomial())

  expect_warning(
    gmr:::calculate_auc_glm(fit),
    "Proportion response detected without explicit weights"
  )
})

test_that("calculate_auc_glm errors for proportions outside [0, 1]", {
  fit <- stats::glm(mpg ~ hp, data = mtcars)

  expect_error(
    gmr:::calculate_auc_glm(fit),
    "Proportion y must be in \\[0, 1\\]"
  )
})

test_that("gmr_response_type returns Count for poisson glm models", {
  fit <- stats::glm(carb ~ mpg + wt, data = mtcars, family = stats::poisson())

  expect_identical(gmr:::gmr_response_type(fit), "Count")
})

test_that("gmr_model_fit is empty for poisson glm models", {
  fit <- stats::glm(carb ~ mpg + wt, data = mtcars, family = stats::poisson())

  expect_empty_model_fit(fit)
})

test_that("gmr captures factor levels for glm", {
  mtcars_factor <- mtcars
  mtcars_factor$cyl <- factor(mtcars_factor$cyl)

  fit <- stats::glm(vs ~ cyl, data = mtcars_factor, family = stats::binomial())
  capture.output(result <- gmr(fit))

  expect_gmr_columns(result)
  expect_glm_classification_fit(fit)
  expect_true(any(!is.na(result$term.level)))
})

test_that("gmr handles lm models", {
  fit <- stats::lm(mpg ~ hp + wt, data = mtcars)
  capture.output(result <- gmr(fit))

  expect_gmr_columns(result)
  expect_lm_model_fit(fit)
})

test_that("gmr handles glmer models when lme4 is available", {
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

test_that("gmr_response_type returns Count for poisson glmerMod models", {
  testthat::skip_if_not_installed("lme4")

  data("cbpp", package = "lme4")
  fit <- lme4::glmer(
    incidence ~ period + (1 | herd),
    data = cbpp,
    family = stats::poisson()
  )

  expect_identical(gmr:::gmr_response_type(fit), "Count")
})

test_that("gmr handles lmer models when lme4 is available", {
  testthat::skip_if_not_installed("lme4")

  data("sleepstudy", package = "lme4")
  sleepstudy$DayGroup <- factor(ifelse(sleepstudy$Days < 5, "early", "late"))

  fit <- lme4::lmer(Reaction ~ DayGroup + (1 | Subject), data = sleepstudy)
  capture.output(result <- gmr(fit))

  expect_gmr_columns(result)
  expect_empty_model_fit(fit)
  expect_true(any(!is.na(result$term.level)))
  expect_true(all(is.na(result$p.value)))
})

test_that("gmr handles lmerTest models when available", {
  testthat::skip_if_not_installed("lmerTest")
  testthat::skip_if_not_installed("lme4")

  data("sleepstudy", package = "lme4")
  fit <- lmerTest::lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)
  capture.output(result <- gmr(fit))

  expect_gmr_columns(result)
  expect_empty_model_fit(fit)
})

test_that("gmr handles mblogit models when mclogit is available", {
  testthat::skip_if_not_installed("mclogit")

  iris_bin <- subset(iris, Species != "setosa")
  iris_bin$Species <- factor(iris_bin$Species)

  fit <- mclogit::mblogit(Species ~ Sepal.Length + Sepal.Width, data = iris_bin)
  capture.output(result <- gmr(fit))

  expect_gmr_columns(result)
  expect_empty_model_fit(fit)
})

test_that("pvalue_column picks p-like columns flexibly", {
  coef_table <- cbind(
    Estimate = c(1, 2),
    `Std. Error` = c(0.1, 0.2),
    stat = c(10, 11),
    `p.value` = c(0.01, 0.02)
  )
  rownames(coef_table) <- c("a", "b")

  pvals <- gmr:::pvalue_column(coef_table)
  expect_equal(unname(pvals), c(0.01, 0.02))
  expect_equal(names(pvals), c("a", "b"))
})

test_that("unsupported objects error cleanly", {
  expect_error(gmr(list()), "Unsupported model class")
})
