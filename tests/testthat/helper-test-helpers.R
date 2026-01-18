expect_gmr_columns <- function(df) {
  testthat::expect_s3_class(df, "gmr")
  testthat::expect_s3_class(df, "tbl_df")
  testthat::expect_equal(
    names(df),
    c("term", "term.level", "estimate", "conf.low", "conf.high", "p.value")
  )
  testthat::expect_gt(nrow(df), 0)
  if (is.logical(df$p.value)) {
    testthat::expect_true(all(is.na(df$p.value)))
  } else {
    testthat::expect_type(df$p.value, "double")
  }
}

expect_empty_model_fit <- function(model) {
  testthat::expect_identical(gmr:::gmr_model_fit(model), c("", ""))
}

expect_lm_model_fit <- function(model) {
  fit <- gmr:::gmr_model_fit(model)
  testthat::expect_equal(length(fit), 2)
  testthat::expect_identical(fit[[1]], "Adj.R2")
  fit_value <- as.numeric(fit[[2]])
  testthat::expect_false(is.na(fit_value))
  testthat::expect_gte(fit_value, 0)
  testthat::expect_lte(fit_value, 1)
}

expect_glm_classification_fit <- function(model) {
  fit <- gmr:::gmr_model_fit(model)
  testthat::expect_equal(length(fit), 2)
  testthat::expect_identical(fit[[1]], "AUC|Brier score")
  fit_value <- cli::ansi_strip(fit[[2]])
  parts <- strsplit(fit_value, "\\|")[[1]]
  testthat::expect_length(parts, 2)
  auc <- as.numeric(parts[[1]])
  brier <- as.numeric(parts[[2]])
  testthat::expect_false(is.na(auc))
  testthat::expect_false(is.na(brier))
  testthat::expect_gte(auc, 0)
  testthat::expect_lte(auc, 1)
  testthat::expect_gte(brier, 0)
  testthat::expect_lte(brier, 1)
}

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
