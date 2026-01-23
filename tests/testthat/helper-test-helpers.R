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

expect_empty_model_fit_metrics <- function(model) {
  testthat::expect_identical(gmr:::gmr_model_fit_metrics(model), c("", ""))
}

expect_confint_match <- function(result, conf_table, term = "(Intercept)", tolerance = 1e-6) {
  conf_row <- conf_table[conf_table$x == term, , drop = FALSE]
  result_row <- result[result$term == term, , drop = FALSE]

  testthat::expect_equal(
    result_row$conf.low,
    conf_row$conf.low,
    tolerance = tolerance
  )
  testthat::expect_equal(
    result_row$conf.high,
    conf_row$conf.high,
    tolerance = tolerance
  )
}

expect_confint_meta <- function(result, level, method, class_name) {
  meta <- attr(result, "gmr_confint")
  testthat::expect_true(is.list(meta))
  testthat::expect_identical(meta$level, level)
  testthat::expect_identical(meta$method, method)
  testthat::expect_identical(meta$class, class_name)
}



