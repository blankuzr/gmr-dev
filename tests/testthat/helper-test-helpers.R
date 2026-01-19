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



