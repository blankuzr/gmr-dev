testthat::test_that("pvalue_column picks p-like columns flexibly", {
  coef_table <- cbind(
    Estimate = c(1, 2),
    `Std. Error` = c(0.1, 0.2),
    stat = c(10, 11),
    `p.value` = c(0.01, 0.02)
  )
  rownames(coef_table) <- c("a", "b")

  pvals <- gmr:::pvalue_column(coef_table)
  testthat::expect_equal(unname(pvals), c(0.01, 0.02))
  testthat::expect_equal(names(pvals), c("a", "b"))
})

testthat::test_that("unsupported objects error cleanly", {
  testthat::expect_error(gmr(list()), "Unsupported model class")
})
