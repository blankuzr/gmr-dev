capture_cli_output <- function(expr) {
  out <- character()
  con <- textConnection("out", "w", local = TRUE)
  on.exit({
    sink(type = "message")
    sink()
    close(con)
  }, add = TRUE)
  sink(con)
  sink(con, type = "message")
  force(expr)
  out
}

testthat::test_that("print.gmr outputs CI metadata for lm", {
  fit <- stats::lm(mpg ~ hp + wt, data = mtcars)

  out <- capture_cli_output(print(gmr(fit)))
  out <- cli::ansi_strip(paste(out, collapse = "\n"))

  testthat::expect_match(out, "CI: 95\\.0% \\(Wald \\(t\\)\\)")
})

testthat::test_that("print.gmr outputs CI metadata for glm", {
  set.seed(246)
  df <- tibble::tibble(
    x1 = stats::rnorm(200),
    x2 = stats::rnorm(200)
  )
  linpred <- 0.2 + 0.4 * df$x1 - 0.3 * df$x2
  df$y <- stats::rbinom(200, 1, stats::plogis(linpred))

  fit <- stats::glm(y ~ x1 + x2, data = df, family = stats::binomial())

  out <- capture_cli_output(print(gmr(fit)))
  out <- cli::ansi_strip(paste(out, collapse = "\n"))

  testthat::expect_match(out, "CI: 95\\.0% \\(profile\\)")
})
