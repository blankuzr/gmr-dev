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

cli::test_that_cli("print.gmr outputs CI metadata for lm", configs = "ansi", {
  fit <- stats::lm(mpg ~ hp + wt, data = mtcars)

  out_raw <- capture_cli_output(print(gmr(fit)))
  out <- cli::ansi_strip(paste(out_raw, collapse = "\n"))
  ci_line <- out_raw[grep("CI:", cli::ansi_strip(out_raw))][[1]]

  testthat::expect_match(out, "CI: 95\\.0% \\(Wald \\(t\\)\\)")
  testthat::expect_match(ci_line, "\u001b\\[[0-9;]*m")
})

cli::test_that_cli("print.gmr outputs CI metadata for glm", configs = "ansi", {
  set.seed(246)
  df <- tibble::tibble(
    x1 = stats::rnorm(200),
    x2 = stats::rnorm(200)
  )
  linpred <- 0.2 + 0.4 * df$x1 - 0.3 * df$x2
  df$y <- stats::rbinom(200, 1, stats::plogis(linpred))

  fit <- stats::glm(y ~ x1 + x2, data = df, family = stats::binomial())

  out_raw <- capture_cli_output(print(gmr(fit)))
  out <- cli::ansi_strip(paste(out_raw, collapse = "\n"))
  ci_line <- out_raw[grep("CI:", cli::ansi_strip(out_raw))][[1]]

  testthat::expect_match(out, "CI: 95\\.0% \\(profile\\)")
  testthat::expect_match(ci_line, "\u001b\\[[0-9;]*m")
})
