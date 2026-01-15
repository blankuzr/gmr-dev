
# gmr

<!-- badges: start -->
[![R-CMD-check](https://github.com/blankuzr/gmr-dev/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/blankuzr/gmr-dev/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

The goal of gmr is to build tidy, console-friendly model summaries with
estimates, confidence intervals, and p-values for supported model classes.
It currently supports `glm`, `glmerMod`, `lmerMod`, `lmerModLmerTest`,
`mblogit`/`mmblogit`, and `lm`.

## Installation

This package is hosted in a private GitHub repo, so installation requires
a GitHub Personal Access Token (PAT) with access to the repo.

``` r
# One-time: store your PAT in ~/.Renviron
# GITHUB_PAT=your_token_here

# Then install from GitHub
pak::pak("blankuzr/gmr-dev")
```

Alternatively, set the token for the current session:

``` r
Sys.setenv(GITHUB_PAT = "your_token_here")
pak::pak("blankuzr/gmr-dev")
```

## Example

This is a basic example which shows you how to use `gmr()`:

``` r
library(gmr)

# GLM with odds ratios
fit_glm <- stats::glm(vs ~ hp + wt, data = mtcars, family = stats::binomial())
gmr(fit_glm, exponentiate = TRUE)

# Linear model
fit_lm <- stats::lm(mpg ~ hp + wt, data = mtcars)
gmr(fit_lm)
```

Mixed-effects examples (requires lme4/lmerTest):

``` r
if (requireNamespace("lme4", quietly = TRUE)) {
  data("sleepstudy", package = "lme4")
  fit_lmer <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)
  gmr(fit_lmer)
}

if (requireNamespace("lme4", quietly = TRUE)) {
  data("cbpp", package = "lme4")
  fit_glmer <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = cbpp,
    family = stats::binomial()
  )
  gmr(fit_glmer, exponentiate = TRUE)
}
```
