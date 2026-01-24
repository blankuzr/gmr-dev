
# gmr

<!-- badges: start -->
[![R-CMD-check](https://github.com/blankuzr/gmr-dev/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/blankuzr/gmr-dev/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

{gmr} returns a tidy object summarizing a supported model's estimates, confidence intervals, and p values. The package contains a new `print` method: `print.gmr`. This method returns to the console a summary of the model results, including the model formula, outcome type and value, model goodness-of-fit metrics, and the tidy table output with colors indicating significance. `gmr()` currently supports models of class `glm`, `glmerMod`, `lmerMod`, `lmerModLmerTest`, `mblogit`, and `lm`.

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
## Confidence Intervals

This package returns confidence intervals for supported models. The specific implementation for confidence intervals is `stats::confint`. In the event `stats::confint` lacks a method for a model, `stats::confint.default` is used. This default method assumes a normal z distribution. `stats::confint` arguments can be passed directly to `gmr()` for models where confint arguments are supported. 

## Goodness of fit metrics

Metrics calculated for goodness of fit include:
1. `lm`: Adjusted R2
2. `glm`: 
  - `family = binomial()`: AUC and Brier Score
  - `family = quasibinomial()`: AUC and Brier Score
  - `family = poisson()`: Residual deviance/df residuals and Pearson x2/df residuals

Note:
Currently, all other model classes return empty model metrics. This is in development and will be expanded to support the other models. 

## Examples

This is a basic example which shows you how to use `gmr()`:

``` r
library(gmr)

# GLM with odds ratios
fit_glm <- stats::glm(vs ~ hp + wt, data = mtcars, family = stats::binomial())
gmr(fit_glm, exponentiate = TRUE)

# Linear model
fit_lm <- stats::lm(mpg ~ hp + wt, data = mtcars)
gmr(fit_lm)

# GLM with odds ratios and a 90% profile confidence interval
fit_glm <- stats::glm(vs ~ hp + wt, data = mtcars, family = stats::binomial())
gmr(fit_glm, exponentiate = TRUE, level = 0.9)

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

# Mixed effects glm model with 95% CI bootstrapped. 
# 95% CI level is the default. 
if (requireNamespace("lme4", quietly = TRUE)) {
  data("cbpp", package = "lme4")
  fit_glmer <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = cbpp,
    family = stats::binomial()
  )
  gmr(fit_glmer, exponentiate = TRUE, method = "boot")
}
```
