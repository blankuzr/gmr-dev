# Changelog

All notable changes to this project will be documented in this file.

## 0.0.0.28
- Documentation cleanup and updates.

## 0.0.0.27
- Added cyan highlighting to CI method in CLI output.

## 0.0.0.26
- Filtered unsupported `confint()` arguments per model class with warnings.

## 0.0.0.25
- Added support for passing confidence interval arguments through `gmr()` via `...`.

## 0.0.0.24
- Reorganized shared helpers into focused modules (metrics, formatting, CLI).
- Consolidated core gmr helper logic into the main gmr file.

## 0.0.0.23
- Adjusted dispersion ratio coloring to flag underdispersion.

## 0.0.0.22
- Added Poisson glm model fit metrics for residual deviance ratio and overdispersion.
- Added formatting helpers and tests for the new Poisson metrics.

## 0.0.0.21
- Fixed model fit metrics attribute name used by CLI output.

## 0.0.0.20
- Reorganized R/ folder and function cleanup.
- Renamed functions

## 0.0.0.19
- Reorganized testthat helpers and glm tests.
- Added shared Brier/Yardstick helper for test comparisons.

## 0.0.0.18
- Added comprehensive Brier score tests comparing against `yardstick`.
- Documented Brier alignment with `yardstick`.
- Fixed Brier weighting for `cbind()` responses without explicit weights.

## 0.0.0.17
- Added more comprehensive glm AUC tests comparing against `yardstick`.
- Added `yardstick` to Suggests for test coverage.
- Reorganized tests

## 0.0.0.16
- Added AUC proportion validation and warning for missing weights.
- Added tests for AUC proportion handling.

## 0.0.0.15
- Added AUC and Brier score model fit metrics for binomial/quasibinomial glm.
- Added formatting helpers for AUC and Brier score output.

## 0.0.0.14
- Added Poisson response type support for glm and glmerMod.

## 0.0.0.13
- Added model fit lm method.

## 0.0.0.12
- Added model fit methods placeholder and removed support for mmblogit.

## 0.0.0.11
- Added a custom print method for `gmr` objects and a `gmr` class return.

## 0.0.0.10
- Documented `...` support and method-specific details for `gmr()`.
- Expanded model coverage tests, including `lmerMod`, and improved p-value handling.
- Refined README with private install instructions and usage examples.
- Cleaned package metadata, license files, and check notes.
