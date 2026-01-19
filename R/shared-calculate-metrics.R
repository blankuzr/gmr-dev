# Shared helpers - Calculate model metrics ----------------------------------------------------------------

#' @keywords internal
#' @note Assumes binary outcomes; for factor responses, `pos_level` defaults to
#'   the second level.
#' @note For `cbind(success, failure)` and proportion responses, weights are
#'   treated as trial counts.
#' @note Returns `NA` when only one class is present.
#' @note Warns if proportions are supplied without explicit weights.
#' @note Matches `yardstick::roc_auc_vec()` for numeric 0/1, factor,
#'   `cbind(success, failure)` responses, and proportion responses with
#'   case weights (event level set to the second level). Proportions without
#'   explicit weights are treated as fractional case weights.
#' @noRd
calculate_auc_glm <- function(model, p = NULL, pos_level = NULL) {
  # Weighted AUC (Mann-Whitney with tie handling)
  auc_weighted <- function(scores, labels, weights = NULL) {
    if (is.null(weights)) {
      weights <- rep(1, length(scores))
    }
    labels <- as.integer(labels)
    pos <- labels == 1
    neg <- labels == 0
    if (!any(pos) || !any(neg)) {
      return(NA_real_)
    }

    w_pos_total <- sum(weights[pos])
    w_neg_total <- sum(weights[neg])

    o <- order(scores)
    scores <- scores[o]
    labels <- labels[o]
    weights <- weights[o]

    auc_num <- 0
    w_neg_before <- 0
    i <- 1
    n <- length(scores)
    while (i <= n) {
      j <- i
      while (j <= n && scores[j] == scores[i]) {
        j <- j + 1
      }
      idx <- i:(j - 1)

      w_pos <- sum(weights[idx][labels[idx] == 1])
      w_neg <- sum(weights[idx][labels[idx] == 0])

      auc_num <- auc_num + w_pos * (w_neg_before + 0.5 * w_neg)
      w_neg_before <- w_neg_before + w_neg
      i <- j
    }

    auc_num / (w_pos_total * w_neg_total)
  }

  if (is.null(p)) {
    p <- stats::predict(model, type = "response")
  }

  mf <- stats::model.frame(model)
  y <- stats::model.response(mf)
  w <- stats::weights(model)
  weights_supplied <- !is.null(model$call$weights)
  if (is.null(w)) {
    w <- rep(1, length(p))
  }

  # Case 1: cbind(success, failure)
  if (is.matrix(y) && ncol(y) == 2) {
    success <- y[, 1]
    failure <- y[, 2]
    probs <- c(p, p)
    labels <- c(rep(1, length(p)), rep(0, length(p)))
    weights <- c(success, failure)
    return(auc_weighted(probs, labels, weights))
  }

  # Case 2: factor response
  if (is.factor(y)) {
    if (is.null(pos_level)) {
      pos_level <- levels(y)[2]
    }
    y <- as.integer(y == pos_level)
  }

  # Case 3: numeric proportions with weights (assumes weights = trials)
  if (is.numeric(y) && !all(y %in% c(0, 1))) {
    if (any(y < 0 | y > 1)) {
      stop("Proportion y must be in [0, 1].")
    }
    if (!weights_supplied) {
      warning(
        "Proportion response detected without explicit weights; ",
        "treating values as fractional counts."
      )
    }
    success <- y * w
    failure <- (1 - y) * w
    probs <- c(p, p)
    labels <- c(rep(1, length(p)), rep(0, length(p)))
    weights <- c(success, failure)
    return(auc_weighted(probs, labels, weights))
  }

  # Case 4: 0/1 numeric
  auc_weighted(p, y, w)
}

#' @keywords internal
#' @note For factor responses, `pos_level` defaults to the second level.
#' @note For `cbind(success, failure)` responses, counts are used directly; if
#'   explicit weights are supplied they scale the counts.
#' @note For proportion responses, `y` must be in [0, 1]; weights are used when
#'   supplied.
#' @note Matches `yardstick::brier_class_vec()` for numeric 0/1, factor,
#'   `cbind(success, failure)` responses, and proportion responses with
#'   case weights (event level set to the second level). Proportions without
#'   explicit weights are treated as fractional case weights.
#' @noRd
calculate_brier_glm <- function(model, p = NULL, pos_level = NULL) {
  if (is.null(p)) {
    p <- stats::predict(model, type = "response")
  }
  mf <- stats::model.frame(model)
  y <- stats::model.response(mf)
  w <- stats::weights(model)
  weights_supplied <- !is.null(model$call$weights)
  if (is.null(w)) {
    w <- rep(1, length(p))
  }

  success <- NULL
  failure <- NULL

  # cbind(success, failure)
  if (is.matrix(y) && ncol(y) == 2) {
    if (weights_supplied) {
      success <- y[, 1] * w
      failure <- y[, 2] * w
    } else {
      success <- y[, 1]
      failure <- y[, 2]
    }
    y <- success / (success + failure)
  }

  # factor response
  if (is.factor(y)) {
    if (is.null(pos_level)) {
      pos_level <- levels(y)[2]
    }
    y <- as.integer(y == pos_level)
  }

  # numeric proportion (not 0/1)
  if (is.numeric(y) && !all(y %in% c(0, 1))) {
    if (any(y < 0 | y > 1)) {
      stop("Proportion y must be in [0, 1].")
    }
  }

  if (is.null(success) || is.null(failure)) {
    success <- y * w
    failure <- (1 - y) * w
  }

  (sum(success * (1 - p)^2) + sum(failure * p^2)) / sum(success + failure)
}


#' @keywords internal
#' @note Returns residual deviance / df.residual for a fitted glm model.
#' @note Currently used only for `family = poisson` glm models.
#' @note Returns `NA` when `df.residual` is zero or unavailable.
#' @noRd
calculate_residual_deviance_ratio_glm <- function(model) {
  df_resid <- stats::df.residual(model)
  if (is.null(df_resid) || df_resid <= 0) {
    return(NA_real_)
  }
  stats::deviance(model) / df_resid
}

#' @keywords internal
#' @note Returns Pearson chi-square / df.residual for a fitted glm model.
#' @note Currently used only for `family = poisson` glm models.
#' @note Returns `NA` when `df.residual` is zero or unavailable.
#' @noRd
calculate_overdispersion_glm <- function(model) {
  df_resid <- stats::df.residual(model)
  if (is.null(df_resid) || df_resid <= 0) {
    return(NA_real_)
  }
  pearson <- stats::residuals(model, type = "pearson")
  sum(pearson^2, na.rm = TRUE) / df_resid
}
