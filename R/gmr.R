#' General model results
#'
#' Build a coefficient table with confidence intervals, p-values, and
#' console-friendly output for supported model classes.
#'
#' @param model A supported model object (`glm`, `glmerMod`, `lmerMod`,
#'   `lmerModLmerTest`, `mblogit`, or `lm`).
#' @param ... Optional arguments passed to class-specific methods (currently
#'   `gmr_estimates()`).
#' @return A tibble containing predictors, factor levels, estimates,
#'   95% confidence interval bounds, and p-values, with class `"gmr"`
#'   for custom printing.
#' @section Additional arguments:
#' \describe{
#' \item{exponentiate}{Logical. If `TRUE`, exponentiates estimates and confidence
#' intervals (useful for odds ratios). Supported by `glm`, `glmerMod`,
#' `mblogit`, and `mblogit` methods.}
#' }
#' @examples
#' fit <- stats::glm(vs ~ hp + wt, data = mtcars, family = stats::binomial())
#' gmr(fit)
#' @export
gmr <- function(model, ...) {
  UseMethod("gmr")
}

#' @export
gmr.default <- function(model, ...) {
  rlang::abort(
    paste0(
      "Unsupported model class `",
      class(model)[[1]],
      "`. Add a gmr() method for this class."
    )
  )
}

if (getRversion() >= "2.15.1") {
  utils::globalVariables(".data")
}


# Core worker --------------------------------------------------------------------
#' @keywords internal
#' @noRd
gmr_core <- function(model, ...) {
  model_formula <- gmr_formula(model)
  formula_text <- rlang::expr_text(model_formula, width = 500L)

  y_type <- gmr_response_type(model)
  y_event <- gmr_response_event(model)

  model_estimates <- gmr_estimates(model, ...)
  model_p <- gmr_pvalues(model)
  term_levels <- gmr_factor_levels(model)

  model_report <-
    model_estimates |>
    dplyr::left_join(term_levels, by = "x") |>
    dplyr::mutate(p.value = model_p[.data$x]) |>
    dplyr::mutate(
      term = dplyr::coalesce(.data$term, .data$x)
    ) |>
    dplyr::select(-tidyselect::all_of("x")) |>
    dplyr::relocate(
      dplyr::starts_with("term"),
      .before = dplyr::everything()
    )

  # Vector with 2 values,
  # 1: Fit metric str
  # 2: Metric value str
  model_fit <- gmr_model_fit(model)

  attr(model_report, "gmr_formula") <- formula_text
  attr(model_report, "gmr_y_type") <- y_type
  attr(model_report, "gmr_y_event") <- y_event
  attr(model_report, "gmr_model_fit") <- model_fit
  class(model_report) <- c("gmr", class(model_report))

  model_report
}

# Generic helpers ---------------------------------------------------------------
#' @keywords internal
#' @noRd
gmr_formula <- function(model) {
  UseMethod("gmr_formula")
}

#' @keywords internal
#' @noRd
gmr_formula.default <- function(model) {
  rlang::abort(
    paste0(
      "No formula extractor for class `",
      class(model)[[1]],
      "`. Add gmr_formula() method."
    )
  )
}

#' @keywords internal
#' @noRd
gmr_response_type <- function(model) {
  UseMethod("gmr_response_type")
}

#' @keywords internal
#' @noRd
gmr_response_type.default <- function(model) {
  rlang::abort(
    paste0(
      "No response type method for class `",
      class(model)[[1]],
      "`. Add gmr_response_type() method."
    )
  )
}

#' @keywords internal
#' @noRd
gmr_response_event <- function(model) {
  UseMethod("gmr_response_event")
}

#' @keywords internal
#' @noRd
gmr_response_event.default <- function(model) {
  rlang::abort(
    paste0(
      "No response event method for class `",
      class(model)[[1]],
      "`. Add gmr_response_event() method."
    )
  )
}

#' @keywords internal
#' @noRd
gmr_factor_levels <- function(model) {
  UseMethod("gmr_factor_levels")
}

#' @keywords internal
#' @noRd
gmr_factor_levels.default <- function(model) {
  rlang::abort(
    paste0(
      "No factor level method for class `",
      class(model)[[1]],
      "`. Add gmr_factor_levels() method."
    )
  )
}

#' @keywords internal
#' @noRd
gmr_estimates <- function(model, ...) {
  UseMethod("gmr_estimates")
}

#' @keywords internal
#' @noRd
gmr_estimates.default <- function(model, ...) {
  rlang::abort(
    paste0(
      "No estimate method for class `",
      class(model)[[1]],
      "`. Add gmr_estimates() method."
    )
  )
}

#' @keywords internal
#' @noRd
gmr_pvalues <- function(model) {
  UseMethod("gmr_pvalues")
}

#' @keywords internal
#' @noRd
gmr_pvalues.default <- function(model) {
  rlang::abort(
    paste0(
      "No p-value method for class `",
      class(model)[[1]],
      "`. Add gmr_pvalues() method."
    )
  )
}

#' @keywords internal
#' @noRd
gmr_model_fit <- function(model) {
  UseMethod("gmr_model_fit")
}

#' @keywords internal
#' @noRd
gmr_model_fit.default <- function(model) {
  rlang::abort(
    paste0(
      "No model fit method for class `",
      class(model)[[1]],
      "`. Add gmr_model_fit() method."
    )
  )
}


# Shared helpers ----------------------------------------------------------------
#' @keywords internal
#' @noRd
gmr_cli_output <- function(
  formula_text,
  y_type,
  y_event,
  model_fit,
  model_report
) {
  cli::cli_div(
    theme = list(
      span.formula = list(color = "orange"),
      span.strong = list(color = "cyan")
    )
  )

  cli::cli_text("\n")
  cli::cli_text("Model: {.formula {formula_text}}")
  # Display model fit assessment
  if (!identical(model_fit, c("", ""))) {
    # Round Model fit metric value:
    cli::cli_text(
      "{model_fit[1]}: {model_fit[2]}"
    )
  }
  cli::cli_text("Y type: {.strong {y_type}}")
  if (identical(y_type, "Classification")) {
    cli::cli_text("Y event: {.strong {y_event}}")
  }
  cli::cli_text("\n")

  pretty_table <-
    model_report |>
    dplyr::mutate(dplyr::across(
      tidyselect::all_of(c('estimate', 'conf.low', 'conf.high')),
      ~ prettyunits::pretty_signif(., digits = 3, sci_range = 2, sci_sep = "e")
    )) |>
    dplyr::mutate(dplyr::across(
      tidyselect::all_of(c('p.value')),
      ~ prettyunits::pretty_p_value(., minval = 0.0001)
    )) |>
    dplyr::mutate(
      p.value = dplyr::case_when(
        as.numeric(gsub("<", "", gsub(">", "", .data$p.value))) <
          0.05 ~ cli::col_green(
          .data$p.value
        ),
        as.numeric(gsub("<", "", gsub(">", "", .data$p.value))) <
          0.10 ~ cli::col_yellow(.data$p.value),
        TRUE ~ cli::col_silver(.data$p.value)
      )
    ) |>
    dplyr::mutate(
      term.level = ifelse(
        is.na(.data$term.level),
        "",
        .data$term.level
      )
    )

  term_min_w <- max(nchar(pretty_table$term))
  term.level_min_w <- nchar('term.level')
  estimate_min_w <- nchar('estimate')
  conf.low_min_w <- nchar('conf.low')
  conf.high_min_w <- nchar('conf.high')
  p.value_min_w <- nchar("p.value")

  render_cli_table(
    pretty_table,
    widths = c(
      term = term_min_w,
      term.level = term.level_min_w,
      estimate = estimate_min_w,
      conf.low = conf.low_min_w,
      conf.high = conf.high_min_w,
      p.value = p.value_min_w
    )
  )
}

#' @keywords internal
#' @noRd
ansi_pad <- function(x, width) {
  pad_len <- pmax(0L, width - cli::ansi_nchar(x))
  paste0(x, strrep(" ", pad_len))
}

#' @keywords internal
#' @noRd
render_cli_table <- function(df, widths) {
  stopifnot(all(names(widths) %in% names(df)))

  header <- names(widths)
  cli::cat_line(cli::style_underline(cli::col_silver(paste(
    purrr::map2_chr(header, widths, ansi_pad),
    collapse = "  "
  ))))

  purrr::walk(seq_len(nrow(df)), function(i) {
    row <- purrr::map2_chr(df[i, header], widths, ansi_pad)
    cli::cat_line(paste(row, collapse = "  "))
  })
}

#' @keywords internal
#' @noRd
empty_factor_levels <- function() {
  tibble::tibble(
    term = character(),
    term.level = character(),
    x = character()
  )
}

#' @keywords internal
#' @noRd
classification_event <- function(response) {
  if (is.factor(response) && length(levels(response)) >= 2L) {
    # If classifying into groups of >2, remove ref level of response
    return(levels(response)[-1L])
  }
  if (is.logical(response)) {
    return("TRUE")
  }
  if (is.numeric(response) && all(response %in% c(0, 1))) {
    return("1")
  }

  ""
}

#' @keywords internal
#' @noRd
pvalue_column <- function(coef_table) {
  p_cols <- which(
    grepl("p", colnames(coef_table), ignore.case = TRUE) |
      grepl("pr\\(", colnames(coef_table), ignore.case = TRUE)
  )

  if (length(p_cols) > 0L) {
    target <- p_cols[[1]]
    p <- coef_table[, target, drop = TRUE]
  } else {
    # For models that do not provide p values,
    # return empty named vec
    p <- rep(NA, length(rownames(coef_table)))
  }

  stats::setNames(p, rownames(coef_table))
}

#' @keywords internal
#' @noRd
empty_model_fit <- function() {
  c('', '')
}

#' @keywords internal
#' @noRd
format_model_adjr2 <- function(x) {
  x <- as.numeric(x)
  value_rounded <- prettyunits::pretty_round(
    x,
    digits = 2
  )
  # Custom coloring scale for Adj.R2's on scale of 0-1
  if (x >= 0.75) {
    value_display <- cli::col_green(value_rounded)
  }
  if (x < 0.75 && x >= 0.50) {
    value_display <- cli::col_yellow(value_rounded)
  }
  if (x < 0.5) {
    value_display <- cli::col_red(value_rounded)
  }
  value_display
}

#' @keywords internal
#' @noRd
format_model_auc <- function(x) {
  x <- as.numeric(x)
  value_rounded <- prettyunits::pretty_round(
    x,
    digits = 2
  )
  # Custom coloring scale for AUC on scale of 0-1
  if (x >= 0.8) {
    value_display <- cli::col_green(value_rounded)
  }
  if (x < 0.8 && x >= 0.6) {
    value_display <- cli::col_yellow(value_rounded)
  }
  if (x < 0.6) {
    value_display <- cli::col_red(value_rounded)
  }
  value_display
}

#' @keywords internal
#' @noRd
format_model_brier <- function(x) {
  x <- as.numeric(x)
  value_rounded <- prettyunits::pretty_round(
    x,
    digits = 2
  )
  # Custom coloring scale for Brier score (lower is better)
  if (x <= 0.1) {
    value_display <- cli::col_green(value_rounded)
  }
  if (x > 0.1 && x <= 0.25) {
    value_display <- cli::col_yellow(value_rounded)
  }
  if (x > 0.25) {
    value_display <- cli::col_red(value_rounded)
  }
  value_display
}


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
