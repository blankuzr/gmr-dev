# GMR CLI Output ----------------------------------------------------------------
#' @keywords internal
#' @noRd
gmr_cli_output <- function(
  formula_text,
  y_type,
  y_event,
  model_fit_metrics,
  confint_meta,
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
  if (!identical(model_fit_metrics, c("", ""))) {
    # Round Model fit metric value:
    cli::cli_text(
      "{model_fit_metrics[1]}: {model_fit_metrics[2]}"
    )
  }
  cli::cli_text("Y type: {.strong {y_type}}")
  if (identical(y_type, "Classification")) {
    cli::cli_text("Y event: {.strong {y_event}}")
  }
  ci_level <- paste0(
    prettyunits::pretty_round(confint_meta$level * 100, digits = 1),
    "%"
  )
  ci_method <- confint_meta$method
  cli::cli_text("CI: {.strong {ci_level}} {.strong ({ci_method})}")
  cli::cli_text("\n")

  pretty_table <-
    model_report |>
    dplyr::mutate(dplyr::across(
      tidyselect::all_of(c('estimate', 'conf.low', 'conf.high')),
      ~ prettyunits::pretty_signif(
        .,
        digits = 3,
        sci_range = 2,
        sci_sep = "e"
      )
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
