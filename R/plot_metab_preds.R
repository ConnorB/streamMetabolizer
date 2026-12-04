#' Plot metabolism predictions
#'
#' Plots modeled values as lines, observed values as points
#'
#' @param metab_preds A data.frame of predictions such as that returned by
#'   predict_metab().
#' @param y_var Character. Should the plot display predicted values of GPP
#'   and/or ER? The default is to plot both.
#' @param style Character indicating which graphics package to use.
#' @param y_lim List of named vectors, each of which has length 2 and is numeric
#'   and has a name in the possible values of y_var. NA within a vector
#'   indicates that the data range should be used. for ggplot2, y_lim is only
#'   used to exclude values outside that range and is ignored if the data span a
#'   narrower range.
#' @returns A ggplot object.
#' @examplesIf interactive()
#' mm <- metab_night(specs(mm_name('night')), data=data_metab('10', day_start=12, day_end=36))
#' plot_metab_preds(mm)
#' @import dplyr
#' @export
plot_metab_preds <- function(
  metab_preds,
  y_var = c('GPP', 'ER'),
  style = c('ggplot2'),
  y_lim = list(GPP = c(NA, NA), ER = c(NA, NA))
) {
  if (is(metab_preds, 'metab_model')) {
    metab_preds <- predict_metab(metab_preds)
  }

  style <- match.arg(style)
  y_var <- match.arg(y_var, several.ok = TRUE)

  params <- list(
    xlab = 'Local date',
    ylab = 'Predictions',
    colors = list(GPP = c('#007929', '#23BC47'), ER = c('#A64B00', '#FF7400'))
  )

  metab_preds_GPP <- mutate(
    metab_preds,
    as = 'GPP',
    fit = .data$GPP,
    lwr = .data$GPP.lower,
    upr = .data$GPP.upper,
    var = 'GPP (g m^-2 d^-1)',
    col1 = params$colors[['GPP']][1],
    col2 = params$colors[['GPP']][2],
    lab = 'GPP~(g~m^-2~d^-1)'
  )
  metab_preds_ER <- mutate(
    metab_preds,
    as = 'ER',
    fit = .data$ER,
    lwr = .data$ER.lower,
    upr = .data$ER.upper,
    var = 'ER (g m^-2 d^-1)',
    col1 = params$colors[['ER']][1],
    col2 = params$colors[['ER']][2],
    lab = 'ER~(g~m^-2~d^-1)'
  )

  metab_preds_all <- bind_rows(metab_preds_GPP, metab_preds_ER) |>
    mutate(
      var = ordered(
        .data$var,
        c(GPP = 'GPP (g m^-2 d^-1)', ER = 'ER (g m^-2 d^-1)')
      )
    )

  plot_out <- switch(
    style,
    'ggplot2' = {
      if (!requireNamespace("ggplot2", quietly = TRUE)) {
        .cli_abort(
          c(
            "{.pkg ggplot2} is required for {.arg style} = {.val ggplot2}.",
            "i" = "Install it with {.run install.packages('ggplot2')}."
          )
        )
      }

      preds_ggplot <- metab_preds_all |>
        filter(.data$as %in% y_var) |>
        filter(!all(is.na(.data$fit)), .by = "as") |>
        filter_plot_y_lim(y_lim, 'fit')
      g <- ggplot2::ggplot(preds_ggplot, ggplot2::aes(x = .data$date))
      if (any(!is.na(preds_ggplot$lwr) & !is.na(preds_ggplot$upr))) {
        g <- g +
          ggplot2::geom_errorbar(
            ggplot2::aes(
              ymin = .data$lwr,
              ymax = .data$upr,
              color = .data$col1
            ),
            alpha = 0.5
          )
      }
      g <- g +
        ggplot2::geom_line(
          ggplot2::aes(y = .data$fit, color = .data$col1),
          na.rm = TRUE
        ) +
        ggplot2::geom_point(
          ggplot2::aes(y = .data$fit, color = .data$col1),
          na.rm = TRUE
        ) +
        ggplot2::scale_color_identity(guide = 'none') +
        ggplot2::theme_bw() +
        ggplot2::facet_grid(
          rows = ggplot2::vars(.data$var),
          scales = "free_y"
        ) +
        ggplot2::xlab(params$xlab) +
        ggplot2::ylab(params$ylab)
      g
    },
    'dygraphs' = {
      if (!requireNamespace("dygraphs", quietly = TRUE)) {
        .cli_abort(
          c(
            "{.pkg dygraphs} is required for {.arg style} = {.val dygraphs}.",
            "i" = "Install it with {.run install.packages('dygraphs')}."
          )
        )
      }
      if (!requireNamespace("xts", quietly = TRUE)) {
        .cli_abort(
          c(
            "{.pkg xts} is required for {.arg style} = {.val dygraphs}.",
            "i" = "Install it with {.run install.packages('xts')}."
          )
        )
      }

      .cli_abort("{.arg style} = {.val dygraphs} is not yet supported.")
    }
  )

  plot_out
}
