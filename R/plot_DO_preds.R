#' Plot dissolved oxygen predictions
#'
#' Plots modeled values as lines, observed values as points
#'
#' @param DO_preds A data.frame of predictions such as that returned by
#'   predict_DO().
#' @param y_var Character. Should the plot display predicted & observed values
#'   in concentration (conc) or as percent of saturation (pctsat)? The default
#'   is to plot both.
#' @param style Character indicating which graphics package to use.
#' @param y_lim List of named vectors, each of which has length 2 and is numeric
#'   and has a name in the possible values of y_var. NA within a vector
#'   indicates that the data range should be used. for ggplot2, y_lim is only
#'   used to exclude values outside that range and is ignored if the data span a
#'   narrower range.
#' @inheritParams predict_DO
#' @returns A ggplot object when `style = "ggplot2"` or a dygraph object when
#'   `style = "dygraphs"`.
#' @examplesIf interactive()
#' mm <- metab_night(specs(mm_name('night')), data=data_metab('3', day_start=12, day_end=36))
#' plot_DO_preds(mm)
#' plot_DO_preds(mm, date_start='2012-09-19', date_end='2012-09-19')
#' plot_DO_preds(mm, style='dygraphs', y_var='pctsat')
#' @import dplyr
#' @export
plot_DO_preds <- function(
  DO_preds,
  y_var = c('conc', 'pctsat', 'ddodt'),
  style = c('ggplot2', 'dygraphs'),
  y_lim = list(conc = c(NA, NA), pctsat = c(NA, NA), ddodt = c(NA, NA)),
  date_start = NA,
  date_end = NA,
  use_saved = TRUE # these inherited from predict_DO
) {
  if (is(DO_preds, 'metab_model')) {
    DO_preds <- predict_DO(
      DO_preds,
      date_start = date_start,
      date_end = date_end,
      use_saved = use_saved
    )
  }

  style <- match.arg(style)
  y_var <- match.arg(y_var, several.ok = TRUE)

  params <- list(
    xlab = 'Local time',
    ylab = 'Predictions (lines) and observations (points)',
    colors = list(
      conc = c('#CE9C59', '#A64B00', '#FF7400'),
      pctsat = c('#7CA586', '#007929', '#23BC47'),
      ddodt = c('#4A5869', '#05326D', '#4282D3')
    )
  )

  DO_preds_conc <- mutate(
    DO_preds,
    as = 'conc',
    var = 'DO (mg/L)',
    lab = 'DO (mg/L)',
    col.pure = params$colors$conc[1],
    col.mod = params$colors$conc[2],
    col.obs = params$colors$conc[3],
    pure = if (exists('DO.pure', DO_preds)) .data$DO.pure else NA,
    mod = .data$DO.mod,
    obs = .data$DO.obs
  )
  DO_preds_pctsat <- mutate(
    DO_preds,
    as = 'pctsat',
    var = 'DO (% sat)',
    lab = 'DO (% sat)',
    col.pure = params$colors$pctsat[1],
    col.mod = params$colors$pctsat[2],
    col.obs = params$colors$pctsat[3],
    pure = if (exists('DO.pure', DO_preds)) {
      100 * .data$DO.pure / .data$DO.sat
    } else {
      NA
    },
    mod = 100 * .data$DO.mod / .data$DO.sat,
    obs = 100 * .data$DO.obs / .data$DO.sat
  )
  DO_preds_ddodt <-
    mutate(
      DO_preds[-1, ],
      as = 'ddodt',
      var = 'dDO/dt (mg/L/d)',
      lab = 'dDO/dt~(mg~L^-1~d^-1)',
      col.pure = params$colors$ddodt[1],
      col.mod = params$colors$ddodt[2],
      col.obs = params$colors$ddodt[3],
      pure = if (exists('DO.pure', DO_preds)) {
        diff(DO_preds$DO.pure) /
          as.numeric(diff(DO_preds$solar.time), units = "days")
      } else {
        NA
      },
      mod = diff(DO_preds$DO.mod) /
        as.numeric(diff(DO_preds$solar.time), units = "days"),
      obs = diff(DO_preds$DO.obs) /
        as.numeric(diff(DO_preds$solar.time), units = "days")
    ) |>
    mutate(
      pure = ifelse(diff(DO_preds$date) == 0, .data$pure, NA),
      mod = ifelse(diff(DO_preds$date) == 0, .data$mod, NA),
      obs = ifelse(diff(DO_preds$date) == 0, .data$obs, NA)
    )

  DO_preds_all <- bind_rows(DO_preds_conc, DO_preds_pctsat, DO_preds_ddodt) |>
    mutate(
      var = ordered(
        .data$var,
        c(conc = 'DO (mg/L)', pctsat = 'DO (% sat)', ddodt = 'dDO/dt (mg/L/d)')[
          y_var
        ]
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

      preds_ggplot <- DO_preds_all |>
        filter(.data$as %in% y_var) |>
        filter_plot_y_lim(y_lim, c('pure', 'mod', 'obs'))
      g <- ggplot2::ggplot(
        preds_ggplot,
        ggplot2::aes(x = .data$solar.time, group = .data$date)
      )
      # optional (only applies to sim models): 'pure' lines
      if (!all(is.na(preds_ggplot$pure))) {
        g <- g +
          ggplot2::geom_line(
            ggplot2::aes(y = .data$pure, color = .data$col.pure),
            linewidth = 0.8,
            na.rm = TRUE
          )
      }
      g +
        ggplot2::geom_point(
          ggplot2::aes(y = .data$obs, color = .data$col.obs),
          alpha = 0.6,
          na.rm = TRUE
        ) +
        ggplot2::geom_line(
          ggplot2::aes(y = .data$mod, color = .data$col.mod),
          linewidth = 0.8,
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

      preds_xts <- DO_preds_all |>
        filter(.data$as %in% y_var) |>
        arrange(.data$solar.time) |>
        append_plot_gaps()

      prep_dygraph <- function(y_var) {
        prepped <- preds_xts |>
          filter(.data$as == y_var) |>
          select("pure", "mod", "obs", "solar.time") |>
          mutate(
            solar.time = lubridate::force_tz(.data$solar.time, Sys.getenv("TZ"))
          ) |> # dygraphs makes some funky tz assumptions. this seems to help.
          (\(x) {
            xts::xts(
              x = select(x, -"solar.time"),
              order.by = x$solar.time,
              unique = FALSE,
              tzone = Sys.getenv("TZ")
            )
          })()
        if (all(is.na(prepped[, 'pure']))) {
          prepped <- prepped[, c('mod', 'obs')]
        }
        prepped
      }
      if (length(y_var) > 1) {
        y_var <- y_var[1]
        .cli_warn(
          "Only one {.arg y_var} can be plotted in a dygraph; plotting {.val {y_var}}."
        )
      }
      y_var_long <- preds_xts |>
        filter(.data$as == y_var) |>
        slice(1) |>
        (\(x) x[['var']])() |>
        as.character()
      y_var_col <- params$colors[[y_var]]
      dat <- prep_dygraph(y_var)
      ymin <- max(
        c(min(c(unclass(dat)), na.rm = TRUE), y_lim[[y_var]][1]),
        na.rm = TRUE
      )
      ymax <- min(
        c(max(c(unclass(dat)), na.rm = TRUE), y_lim[[y_var]][2]),
        na.rm = TRUE
      )
      d <- dygraphs::dygraph(
        dat,
        xlab = params$xlab,
        ylab = y_var_long,
        group = 'plot_DO_preds'
      )
      if (ncol(dat) == 3) {
        d <- d |>
          dygraphs::dySeries(
            'pure',
            drawPoints = FALSE,
            label = paste0("Pure ", y_var_long),
            color = y_var_col[1]
          )
      }
      d |>
        dygraphs::dySeries(
          'mod',
          drawPoints = FALSE,
          label = paste0("Modeled ", y_var_long),
          color = y_var_col[2]
        ) |>
        dygraphs::dySeries(
          'obs',
          drawPoints = TRUE,
          strokeWidth = 0,
          label = paste0("Observed ", y_var_long),
          color = y_var_col[3]
        ) |>
        dygraphs::dyAxis(
          'y',
          valueRange = (c(ymin, ymax) + (ymax - ymin) * c(-0.05, 0.15))
        ) |>
        dygraphs::dyOptions(colorSaturation = 1) |>
        dygraphs::dyLegend(labelsSeparateLines = TRUE, width = 300) |>
        dygraphs::dyRangeSelector(height = 20)
    }
  )

  plot_out
}

append_plot_gaps <- function(data) {
  data |>
    reframe(
      {
        out <- pick(everything())
        out <- out[c(seq_len(nrow(out)), nrow(out)), ]
        out[nrow(out), c('pure', 'mod', 'obs')] <- NA
        out
      },
      .by = date
    )
}

# Drop rows of each `y_lim` variable whose non-missing values in `cols` fall
# outside that variable's limits. An NA limit leaves that side unbounded.
filter_plot_y_lim <- function(preds, y_lim, cols) {
  for (y_var in names(y_lim)) {
    lim <- y_lim[[y_var]]
    in_range <- rep(TRUE, nrow(preds))
    for (col in cols) {
      x <- preds[[col]]
      in_range <- in_range &
        (is.na(x) |
          ((is.na(lim[1]) | x >= lim[1]) & (is.na(lim[2]) | x <= lim[2])))
    }
    preds <- preds[preds$as != y_var | in_range, ]
  }
  preds
}
