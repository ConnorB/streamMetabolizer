test_that("append_plot_gaps adds one missing row after each date", {
  dates <- as.Date(c("2020-01-01", "2020-01-02"))
  data <- tibble::tibble(
    date = rep(dates, each = 2),
    solar.time = as.POSIXct("2020-01-01", tz = "UTC") +
      c(0, 1, 86400, 86401),
    pure = 1:4,
    mod = 5:8,
    obs = 9:12
  )

  result <- append_plot_gaps(data)

  expect_equal(result$date, rep(dates, each = 3))
  expect_equal(result$solar.time[c(3, 6)], data$solar.time[c(2, 4)])
  expect_equal(
    unname(is.na(unlist(result[c(3, 6), c("pure", "mod", "obs")]))),
    rep(TRUE, 6)
  )
  expect_equal(
    result[-c(3, 6), names(data)],
    data,
    ignore_attr = TRUE
  )
})

test_that("filter_plot_y_lim drops only out-of-range values", {
  preds <- tibble::tibble(
    as = c("conc", "conc", "conc", "pctsat"),
    pure = NA_real_,
    mod = c(5, 12, NA, 200),
    obs = c(6, 7, 8, 200)
  )

  result <- filter_plot_y_lim(
    preds,
    list(conc = c(0, 10), pctsat = c(NA, NA)),
    c("pure", "mod", "obs")
  )

  expect_equal(result$mod, c(5, NA, 200))
})

test_that("plot_DO_preds keeps data when y_lim is set and DO.pure is absent", {
  skip_if_not_installed("ggplot2")
  DO_preds <- tibble::tibble(
    date = as.Date("2020-01-01"),
    solar.time = as.POSIXct("2020-01-01", tz = "UTC") + c(0, 600, 1200),
    DO.sat = 10,
    DO.mod = c(8, 9, 30),
    DO.obs = c(8.1, 9.2, 9.5)
  )

  plot <- plot_DO_preds(DO_preds, y_var = "conc", y_lim = list(conc = c(0, 20)))

  expect_equal(plot$data$mod, c(8, 9))
})
