library(dplyr)

test_that("metab_Kmodel predictions (predict_metab, predict_DO) make sense", {
  # make up some data.frames of the right sizes
  set.seed(4438)
  # dat = data.frame of instantaneous solar.time and discharge
  dat <- data_metab('3') |>
    select(solar.time) |>
    mutate(discharge = exp(rnorm(length(solar.time))))
  # ddat = data.frame of daily date, discharge.daily, and K600 (made-up data)
  ddat <- data.frame(
    date = seq(
      as.Date("2012-08-15"),
      as.Date("2012-09-15"),
      as.difftime(1, units = 'days')
    ),
    discharge.daily = exp(rnorm(32, 2, 1)),
    K600.daily = rnorm(32, 30, 4)
  ) |>
    mutate(K600.daily.lower = K600.daily - 5, K600.daily.upper = K600.daily + 6)
  # ddat1 = data.frame of just one day of data
  ddat1 <- data.frame(
    date = as.Date("2012-08-24"),
    K600.daily = 20,
    K600.daily.lower = 15,
    K600.daily.upper = 25,
    stringsAsFactors = FALSE
  )

  # 1-day tests: show that Kmodel(mean) won't break even if only 1 data point is entered
  mm <- metab_Kmodel(
    data = NULL,
    data_daily = ddat1,
    specs = specs(mm_name("Kmodel", engine = 'mean'))
  )
  expect_equal(get_fit(mm)$warnings, "omitting sd for weighted mean")
  expect_equal(get_params(mm)$K600.daily, ddat1$K600.daily)
  # test to try show the source of errors in the tests that follow ("0 (non-NA) cases", "invalid 'x'")
  expect_snapshot(
    lm(
      log(K600.daily.obs) ~ log(discharge.daily),
      data = data.frame(
        date = as.Date('2012-08-24'),
        K600.daily.obs = 20,
        discharge.daily = NA,
        weights = 1
      )
    ),
    error = TRUE
  )
  expect_snapshot(
    loess(
      log(K600.daily.obs) ~ as.numeric(date) + log(discharge.daily),
      data = data.frame(
        date = as.Date('2012-08-24'),
        K600.daily.obs = 20,
        discharge.daily = NA,
        weights = 1
      )
    ),
    error = TRUE
  )
  # show that Kmodel(lm) and Kmodel(loess) do break, on model-specific errors
  expect_snapshot(
    suppressMessages(metab_Kmodel(
      data = dat,
      data_daily = ddat1,
      specs = specs(mm_name("Kmodel", engine = 'lm'))
    )),
    error = TRUE
  )
  expect_snapshot(
    suppressMessages(metab_Kmodel(
      data = dat,
      data_daily = ddat1,
      specs = specs(mm_name("Kmodel", engine = 'loess'))
    )),
    error = TRUE
  )

  # mean
  mm_mean <- metab_Kmodel(
    data_daily = ddat,
    specs = specs(mm_name('Kmodel', engine = 'mean'))
  )
  expect_equal(
    get_params(mm_mean)$K600.daily[1],
    get_params(mm_mean)$K600.daily[5]
  )

  # lm
  ms <- specs(mm_name('Kmodel', engine = 'lm'), predictors = c())
  mm <- metab_Kmodel(data_daily = ddat, specs = ms)
  expect_equal(get_params(mm_mean)$K600.daily, get_params(mm)$K600.daily)
  mm <- metab_Kmodel(
    revise(ms, predictors = 'discharge.daily'),
    data_daily = ddat
  )
  mm <- metab_Kmodel(revise(ms, predictors = 'date'), data_daily = ddat)
  mm <- metab_Kmodel(
    revise(ms, predictors = c('discharge.daily', 'date')),
    data_daily = ddat
  )

  # loess
  ms <- specs(mm_name('Kmodel', engine = 'loess'), predictors = 'date')
  mm <- metab_Kmodel(ms, data_daily = ddat)
  mm <- metab_Kmodel(
    revise(ms, other_args = list(span = 1.4)),
    data_daily = ddat
  )
  mm <- metab_Kmodel(
    revise(ms, predictors = c('discharge.daily', 'date')),
    data_daily = ddat
  )
  mm <- metab_Kmodel(
    revise(ms, predictors = 'discharge.daily', other_args = list(span = 2)),
    data_daily = ddat
  )

  # Kmodel should refuse to predict metab or DO
  expect_snapshot(predict_metab(mm), error = TRUE)
  expect_snapshot(predict_DO(mm), error = TRUE)
})

test_that("metab_Kmodel(mean) filters days and averages the kept weights", {
  ddat <- data.frame(
    date = as.Date("2012-08-15") + 0:3,
    K600.daily = c(10, 20, 30, 40),
    K600.daily.lower = c(9, 18, 28, 0),
    K600.daily.upper = c(11, 22, 32, 100),
    discharge.daily = c(1, 1, 5, 1)
  )
  mm <- metab_Kmodel(
    data = NULL,
    data_daily = ddat,
    specs = specs(
      mm_name("Kmodel", engine = "mean"),
      weights = "1/CI",
      filters = c(CI.max = 10, discharge.daily.max = 2)
    )
  )
  expect_identical(get_fit(mm)$errors, character(0))
  expect_equal(
    get_params(mm)$K600.daily,
    rep(exp(weighted.mean(log(c(10, 20)), c(1 / 2, 1 / 4))), 4)
  )
})

test_that("try a complete PRK-K-PR workflow", {
  dat <- data_metab('10', res = '10', day_start = -1, day_end = 25)

  # fit a first-round MLE and extract the K estimates
  mm1 <- metab(specs(mm_name('mle'), day_start = -1, day_end = 25), data = dat)
  K600_mm1 <- get_params(mm1, uncertainty = 'ci') |>
    select(date, K600.daily, K600.daily.lower, K600.daily.upper)

  # smooth the K600s
  mm2 <- metab(
    specs(
      mm_name("Kmodel", engine = 'mean'),
      transforms = c(K600 = 'log'),
      weights = c(),
      predictors = c()
    ),
    data_daily = K600_mm1
  )
  K600_mm2 <- get_params(mm2) |> select(date, K600.daily)

  # refit the MLE with fixed K
  mm3 <- metab(
    specs(mm_name('mle'), day_start = -1, day_end = 25),
    data = dat,
    data_daily = K600_mm2
  )
  expect_length(unique(get_params(mm3)$K600.daily), 1)

  # that should have reduced variance in the GPP & ER predictions
  expect_lt(sd(predict_metab(mm3)$GPP), sd(predict_metab(mm1)$GPP))
  expect_lt(sd(predict_metab(mm3)$ER), sd(predict_metab(mm1)$ER))
})
