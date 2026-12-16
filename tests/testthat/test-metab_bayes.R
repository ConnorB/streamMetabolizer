test_that("AR process-error models prepare normalized light fractions", {
  dat <- data_metab('1', '30')
  dat$date <- as.Date(dat$solar.time - lubridate::hours(4))
  model_name <- mm_name(
    'bayes',
    err_obs_iid = FALSE,
    err_proc_acor = TRUE,
    err_proc_acor_light = TRUE,
    err_proc_iid = FALSE,
    deficit_src = 'DO_obs'
  )
  model_specs <- specs(model_name)

  stan_data <- prepdata_bayes(dat, NULL, specs = model_specs)

  expect_contains(names(stan_data), 'light_frac')
  expect_all_true(c(stan_data$light_frac >= 0))
  expect_all_true(c(stan_data$light_frac <= 1))
  expect_equal(
    colSums(stan_data$light_frac[seq_len(stan_data$n24), , drop = FALSE]),
    1
  )
  expect_equal(stan_data$err_proc_acor_light_alpha_sigma, 5)
})

test_that("CmdStan sampler diagnostics become warnings", {
  expect_no_warning(warn_sampler_diagnostics(list(
    ebfmi = c(0.8, 0.9),
    num_divergent = c(0, 0),
    num_max_treedepth = c(0, 0)
  )))
  expect_snapshot(warn_sampler_diagnostics(list(
    ebfmi = c(0.2, 0.25, 0.8, NA),
    num_divergent = c(1, 0, 0, 0),
    num_max_treedepth = c(0, 3, 2, 0)
  )))
})

test_that("runstan_bayes() passes adapt_delta and max_treedepth to RStan", {
  skip_if_no_rstan_compilation()
  stan_file <- local_tiny_stan_model()
  result <- runstan_tiny_model(
    stan_file,
    'rstan',
    adapt_delta = 0.95,
    max_treedepth = 12
  )
  expect_equal(
    result$mcmcfit@stan_args[[1]]$control[c('adapt_delta', 'max_treedepth')],
    list(adapt_delta = 0.95, max_treedepth = 12)
  )
})

test_that("runstan_bayes() passes adapt_delta and max_treedepth to CmdStan", {
  skip_if_no_cmdstan()
  stan_file <- local_tiny_stan_model()
  result <- runstan_tiny_model(
    stan_file,
    'cmdstanr',
    adapt_delta = 0.95,
    max_treedepth = 12
  )
  expect_equal(
    result$mcmcfit$metadata()[c('adapt_delta', 'max_treedepth')],
    list(adapt_delta = 0.95, max_treedepth = 12)
  )
})

test_that("generated AR process-error Stan models use one-step residuals", {
  constant_model <- readLines(mm_locate_filename(
    'b_np_pc_tr_plrcko.stan'
  ))
  light_model <- readLines(mm_locate_filename(
    'b_np_pclv_tr_plrcko.stan'
  ))

  expect_gt(
    sum(grepl(
      'err_proc_acor\\[i\\] = DO_obs\\[i\\+1\\] - DO_mod\\[i\\+1\\]',
      constant_model
    )),
    0
  )
  expect_gt(
    sum(grepl(
      'err_proc_acor_phi \\* err_proc_acor\\[i-1\\]',
      constant_model
    )),
    0
  )
  expect_gt(
    sum(grepl(
      'err_proc_acor_phi \\* err_proc_acor\\[n-1,j-1\\]',
      constant_model
    )),
    0
  )
  expect_gt(
    sum(grepl(
      'err_proc_acor_light_alpha \\* light_frac\\[i\\+1\\]',
      light_model
    )),
    0
  )
  expect_gt(
    sum(grepl(
      'err_proc_acor_light_alpha \\* light_frac\\[1,j\\]',
      light_model
    )),
    0
  )
})

test_that("AR process-error sigma prior depends on the light term", {
  constant_model <- readLines(mm_locate_filename('b_np_pc_tr_plrcko.stan'))
  light_model <- readLines(mm_locate_filename('b_np_pclv_tr_plrcko.stan'))
  prior <- 'err_proc_acor_sigma_scaled ~ '

  expect_match(constant_model, paste0(prior, 'cauchy\\(0, 1\\)'), all = FALSE)
  expect_match(light_model, paste0(prior, 'normal\\(0, 1\\)'), all = FALSE)
})

test_that("trapezoid models without observation error solve each step for the next DO", {
  ko_model <- readLines(mm_locate_filename('b_Kn_pi_tr_plrcko.stan'))
  km_model <- readLines(mm_locate_filename('b_Kn_pi_tr_plrckm.stan'))
  acor_model <- readLines(mm_locate_filename('b_Kn_pclv_tr_plrcko.stan'))
  implicit_step <- '(2.0 - KO2_inst[i] * timestep) ./ (2.0 + KO2_inst[i+1] * timestep)'
  implicit_sigma <- '(timestep / (2.0 + KO2_inst[i+1,j] * timestep))'

  for (model in list(ko_model, acor_model)) {
    expect_match(model, 'DO_obs[i] .*', fixed = TRUE, all = FALSE)
    expect_match(model, implicit_step, fixed = TRUE, all = FALSE)
    expect_no_match(model, 'KO2_inst[i+1] .* DO_obs[i+1]', fixed = TRUE)
  }
  expect_match(ko_model, implicit_sigma, fixed = TRUE, all = FALSE)
  expect_match(
    km_model,
    '(2.0 * DO_obs[i] - KO2_inst[i] .* DO_mod_partial[i] * timestep) ./',
    fixed = TRUE,
    all = FALSE
  )
  expect_match(km_model, implicit_sigma, fixed = TRUE, all = FALSE)
})

test_that("trapezoid models with observation error and observed deficits add the step Jacobian", {
  jacobian <- 'target += log1p(KO2_inst[i+1] * timestep / 2.0);'
  for (name in c(
    'b_Kn_oi_tr_plrcko.stan',
    'b_Kn_oipi_tr_plrcko.stan',
    'b_Kn_oipp_tr_plrcko.stan',
    'b_Kn_oipipp_tr_plrcko.stan'
  )) {
    expect_match(
      readLines(mm_locate_filename(name)),
      jacobian,
      fixed = TRUE,
      all = FALSE
    )
  }
  for (name in c(
    'b_Kn_oi_tr_plrckm.stan',
    'b_Kn_oipi_eu_plrcko.stan',
    'b_Kn_pi_tr_plrcko.stan'
  )) {
    expect_no_match(readLines(mm_locate_filename(name)), jacobian, fixed = TRUE)
  }
})

# # NB: these lines work within testthat() calls:
# skip()
# skip_on_cran()
# skip_on_travis()
# skip_on_appveyor()
# skip_if_not_installed('deSolve')

manual_test4 <- function() {
  library(streamMetabolizer)
  library(testthat)
  library(dplyr)
  library(tidyr)
  library(gridExtra)
  library(ggplot2)
  source('tests/testthat/helper-rmse_DO.R')

  # test data
  dat <- data_metab('1', res = '30')

  # create a list of all models to run
  opts <- expand.grid(
    type = 'bayes',
    pool_K600 = 'none', #c('none','normal','linear','binned'),
    err_obs_iid = c(TRUE, FALSE),
    err_proc_acor = FALSE, #c(FALSE, TRUE),
    err_proc_iid = c(FALSE, TRUE),
    ode_method = c('trapezoid', 'euler'),
    GPP_fun = 'linlight',
    ER_fun = 'constant',
    deficit_src = c('DO_mod', 'DO_obs'),
    engine = 'stan',
    check_validity = FALSE,
    stringsAsFactors = FALSE
  )
  stanfiles <- opts |>
    rowwise() |>
    reframe(model_name = do.call(mm_name, as.list(pick(everything())))) |>
    pull(model_name) |>
    sort() |>
    (\(x) x[!grepl('__', x)])() |>
    (\(x) x[x %in% mm_valid_names('bayes')])()
  stanfiles

  mms <- lapply(setNames(nm = stanfiles[7]), function(sf) {
    message(sf)
    sp <- revise(
      specs(sf, burnin_steps = 100, saved_steps = 50),
      params_out = union(params_out, c('err_obs_iid', 'err_proc_iid'))
    )
    metab(sp, dat)
  })

  bind_rows(lapply(mms, get_params))
  sapply(mms, get_fitting_time)

  bind_rows(lapply(mms, function(mm) {
    get_params(mm) |>
      mutate(model = get_specs(mm)$model_name) |>
      select(model, everything()) |>
      bind_cols(select(get_fit(mm)$daily, ends_with('Rhat')))
  }))

  # if models were run on a cluster, pull and query them here. get in the right directory.
  mm_files <- dir(
    path = '../metab_tests/explore/007_stan_tests/',
    pattern = '16.*',
    full.names = TRUE
  )
  mm_run <- substring(gsub('\\.Rds', '.stan', basename(mm_files)), 8)
  mm_unrun <- sort(setdiff(stanfiles, mm_run))
  mms <- lapply(mm_files, readRDS)
  mm_failures <- mm_run[sapply(mms, \(mm) is.null(get_mcmc(mm)))]
  setdiff(mm_run, mm_failures)

  library(gridExtra)
  do.call(
    grid.arrange,
    c(
      lapply(mms[c(1, 4, 2, 3)], function(mm) {
        plot_DO_preds(mm) + ggtitle(mm@specs$model_name)
      }),
      list(nrow = 2, ncol = 2)
    )
  )
  do.call(
    grid.arrange,
    c(
      lapply(mms[c(1, 4, 2, 3)], function(mm) {
        plot_metab_preds(mm) + ggtitle(mm@specs$model_name)
      }),
      list(nrow = 2, ncol = 2)
    )
  )
  do.call(
    grid.arrange,
    c(
      lapply(mms[c(1, 5, 9, 2, 6, 10, 3, 7, 11, 4, 8, 12)], function(mm) {
        plot_DO_preds(mm) + ggtitle(mm@specs$model_name)
      }),
      list(nrow = 4, ncol = 3)
    )
  )
  do.call(
    grid.arrange,
    c(
      lapply(mms[c(1, 5, 9, 2, 6, 10, 3, 7, 11, 4, 8, 12)], function(mm) {
        traceplot(get_mcmc(mm), 'K600_daily_mu') + ggtitle(mm@specs$model_name)
      }),
      list(nrow = 4, ncol = 3)
    )
  )
}

manual_test1 <- function() {
  library(streamMetabolizer)
  library(testthat)
  library(dplyr)
  source('tests/testthat/helper-rmse_DO.R')

  manual_test_that("lots of bayesian models available", {
    expect_lt(42, length(mm_valid_names('bayes')))
  })

  manual_test_that("simple bayesian models run and implement the interface", {
    # simple test data (except for being light saturating)
    dat <- data_metab('1', res = '30')

    # 1-core model
    mm <- mm_name('bayes', err_proc_acor = FALSE, err_proc_iid = FALSE) |>
      specs(
        n_chains = 1,
        n_cores = 1,
        burnin_steps = 300,
        saved_steps = 100
      ) |>
      metab(data = dat)

    # run the model through its interface paces
    expect_length(
      grep(
        "SAMPLING FOR MODEL 'b_np_oi_tr_plrckm' NOW",
        get_log(mm)$MCMC_All_Days
      ),
      1
    )
    expect_lt(get_fitting_time(mm)['elapsed'], 120)
    expect_lt(rmse_DO(predict_DO(mm)), 0.2)
    plot_metab_preds(mm)
    plot_DO_preds(mm)
    rstan::traceplot(get_mcmc(mm), pars = 'GPP_daily')

    # 4-core model
    mm <- mm_name('bayes', err_proc_acor = FALSE, err_proc_iid = FALSE) |>
      specs(
        n_chains = 2,
        n_cores = 4,
        burnin_steps = 300,
        saved_steps = 100
      ) |>
      metab(data = dat)

    # run the model through its interface paces
    # rstan does not return the output of parallel chains, so count the chains
    # in the fit instead of in the log
    expect_equal(get_mcmc(mm)@sim$chains, 2)
    expect_lt(get_fitting_time(mm)['elapsed'], 120)
    expect_lt(rmse_DO(predict_DO(mm)), 0.2)
    plot_metab_preds(mm)
    plot_DO_preds(mm)
    rstan::traceplot(get_mcmc(mm), pars = 'GPP_daily')
  })

  sp <- function() {
    specs(
      mm_name('bayes', err_proc_iid = FALSE),
      n_cores = 3,
      n_chains = 3,
      burnin_steps = 300,
      saved_steps = 200,
      verbose = FALSE
    )
  }

  manual_test_that("error and warning messages are printed with the mm object if present", {
    dat <- data_metab('1', res = '30', flaws = c('missing start'))
    expect_output(print(metab(sp(), dat)), "data don't start when expected")

    dat <- data_metab('3', res = '30', flaws = c('missing middle'))
    expect_equal(
      get_params(metab(sp(), dat))$errors,
      c('', 'uneven timesteps', '')
    )
  })
}

manual_test2 <- function() {
  library(streamMetabolizer)
  library(testthat)
  library(dplyr)
  source('tests/testthat/helper-rmse_DO.R')

  # Make sure many combinations of models run
  dat <- data_metab('1', '30')

  mm <- metab(
    revise(
      specs("b_np_oi_tr_plrckm.stan"),
      params_out = c(params_out, 'DO_mod')
    ),
    dat
  )
  mm <- metab(
    revise(
      specs("b_np_oi_tr_plrcko.stan"),
      params_out = c(params_out, 'DO_mod')
    ),
    dat
  )
}

manual_test3 <- function() {
  # as of 9/15/2016, the 'old' models are actually the newest, having been
  # rewritten since these tests

  library(streamMetabolizer)
  library(dplyr)
  # faster stan Kl_pcpi_ko model?
  dat <- mutate(data_metab('10', res = '10'), discharge = 3)
  sp <- specs(
    "b_Kl_pcpi_tr_plrcko.stan",
    n_chains = 3,
    n_cores = 3,
    burnin_steps = 300,
    saved_steps = 100,
    keep_mcmcs = TRUE
  )
  mm_old <- metab(specs = sp, data = dat) # used to be wronger. 20 sec
  get_fitting_time(mm_old)
  plot_metab_preds(mm_old)
  plot_DO_preds(mm_old)
  pairs(
    get_mcmc(mm_old),
    pars = c("GPP_daily[7]", "ER_daily[7]", "K600_daily[7]")
  )
  sp <- specs(
    "b_Kl_pcpi_tr_plrcko.stan",
    n_chains = 3,
    n_cores = 3,
    burnin_steps = 300,
    saved_steps = 100,
    keep_mcmcs = TRUE,
    K600_daily_beta_mu = c(intercept = 1, slope = 2.3),
    K600_daily_beta_sigma = c(intercept = 0.3, slope = 0.3)
  ) |>
    revise(
      model_name = 'inst/models/b_Kl_pcpi_pm_plrcko_sfs2loglog.stan',
      K600_daily_sigma_rate = 2,
      err_proc_acor_phi_shape = 1,
      err_proc_acor_phi_rate = 50000,
      err_proc_acor_sigma_rate = 0.001,
      err_proc_iid_sigma_rate = 0.02,
      params_in = c(
        'GPP_daily_mu',
        'GPP_daily_sigma',
        'ER_daily_mu',
        'ER_daily_sigma',
        'K600_daily_beta_mu',
        'K600_daily_beta_sigma',
        'K600_daily_sigma_rate',
        'err_proc_acor_phi_shape',
        'err_proc_acor_phi_rate',
        'err_proc_acor_sigma_rate',
        'err_proc_iid_sigma_rate'
      )
    )
  mm_new <- metab(specs = sp, data = dat) # 1:54, 1:51 with default K600_daily_beta_mu and _sigma. 0:40 with better ones
  get_fitting_time(mm_new)
  predict_metab(mm_new)
  plot_metab_preds(mm_new)
  plot_DO_preds(mm_new)
  traceplot(
    get_mcmc(mm_new),
    pars = c(
      "GPP_daily[2]",
      "ER_daily[2]",
      "K600_daily[2]",
      "GPP_daily[7]",
      "ER_daily[7]",
      "K600_daily[7]"
    )
  )
  traceplot(
    get_mcmc(mm_new),
    pars = c("err_proc_acor_phi", "err_proc_acor_sigma", "err_proc_iid_sigma")
  )
  traceplot(get_mcmc(mm_new), pars = c("K600_daily_beta", "K600_daily_sigma"))
  pairs(
    get_mcmc(mm_new),
    pars = c("GPP_daily[7]", "ER_daily[7]", "K600_daily[7]")
  )
  pairs(
    get_mcmc(mm_new),
    pars = c("GPP_daily[2]", "ER_daily[2]", "K600_daily[2]")
  )
  pairs(
    get_mcmc(mm_new),
    pars = c("err_proc_acor_phi", "err_proc_acor_sigma", "err_proc_iid_sigma")
  )

  # faster oipi_km model (state space)
  dat <- mutate(data_metab('10', res = '10'), discharge = 3)
  sp <- specs(
    "b_Kl_oipi_tr_plrckm.stan",
    n_chains = 3,
    n_cores = 3,
    burnin_steps = 300,
    saved_steps = 100,
    keep_mcmcs = TRUE
  )
  sp <- sp |>
    revise(params_out = sp$params_out[-which(sp$params_out == 'err_proc_iid')])
  mm_old <- metab(specs = sp, data = dat) # 0:18 but magnitudes are all off by about 10 or 15
  sp <- specs(
    "b_Kl_oipi_tr_plrckm.stan",
    n_chains = 3,
    n_cores = 3,
    burnin_steps = 300,
    saved_steps = 100,
    keep_mcmcs = TRUE,
    keep_mcmc_data = TRUE,
    K600_daily_beta_mu = c(intercept = 1, slope = 2.3),
    K600_daily_beta_sigma = c(intercept = 0.3, slope = 0.3)
  ) |>
    revise(
      model_name = 'inst/models/b_Kl_oipi_pm_plrckm_sfs2loglog.stan',
      K600_daily_sigma_rate = 0.2,
      err_obs_iid_sigma_rate = 0.05,
      err_proc_iid_sigma_rate = 0.01,
      params_in = c(
        'GPP_daily_mu',
        'GPP_daily_sigma',
        'ER_daily_mu',
        'ER_daily_sigma',
        'K600_daily_beta_mu',
        'K600_daily_beta_sigma',
        'K600_daily_sigma_rate',
        'err_obs_iid_sigma_rate',
        'err_proc_iid_sigma_rate'
      ),
      params_out = setdiff(params_out, 'err_proc_iid')
    ) # a little faster f run without 'err_proc_iid' in params_out (but just 1 Mb)
  mm_new <- metab(specs = sp, data = dat) # 2:37
  predict_metab(mm_new)
  plot_metab_preds(mm_new)
  plot_DO_preds(mm_new)
  traceplot(
    get_mcmc(mm_new),
    pars = c(
      "GPP_daily[2]",
      "ER_daily[2]",
      "K600_daily[2]",
      "GPP_daily[7]",
      "ER_daily[7]",
      "K600_daily[7]"
    )
  )
  traceplot(
    get_mcmc(mm_new),
    pars = c(
      "K600_daily_beta",
      "K600_daily_sigma",
      "err_obs_iid_sigma",
      "err_proc_iid_sigma"
    ),
    inc_warmup = TRUE
  )
  pairs(
    get_mcmc(mm_new),
    pars = c("GPP_daily[7]", "ER_daily[7]", "K600_daily[7]")
  )
  pairs(
    get_mcmc(mm_new),
    pars = c("GPP_daily[2]", "ER_daily[2]", "K600_daily[2]")
  )
  pairs(get_mcmc(mm_new), pars = c("err_proc_iid_sigma", "err_obs_iid_sigma"))
  # now with bob's reworking
  sp <- specs(
    "b_Kl_oipi_tr_plrckm.stan",
    n_chains = 3,
    n_cores = 3,
    burnin_steps = 300,
    saved_steps = 100,
    keep_mcmcs = TRUE,
    keep_mcmc_data = TRUE,
    K600_daily_beta_mu = c(intercept = 1, slope = 2.3),
    K600_daily_beta_sigma = c(intercept = 0.3, slope = 0.3)
  ) |>
    revise(
      model_name = 'inst/models/b_Kl_oipi_pm_plrckm_sfs3loglog.stan',
      K600_daily_sigma_rate = 0.2,
      err_obs_iid_sigma_rate = 0.05,
      err_proc_iid_sigma_rate = 0.01,
      params_in = c(
        'GPP_daily_mu',
        'GPP_daily_sigma',
        'ER_daily_mu',
        'ER_daily_sigma',
        'K600_daily_beta_mu',
        'K600_daily_beta_sigma',
        'K600_daily_sigma_rate',
        'err_obs_iid_sigma_rate',
        'err_proc_iid_sigma_rate'
      ),
      params_out = setdiff(params_out, 'err_proc_iid')
    )
  mm_new2 <- metab(specs = sp, data = dat) # 17, 20, 30 seconds for 300/100 steps, or 1:21 min for 500/500
  get_log(mm_new2)
  predict_metab(mm_new2)
  plot_metab_preds(mm_new2)
  plot_DO_preds(mm_new2)
  traceplot(
    get_mcmc(mm_new2),
    pars = c(
      "GPP_daily[2]",
      "ER_daily[2]",
      "K600_daily[2]",
      "GPP_daily[7]",
      "ER_daily[7]",
      "K600_daily[7]"
    ),
    inc_warmup = FALSE
  )
  traceplot(
    get_mcmc(mm_new2),
    pars = c("K600_daily_beta", "K600_daily_sigma"),
    inc_warmup = FALSE
  )
  pairs(
    get_mcmc(mm_new2),
    pars = c("GPP_daily[7]", "ER_daily[7]", "K600_daily[7]")
  )
  pairs(
    get_mcmc(mm_new2),
    pars = c("GPP_daily[2]", "ER_daily[2]", "K600_daily[2]")
  )
  pairs(get_mcmc(mm_new2), pars = c("err_obs_iid_sigma", "err_proc_iid_sigma"))

  # compare to process error model
  dat <- mutate(data_metab('10', res = '10'), discharge = 3)
  sp <- specs(
    "b_Kl_pi_tr_plrcko.stan",
    n_chains = 3,
    n_cores = 3,
    burnin_steps = 200,
    saved_steps = 100,
    keep_mcmcs = TRUE
  )
  mm_old_cim <- metab(specs = sp, data = dat) # 11 seconds for 200/100
  get_fit(mm_old_cim)$daily |> select(ends_with('Rhat'))
  predict_metab(mm_old_cim)
  plot_metab_preds(mm_old_cim)
  plot_DO_preds(mm_old_cim)
  traceplot(
    get_mcmc(mm_old_cim),
    pars = c(
      "GPP_daily[2]",
      "ER_daily[2]",
      "K600_daily[2]",
      "GPP_daily[7]",
      "ER_daily[7]",
      "K600_daily[7]"
    )
  )
  traceplot(get_mcmc(mm_old_cim), pars = c("err_proc_iid_sigma"))
  traceplot(
    get_mcmc(mm_old_cim),
    pars = c("K600_daily_beta", "K600_daily_sigma")
  )
  pairs(
    get_mcmc(mm_old_cim),
    pars = c("GPP_daily[7]", "ER_daily[7]", "K600_daily[7]")
  )
  pairs(
    get_mcmc(mm_old_cim),
    pars = c("GPP_daily[2]", "ER_daily[2]", "K600_daily[2]")
  )
  sp <- specs(
    "b_Kl_pi_pm_plrcko_sfs.stan",
    n_chains = 3,
    n_cores = 3,
    burnin_steps = 200,
    saved_steps = 100,
    keep_mcmcs = TRUE,
    keep_mcmc_data = FALSE,
    K600_daily_beta_mu = c(intercept = 1, slope = 2.3),
    K600_daily_beta_sigma = c(intercept = 0.3, slope = 0.3)
  ) |>
    revise(
      K600_daily_sigma_rate = 1,
      err_proc_iid_sigma_rate = 0.03,
      params_in = c(
        'GPP_daily_mu',
        'GPP_daily_sigma',
        'ER_daily_mu',
        'ER_daily_sigma',
        'K600_daily_beta_mu',
        'K600_daily_beta_sigma',
        'K600_daily_sigma_rate',
        'err_proc_iid_sigma_rate'
      ),
      delete = c('K600_daily_sigma_scale', 'err_proc_iid_sigma_scale')
    )
  mm_new <- metab(specs = sp, data = dat) # 8-12 sec for 200/100
  plot_metab_preds(mm_new)
  plot_DO_preds(mm_new)
  traceplot(
    get_mcmc(mm_new),
    pars = c(
      "GPP_daily[2]",
      "ER_daily[2]",
      "K600_daily[2]",
      "GPP_daily[7]",
      "ER_daily[7]",
      "K600_daily[7]"
    )
  )

  # faster stan oi model
  dat <- data_metab('10', res = '10')
  sp <- specs(
    'b_np_oi_pm_plrckm.stan',
    n_chains = 3,
    n_cores = 3,
    burnin_steps = 300,
    saved_steps = 100,
    verbose = FALSE,
    keep_mcmcs = TRUE,
    GPP_daily_sigma = 4,
    ER_daily_sigma = 4,
    K600_daily_sigma = 4
  )
  mm_slow <- metab(specs = sp, data = dat) # 9 sec
  # SFS version
  mm_fast <- sp |>
    revise(
      err_obs_iid_sigma_rate = 0.2,
      model_name = 'b_np_oi_pm_plrckm_faster.stan',
      delete = c('err_obs_iid_sigma_scale'),
      params_in = setdiff(
        c(params_in, 'err_obs_iid_sigma_rate'),
        c('err_obs_iid_sigma_scale')
      )
    ) |>
    metab(data = dat) # 51 sec w/ new compilation, 16-17 sec w/ err_obs_sigma_rate at 0.2 or 2 or 0.02
  mm <- mm_fast
  get_fitting_time(mm)
  plot_DO_preds(predict_DO(mm))
  plot_metab_preds(predict_metab(mm))
  select(get_fit(mm)$daily, date, ends_with('Rhat')) # 400 iterations is enough!
  traceplot(
    get_mcmc(mm),
    pars = c(
      'GPP_daily[6]',
      'ER_daily[6]',
      'K600_daily[6]',
      'err_obs_iid_sigma'
    ),
    inc_warmup = TRUE
  )

  # faster stan Kl model?
  dat <- mutate(data_metab('10', res = '10'), discharge = 3)
  sp <- specs(
    "b_Kl_oi_tr_plrckm.stan",
    n_chains = 3,
    n_cores = 3,
    burnin_steps = 300,
    saved_steps = 100,
    verbose = FALSE,
    keep_mcmcs = TRUE
  )
  mm_old <- metab(
    specs = revise(sp, model_name = 'inst/models/b_Kl_oi_tr_plrckm.stan'),
    data = dat
  ) # 20 sec - baseline after june 2016 speed-ups
  sp2 <- sp |>
    revise(
      params_in = c(
        'GPP_daily_mu',
        'GPP_daily_sigma',
        'ER_daily_mu',
        'ER_daily_sigma',
        'K600_daily_beta_mu',
        'K600_daily_beta_sigma',
        'K600_daily_sigma_rate',
        'err_obs_iid_sigma_rate'
      ),
      K600_daily_beta_mu = c(intercept = 1, slope = 2.3),
      K600_daily_beta_sigma = c(intercept = 0.3, slope = 0.3),
      K600_daily_sigma_rate = 1,
      err_obs_iid_sigma_rate = 0.1,
      delete = c(
        "K600_daily_sigma_location",
        "K600_daily_sigma_scale",
        "err_obs_iid_sigma_scale"
      )
    )
  sp3 <- sp2 |>
    revise(
      K600_daily_beta_mu = c(intercept = 10, slope = 3),
      K600_daily_beta_sigma = c(intercept = 8, slope = 2)
    )
  mm_new2linlog <- metab(
    revise(sp2, model_name = 'inst/models/b_Kl_oi_pm_plrckm_sfs2linlog.stan'),
    data = dat
  ) # 18 sec
  mm_new2loglog <- metab(
    revise(sp2, model_name = 'inst/models/b_Kl_oi_pm_plrckm_sfs2loglog.stan'),
    data = dat
  ) # 18 sec
  mm_new3linlog <- metab(
    revise(sp3, model_name = 'inst/models/b_Kl_oi_pm_plrckm_sfs2linlog.stan'),
    data = dat
  ) # 21 sec
  mm_new3loglog <- metab(
    revise(sp3, model_name = 'inst/models/b_Kl_oi_pm_plrckm_sfs2loglog.stan'),
    data = dat
  ) # 53 sec. good priors matter!
}


# This legacy compression benchmark takes too long to run routinely. Backend-
# specific tests now verify that retained Stan fits can be saved and reloaded.
test_that("test that metab_models can be saved & reloaded (see helper-save_load.R)", {
  skip("slow legacy compression benchmark; serialization is tested by backend")

  source('tests/testthat/helper-save_load.R')

  # fit model
  dat <- data_metab('1', res = '30')
  mmb <- mm_name(
    'bayes',
    err_proc_acor = FALSE,
    err_proc_iid = FALSE,
    engine = 'stan'
  ) |>
    specs(n_chains = 1, n_cores = 1, burnin_steps = 300, saved_steps = 100) |>
    metab(data = dat)
  mm <- mmb

  # see if saveRDS with gzfile, compression=9 works well
  rdstimes <- save_load_timing(mm, reps = 1)
  expect_contains(rdstimes$typelevel[1:3], 'gz6')
  plot_save_load_timing(rdstimes)

  # save and load the mm, make sure it stays the same
  mmls <- test_save_load_recovery(mm)
  expect_equal(get_mcmc(mmls$original), get_mcmc(mmls$reloaded))
})

## Code you can run after fitting any MCMC model
useful_code <- function() {
  # when things go bad
  debug_metab <- function(specs) {
    mcmc_args <- c(
      'engine',
      'model_path',
      'params_out',
      'n_chains',
      'n_cores',
      'burnin_steps',
      'saved_steps',
      'thin_steps',
      'verbose'
    )
    specs$model_path <- system.file(
      paste0("models/", specs$model_name),
      package = "streamMetabolizer"
    )
    data_list <- streamMetabolizer:::prepdata_bayes(
      data = vfrench1day,
      data_daily = NULL,
      ply_date = "2012-08-24",
      specs = specs,
      engine = specs$engine,
      model_name = specs$model_name,
      priors = specs$priors
    )
    system.time({
      suppressWarnings(
        {
          mcmc_out <- do.call(
            streamMetabolizer:::mcmc_bayes,
            c(list(data_list = data_list, keep_mcmc = TRUE), specs[mcmc_args])
          )
        }
      )
    })
    mcmc_out
  }
  mcmc <- debug_metab(specs)

  # when things didn't break
  expect_accurate <- function(mm) {
    mfile <- mm@specs$model_name
    expect_silent(metab <- predict_metab(mm))
    expect_silent(DO_preds <- predict_DO(mm))
    expect_lt(rmse_DO(DO_preds), 0.3) #, info=mfile)
  }
  expect_s3_class(get_fitting_time(mm), "proc_time")
  expect_equal(names(mm@mcmc)[2], "2012-08-24")
  expect_accurate(mm)
  expect_equal(predict_metab(mm)$GPP.lower, get_fit(mm)$GPP_daily_2.5pct)

  # useful things to report
  plot_DO_preds(predict_DO(mm))

  ## Code you can run after fitting any Stan model
  rstan::traceplot(get_mcmc(mm)[[1]])
  rstan::traceplot(get_mcmc(mm)[[1]], inc_warmup = TRUE)
  expect_s4_class(get_mcmc(mm)[[2]], "stanfit")
  get_fit(mm)[grep("Rhat", names(get_fit(mm)))]
}

test_that("Bayesian models without valid days still report NA parameters", {
  dat <- data_metab('1', res = '30', flaws = c('missing start'))
  mm <- suppressWarnings(metab(specs(mm_name('bayes')), dat))
  params <- get_params(mm)
  expect_all_true(c(is.na(params[c('GPP.daily', 'ER.daily', 'K600.daily')])))
  expect_match(params$errors, "data don't start when expected")
})
