test_that("upstream HEAD resolves once and explicit refs override it", {
  withr::local_envvar(STREAMMETABOLIZER_UPSTREAM_REF = NA)
  sha <- strrep("a", 40)
  resolver <- upstream_ref
  environment(resolver) <- list2env(list(
    sha = NULL,
    Sys.which = \(x) x,
    system2 = \(...) paste0(sha, "\tHEAD")
  ))
  expect_identical(resolver(), sha)
  environment(resolver)$system2 <- \(...) stop("Unexpected second lookup")
  expect_identical(resolver(), sha)
  Sys.setenv(STREAMMETABOLIZER_UPSTREAM_REF = "v1")
  expect_identical(resolver(), "v1")
})

test_that("every upstream model name is still valid", {
  skip_if_no_upstream()
  types <- c('bayes', 'mle', 'night', 'Kmodel', 'sim')
  # upstream lists every file in its models folder as a Bayesian model name,
  # including the compiled models RStan saves there, so keep only model files
  upstream <- run_upstream(
    function(types) lapply(types, mm_valid_names),
    list(types = types)
  ) |>
    lapply(\(x) grep('[.](stan|nlm|lm|rnorm|mean|loess)$', x, value = TRUE))
  fork <- lapply(types, mm_valid_names)
  for (i in seq_along(types)) {
    expect_in(upstream[[i]], fork[[i]])
  }
})

test_that("night models match upstream", {
  skip_if_no_upstream()
  expect_models_match_upstream('night', mm_valid_names('night'))
})

test_that("Kmodel models match upstream", {
  skip_if_no_upstream()
  expect_models_match_upstream('Kmodel', mm_valid_names('Kmodel'))
})

test_that("mle models match upstream", {
  skip_if_no_upstream()
  expect_models_match_upstream('mle', covering_subset(mm_valid_names('mle')))
})

test_that("sim models match upstream", {
  skip_if_no_upstream()
  expect_models_match_upstream('sim', covering_subset(mm_valid_names('sim')))
})

# All 960 mle and sim models, which takes more than 10 minutes
manual_upstream_sweep <- function() {
  sweep_start <- proc.time()[['elapsed']]

  for (type in c('mle', 'sim')) {
    test_start <- proc.time()[['elapsed']]

    manual_test_that(paste('all', type, 'models match upstream'), {
      skip_if_no_upstream()
      expect_models_match_upstream(type, mm_valid_names(type))
    })

    elapsed <- proc.time()[['elapsed']] - test_start
    cat(sprintf('%s: %.2f min\n', type, elapsed / 60))
  }

  total <- proc.time()[['elapsed']] - sweep_start
  cat(sprintf('Total: %.2f min\n', total / 60))
}

# Representative Bayesian models, fitted with RStan by both upstream and this
# fork. Takes about 5 minutes, mostly compiling.
manual_upstream_bayes <- function() {
  start <- proc.time()[['elapsed']]

  manual_test_that("bayes models match upstream within MCMC error", {
    skip_if_no_upstream()
    skip_if_no_rstan_compilation()
    withr::local_options(
      streamMetabolizer.rstan_cache_dir = withr::local_tempdir()
    )
    data <- data_metab('3', res = '30')
    data_daily <- data.frame(
      date = as.Date(c('2012-09-18', '2012-09-19', '2012-09-20')),
      discharge.daily = c(2, 4, 8)
    )
    specs_args <- list(burnin_steps = 500, saved_steps = 500)
    groups <- list(
      'np, Kn, Kn0' = list(
        model_names = paste0(
          'b_',
          c(
            'np_oi',
            'np_pi',
            'np_oipi',
            'np_oipp',
            'Kn_oi',
            'Kn_oipi',
            'Kn0_oi'
          ),
          '_tr_plrckm.stan'
        ),
        data_daily = NULL
      ),
      'Kl, Kb' = list(
        model_names = c('b_Kl_oi_tr_plrckm.stan', 'b_Kb_oi_tr_plrckm.stan'),
        data_daily = data_daily
      )
    )

    for (group_name in names(groups)) {
      group_start <- proc.time()[['elapsed']]
      group <- groups[[group_name]]
      args <- list(
        model_names = group$model_names,
        data = data,
        data_daily = group$data_daily,
        specs_args = specs_args
      )
      upstream_process <- run_upstream_bg(fit_bayes_summaries, args)
      args$specs_args$stan_engine <- 'rstan'
      fork <- run_fork(fit_bayes_summaries, args)
      upstream_process$wait()
      expect_bayes_matches_upstream(fork, upstream_process$get_result())

      elapsed <- proc.time()[['elapsed']] - group_start
      cat(sprintf('bayes (%s): %.2f min\n', group_name, elapsed / 60))
    }
  })

  total <- proc.time()[['elapsed']] - start
  cat(sprintf('Total: %.2f min\n', total / 60))
}
