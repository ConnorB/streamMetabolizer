cmdstan_is_available <- function() {
  if (!requireNamespace('cmdstanr', quietly = TRUE)) {
    return(FALSE)
  }
  version <- tryCatch(
    cmdstanr::cmdstan_version(error_on_NA = FALSE),
    error = \(e) NULL
  )
  !is.null(version) && length(version) == 1 && !is.na(version)
}

skip_if_no_cmdstan <- function() {
  testthat::skip_if_not(cmdstan_is_available(), 'CmdStan is not configured')
}

skip_if_no_rstan <- function() {
  testthat::skip_if_not(
    rstan_is_available(),
    'RStan and its compilation dependencies are not installed'
  )
}

skip_if_no_rstan_compilation <- function() {
  testthat::skip_if_not(
    rstan_compilation_is_available(),
    paste(
      'RStan C++ compilation is unavailable or intentionally skipped',
      'on R-devel'
    )
  )
}

rstan_is_available <- function() {
  packages <- c(
    'rstan',
    'StanHeaders',
    'Rcpp',
    'RcppEigen',
    'RcppParallel',
    'BH'
  )
  all(vapply(
    packages,
    requireNamespace,
    quietly = TRUE,
    FUN.VALUE = logical(1)
  ))
}

rstan_compilation_is_available <- function(
  r_version_string = R.version.string
) {
  rstan_is_available() &&
    !grepl('Under development', r_version_string, fixed = TRUE)
}

stan_engine_for_tests <- function() {
  if (cmdstan_is_available()) {
    return('cmdstanr')
  }
  if (rstan_compilation_is_available()) {
    return('rstan')
  }
  testthat::skip(
    paste(
      'neither CmdStanR nor an RStan configuration suitable for C++',
      'compilation is available'
    )
  )
}

local_tiny_stan_model <- function(env = parent.frame()) {
  withr::local_options(
    streamMetabolizer.cmdstan_cache_dir = withr::local_tempdir(
      .local_envir = env
    ),
    streamMetabolizer.rstan_cache_dir = withr::local_tempdir(
      .local_envir = env
    ),
    .local_envir = env
  )
  stan_file <- withr::local_tempfile(fileext = '.stan', .local_envir = env)
  writeLines(
    c(
      'data { int<lower=1> d; int<lower=1> n; }',
      'parameters { real<lower=0> err_obs_iid_sigma; }',
      'model { err_obs_iid_sigma ~ normal(1, 0.1); }'
    ),
    stan_file
  )
  stan_file
}

runstan_tiny_model <- function(stan_file, stan_engine, ...) {
  suppressWarnings(runstan_bayes(
    data_list = list(d = 1L, n = 1L),
    model_path = stan_file,
    model_name = 'b_np_oi_tr_plrckm.stan',
    params_out = 'err_obs_iid_sigma',
    keep_mcmc = TRUE,
    n_chains = 1,
    n_cores = 1,
    burnin_steps = 20,
    saved_steps = 20,
    stan_engine = stan_engine,
    ...
  ))
}
