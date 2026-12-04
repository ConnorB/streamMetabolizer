# Helpers for comparing this fork's model outputs with upstream
# DOI-USGS/streamMetabolizer. Both packages are called streamMetabolizer, so
# upstream is installed into its own library and run in a callr subprocess.

# Resolve HEAD once per run so every comparison uses the same cached commit.
upstream_ref <- local({
  sha <- NULL
  function() {
    ref <- Sys.getenv('STREAMMETABOLIZER_UPSTREAM_REF')
    if (nzchar(ref) && ref != 'HEAD') {
      return(ref)
    }
    if (is.null(sha)) {
      testthat::skip_if(
        Sys.which('git') == '',
        'Git is required to resolve upstream HEAD'
      )
      result <- suppressWarnings(system2(
        'git',
        c(
          'ls-remote',
          'https://github.com/DOI-USGS/streamMetabolizer.git',
          'HEAD'
        ),
        stdout = TRUE,
        stderr = FALSE,
        timeout = 30
      ))
      sha <<- substr(grep('^[0-9a-f]{40}\tHEAD$', result, value = TRUE), 1, 40)
    }
    testthat::skip_if(
      length(sha) != 1L,
      'Could not resolve upstream HEAD on GitHub'
    )
    sha
  }
})

upstream_lib <- function(ref = upstream_ref()) {
  file.path(
    tools::R_user_dir('streamMetabolizer', 'cache'),
    paste0('upstream-', substr(ref, 1, 12))
  )
}

# Installs upstream (and its GitHub-only dependency unitted) into
# upstream_lib() on first use. Returns the library path, or an error condition
# if the install failed.
upstream_install <- function(ref = upstream_ref()) {
  lib <- upstream_lib(ref)
  if (file.exists(file.path(lib, 'streamMetabolizer', 'DESCRIPTION'))) {
    return(lib)
  }
  dir.create(lib, recursive = TRUE, showWarnings = FALSE)
  tryCatch(
    {
      callr::r(
        function(lib, ref) {
          pak::pkg_install(
            c(
              'appling/unitted',
              paste0('DOI-USGS/streamMetabolizer@', ref)
            ),
            lib = lib,
            upgrade = FALSE,
            ask = FALSE
          )
        },
        args = list(lib = lib, ref = ref),
        libpath = c(lib, .libPaths())
      )
      lib
    },
    error = function(e) {
      unlink(lib, recursive = TRUE)
      e
    }
  )
}

skip_if_no_upstream <- function() {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed('callr')
  testthat::skip_if_not_installed('pak')
  testthat::skip_if(
    nzchar(Sys.getenv('STREAMMETABOLIZER_SKIP_UPSTREAM')),
    'STREAMMETABOLIZER_SKIP_UPSTREAM is set'
  )
  lib <- upstream_install()
  if (inherits(lib, 'error')) {
    testthat::skip(paste(
      'Could not install upstream streamMetabolizer:',
      conditionMessage(lib)
    ))
  }
  invisible(lib)
}

# Runs fun(...) in a subprocess that loads upstream streamMetabolizer and
# returns the result.
run_upstream <- function(fun, args = list()) {
  process <- run_upstream_bg(fun, args)
  process$wait()
  process$get_result()
}

# Starts fun(...) in a background upstream subprocess; call $get_result() on
# the returned process to wait for it.
run_upstream_bg <- function(fun, args = list()) {
  callr::r_bg(
    function(fun, args) {
      suppressPackageStartupMessages(library(streamMetabolizer))
      do.call(fun, args)
    },
    args = list(fun = fun, args = args),
    libpath = c(upstream_lib(), .libPaths())
  )
}

# Runs fun(...) against this fork, in the current session.
run_fork <- function(fun, args = list()) {
  environment(fun) <- asNamespace('streamMetabolizer')
  do.call(fun, args)
}

# A small subset of `model_names` in which every value of every name feature
# (ODE method, error structure, GPP function, ...) appears at least once.
covering_subset <- function(model_names) {
  features <- streamMetabolizer::mm_parse_name(model_names)
  pairs <- lapply(seq_along(model_names), function(i) {
    paste(names(features), vapply(features[i, ], as.character, ''), sep = '=')
  })
  uncovered <- unique(unlist(pairs))
  chosen <- integer()
  while (length(uncovered) > 0) {
    gain <- vapply(pairs, \(p) sum(p %in% uncovered), integer(1))
    best <- which.max(gain)
    chosen <- c(chosen, best)
    uncovered <- setdiff(uncovered, pairs[[best]])
  }
  model_names[sort(chosen)]
}

# Fits each model named in `model_names` and returns the outputs to compare.
# Written to run unchanged in either package, so it only uses functions both
# export and strips units and classes before returning.
fit_model_outputs <- function(
  model_names,
  data,
  data_daily = NULL,
  specs_args = list(),
  seed = 1
) {
  plain <- function(x) {
    if (is.null(x) || identical(x, 'error')) {
      return(x)
    }
    if (inherits(x, 'unitted')) {
      x <- unitted::v(x)
    }
    x <- as.data.frame(x)
    x[setdiff(names(x), c('warnings', 'errors', 'msgs.fit'))]
  }
  # an output that errors is recorded as the string 'error', so a call that
  # fails on one side but not the other shows up as a mismatch. Messages
  # aren't compared because this fork rewrote them with cli.
  quiet <- function(expr) {
    # the output sink also swallows deSolve's console warnings
    withr::with_output_sink(
      nullfile(),
      tryCatch(
        suppressWarnings(suppressMessages(expr)),
        error = function(e) 'error'
      )
    )
  }
  outputs <- lapply(model_names, function(model_name) {
    set.seed(seed)
    mm <- quiet(metab(
      do.call(specs, c(list(model_name), specs_args)),
      data = data,
      data_daily = data_daily
    ))
    list(
      params = plain(quiet(get_params(mm))),
      metab = plain(quiet(predict_metab(mm))),
      DO = if (!startsWith(model_name, 'K_')) plain(quiet(predict_DO(mm)))
    )
  })
  names(outputs) <- model_names
  outputs
}

# Compares the numeric, date and time columns both outputs share.
expect_matches_upstream <- function(fork, upstream, tolerance = 1e-6) {
  testthat::expect_setequal(names(fork), names(upstream))
  n_compared <- 0
  for (model_name in intersect(names(fork), names(upstream))) {
    for (output in names(upstream[[model_name]])) {
      up <- upstream[[model_name]][[output]]
      fk <- fork[[model_name]][[output]]
      if (is.null(up) || is.character(up) || is.character(fk)) {
        testthat::expect_identical(
          fk,
          up,
          label = sprintf('fork %s %s', model_name, output),
          expected.label = 'upstream'
        )
        next
      }
      testthat::expect_identical(
        nrow(fk),
        nrow(up),
        label = sprintf('%s %s rows', model_name, output)
      )
      for (col in intersect(names(fk), names(up))) {
        if (is.character(up[[col]]) || is.factor(up[[col]])) {
          next
        }
        expected <- up[[col]]
        # upstream fills days it couldn't fit with logical NA; this fork uses
        # NA_real_ so the column keeps its type
        if (is.logical(expected) && all(is.na(expected))) {
          expected <- as.double(expected)
        }
        testthat::expect_equal(
          fk[[col]],
          expected,
          tolerance = tolerance,
          ignore_attr = TRUE,
          label = sprintf('fork %s %s$%s', model_name, output, col),
          expected.label = 'upstream'
        )
        n_compared <- n_compared + 1
      }
    }
  }
  invisible(n_compared)
}

# Arguments to fit_model_outputs() for the models of one type.
upstream_fit_args <- function(type, model_names) {
  switch(
    type,
    night = list(
      model_names = model_names,
      data = streamMetabolizer::data_metab('3', res = '30')
    ),
    # one day keeps the deSolve ODE methods fast enough
    mle = list(
      model_names = model_names,
      data = streamMetabolizer::data_metab('1', res = '30')
    ),
    Kmodel = {
      data_daily <- data.frame(
        date = seq(as.Date('2012-08-15'), by = 'day', length.out = 32),
        discharge.daily = exp(seq(0, 3, length.out = 32)),
        K600.daily = 30 + 4 * sin(1:32)
      )
      data_daily$K600.daily.lower <- data_daily$K600.daily - 5
      data_daily$K600.daily.upper <- data_daily$K600.daily + 6
      list(model_names = model_names, data = NULL, data_daily = data_daily)
    },
    sim = {
      data <- streamMetabolizer::data_metab('3', res = '30')
      list(
        model_names = model_names,
        data = data,
        data_daily = data.frame(
          date = as.Date(c('2012-09-18', '2012-09-19', '2012-09-20')),
          GPP.daily = 4,
          ER.daily = -3,
          K600.daily = 30,
          discharge.daily = 42
        ),
        specs_args = list(
          discharge_daily = NULL,
          K600_daily = NULL,
          GPP_daily = NULL,
          ER_daily = NULL
        )
      )
    }
  )
}

# Fits the models with both upstream and this fork and compares the outputs.
expect_models_match_upstream <- function(type, model_names) {
  args <- upstream_fit_args(type, model_names)
  # upstream fits in the background while this fork fits here
  upstream_process <- run_upstream_bg(fit_model_outputs, args)
  fork <- run_fork(fit_model_outputs, args)
  upstream_process$wait()
  upstream <- upstream_process$get_result()
  testthat::expect_gt(expect_matches_upstream(fork, upstream), 0)
}

# Fits each Bayesian model and returns, per model, a data frame with the
# posterior mean, sd and effective sample size of GPP_daily, ER_daily and
# K600_daily for each date. Written to run unchanged in either package.
fit_bayes_summaries <- function(model_names, data, data_daily, specs_args) {
  outputs <- lapply(model_names, function(model_name) {
    set.seed(1)
    mm <- withr::with_output_sink(
      nullfile(),
      suppressWarnings(suppressMessages(metab(
        do.call(specs, c(list(model_name), specs_args)),
        data = data,
        data_daily = data_daily
      )))
    )
    daily <- as.data.frame(get_fit(mm)$daily)
    cols <- grep(
      '^(GPP|ER|K600)_daily_(mean|sd|n_eff)$',
      names(daily),
      value = TRUE
    )
    daily[c('date', cols)]
  })
  names(outputs) <- model_names
  outputs
}

# Expects the posterior means of each model and date to agree within `z`
# Monte Carlo standard errors, where MCSE = sd / sqrt(n_eff).
expect_bayes_matches_upstream <- function(fork, upstream, z = 4) {
  testthat::expect_setequal(names(fork), names(upstream))
  for (model_name in intersect(names(fork), names(upstream))) {
    fk <- fork[[model_name]]
    up <- upstream[[model_name]]
    testthat::expect_identical(fk$date, up$date)
    pars <- c('GPP_daily', 'ER_daily', 'K600_daily')
    max_z <- vapply(
      pars,
      function(par) {
        mcse <- function(x) {
          x[[paste0(par, '_sd')]] / sqrt(x[[paste0(par, '_n_eff')]])
        }
        diff <- fk[[paste0(par, '_mean')]] - up[[paste0(par, '_mean')]]
        max(abs(diff) / sqrt(mcse(fk)^2 + mcse(up)^2))
      },
      numeric(1)
    )
    cat(sprintf(
      '%s: largest z = %.2f (%s)\n',
      model_name,
      max(max_z),
      pars[which.max(max_z)]
    ))
    for (par in pars) {
      testthat::expect_lte(
        max_z[[par]],
        z,
        label = sprintf('fork %s %s mean difference in MCSEs', model_name, par)
      )
    }
  }
}
