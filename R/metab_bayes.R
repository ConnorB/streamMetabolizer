#' @include metab_model-class.R
NULL

#' Fit a Bayesian metabolism model
#'
#' Fits a Bayesian model to estimate GPP and ER from input data on DO,
#' temperature, light, etc. See [mm_name()] to choose a Bayesian model
#' and [specs()] for relevant options for the `specs` argument.
#'
#' As of summer and fall 2016, a new compilation of any Stan model gives
#' deprecation warnings including `typedef 'size_type' locally defined but
#' not used [-Wunused-local-typedefs]`, `typedef 'index_range' locally
#' defined but not used [-Wunused-local-typedefs]`, `typedef 'index'
#' locally defined but not used [-Wunused-local-typedefs]`, and `'void
#' stan::math::set_zero_all_adjoints()' defined but not used
#' [-Wunused-function]`. THESE ARE OKAY. Subsequent runs of the compiled Stan
#' model will be quieter, and the model will work.
#'
#' @author Alison Appling, Bob Hall
#'
#' @inheritParams metab
#' @returns A metab_bayes object containing the fitted model. This object can be
#'   inspected with the functions in the [metab_model_interface()] and
#'   also [get_mcmc()].
#'
#' @examplesIf interactive()
#' dat <- data_metab('3', res='30')
#' # fast-ish model version, but still too slow to auto-run in examples
#' mm <- metab_bayes(data=dat,
#'   specs(mm_name('bayes', err_proc_iid=FALSE),
#'     n_cores=3, n_chains=3, burnin_steps=300, saved_steps=100))
#' mm
#' get_fitting_time(mm)
#' predict_metab(mm)
#' plot_DO_preds(predict_DO(mm))
#'
#' # error and warning messages are printed with the mm object if present
#' dat <- data_metab('3', res='30', flaws=c('missing middle'))
#' mm <- metab(specs(mm_name('bayes', err_proc_iid=FALSE),
#'   n_cores=3, n_chains=3, burnin_steps=300, saved_steps=100, verbose=FALSE),
#'   data=dat)
#' predict_metab(mm)
#'
#' # view the Stan model file as stored on your system
#' file.edit(get_specs(mm)$model_path)
#' @export
#' @family metab_model
metab_bayes <- function(
  specs = specs(mm_name('bayes')),
  data = mm_data(
    solar.time,
    DO.obs,
    DO.sat,
    depth,
    temp.water,
    light,
    discharge,
    optional = 'discharge'
  ),
  data_daily = mm_data(date, discharge.daily, optional = 'all'),
  info = NULL
) {
  if (missing(specs)) {
    # if specs is left to the default, it gets confused about whether specs() is
    # the argument or the function. tell it which:
    specs <- streamMetabolizer::specs(mm_name('bayes'))
  }
  fitting_time <- system.time({
    # Check data for correct column names & units
    dat_list <- mm_validate_data(
      if (missing(data)) NULL else data,
      if (missing(data_daily)) NULL else data_daily,
      "metab_bayes"
    )
    num_discharge_cols <- length(grep(
      'discharge',
      c(names(dat_list$data), names(dat_list$data_daily))
    ))
    pool_K600_type <- mm_parse_name(
      specs$model_name,
      expand = TRUE
    )$pool_K600_type
    if (
      xor(num_discharge_cols > 0, pool_K600_type %in% c('linear', 'binned'))
    ) {
      .cli_abort(
        "Discharge data must be included if and only if {.code pool_K600_type} is {.val linear} or {.val binned}."
      )
    }
    if (num_discharge_cols > 1) {
      .cli_abort(
        "Specify either {.var discharge} or {.var discharge.daily}, not both."
      )
    }

    # Handle discharge. If K600 is a hierarchical function of discharge and
    # data$discharge was given, compute daily discharge and store in data.daily
    # where it'll be accessible for the user to inspect it after model fitting
    if (
      (pool_K600_type %in% c('linear', 'binned')) &&
        ('discharge' %in% names(dat_list$data))
    ) {
      # calculate daily discharge
      dailymean <- function(
        data_ply,
        data_daily_ply,
        day_start,
        day_end,
        ply_date,
        ply_validity,
        timestep_days,
        ...
      ) {
        data.frame(
          discharge.daily = if (isTRUE(ply_validity[1])) {
            mean(data_ply$discharge)
          } else {
            NA
          }
        )
      }
      dischdaily <- mm_model_by_ply(
        model_fun = dailymean,
        data = dat_list$data,
        day_start = specs$day_start,
        day_end = specs$day_end,
        day_tests = specs$day_tests,
        required_timestep = specs$required_timestep
      )

      # merge with any existing dat_list$data_daily
      if (is.null(dat_list$data_daily)) {
        dat_list$data_daily <- dischdaily
      } else {
        dat_list$data_daily <- full_join(
          dat_list$data_daily,
          dischdaily,
          by = join_by(date)
        )
      }
    }
    # If we have discharge.daily, then we need logged discharge.daily. compute
    # and store it now
    if ('discharge.daily' %in% names(dat_list$data_daily)) {
      dat_list$data_daily$lnQ.daily <- log(dat_list$data_daily$discharge.daily)
    }
    # If we need discharge bins, compute & store those now, as well
    if (pool_K600_type %in% c('binned')) {
      # linear interpolation from node to node, horizontal at the edges
      bounds <- c(-Inf, specs$K600_lnQ_nodes_centers, Inf)
      cuts <- cut(
        dat_list$data_daily$lnQ.daily,
        breaks = bounds,
        ordered_result = TRUE
      )
      widths <- diff(bounds)[cuts]
      bins <- rbind(
        pmax(1, as.numeric(cuts) - 1),
        pmin(length(specs$K600_lnQ_nodes_centers), as.numeric(cuts))
      )
      weights <- ifelse(
        is.infinite(widths),
        1,
        (bounds[as.numeric(cuts) + 1] - dat_list$data_daily$lnQ.daily) / widths
      )

      # package info so it gets passed to specs
      dat_list$data_daily <- mutate(
        dat_list$data_daily,
        lnQ.bin1 = bins[1, ],
        lnQ.bin2 = bins[2, ],
        lnQ.bin1.weight = weights,
        lnQ.bin2.weight = 1 - weights
      )
    }

    data <- dat_list$data
    data_daily <- dat_list$data_daily

    # Check and parse model file path
    specs$model_path <- mm_locate_filename(
      specs$model_name,
      stan_engine = specs$stan_engine
    )

    # check the format of keep_mcmcs (more checks, below, are split_dates-specific)
    if (is.logical(specs$keep_mcmcs)) {
      if (length(specs$keep_mcmcs) != 1) {
        .cli_abort("Logical {.code specs$keep_mcmcs} must have length 1.")
      }
    } else if (!specs$split_dates) {
      .cli_abort(
        "{.code specs$keep_mcmcs} must be a single logical value when {.code specs$split_dates} is {.val FALSE}."
      )
    }
    if (is.logical(specs$keep_mcmc_data)) {
      if (length(specs$keep_mcmc_data) != 1) {
        .cli_abort("Logical {.code specs$keep_mcmc_data} must have length 1.")
      }
    } else if (!specs$split_dates) {
      .cli_abort(
        "{.code specs$keep_mcmc_data} must be a single logical value when {.code specs$split_dates} is {.val FALSE}."
      )
    }

    # model the data. create outputs bayes_all (a data.frame) and bayes_mcmc (an
    # MCMC object from Stan)
    if (specs$split_dates) {
      if (!is.logical(specs$keep_mcmcs)) {
        specs$keep_mcmcs <- as.Date(specs$keep_mcmcs)
      }
      if (!is.logical(specs$keep_mcmc_data)) {
        specs$keep_mcmc_data <- as.Date(specs$keep_mcmc_data)
      }
      # one day at a time, splitting into overlapping ~24-hr 'plys' for each date
      bayes_daily <- mm_model_by_ply(
        bayes_1ply,
        data = data,
        data_daily = data_daily, # for mm_model_by_ply
        day_start = specs$day_start,
        day_end = specs$day_end,
        day_tests = specs$day_tests,
        required_timestep = specs$required_timestep, # for mm_model_by_ply
        specs = specs
      ) # for bayes_1ply
      # if we saved the modeling object(s) in the df, pull them out now
      extract_object_list <- function(col) {
        # has side effects on bayes_daily!
        if (col %in% names(bayes_daily)) {
          val <- bayes_daily[[col]]
          names(val) <- bayes_daily$date
          bayes_daily[[col]] <<- NULL
          val
        } else {
          NULL
        }
      }
      . <- '.dplyr.var'
      compile_log <- extract_object_list('compile_log') |>
        (\(x) x[!vapply(x, is.null, logical(1))])() |>
        (\(x) if (!is.null(x)) setNames(x, 'Compilation') else x)()
      log <- extract_object_list('log') |>
        (\(x) setNames(x, paste0('MCMC_', names(x))))()
      bayes_log <- c(compile_log, log)
      bayes_compile_time <- bayes_all_list[['compile_time']]
      bayes_mcmc <- extract_object_list('mcmcfit')
      bayes_mcmc_data <- extract_object_list('mcmc_data')
      bayes_all <- list(daily = bayes_daily)
      if (
        nrow(bayes_all$daily) == 0 || length(which(bayes_daily$valid_day)) == 0
      ) {
        bayes_all$errors <- c(bayes_all$errors, "no valid days of data")
      }
    } else if (!specs$split_dates) {
      # all days at a time, after first filtering out bad days
      filtered <- mm_filter_valid_days(
        data,
        data_daily,
        day_start = specs$day_start,
        day_end = specs$day_end,
        day_tests = specs$day_tests,
        required_timestep = specs$required_timestep
      )
      if (
        length(unique(filtered$data$date)) > 1 &&
          (specs$day_end - specs$day_start) > 24
      ) {
        .cli_warn(
          "For multi-day models, {.code day_end - day_start} should not exceed 24 hours."
        )
      }
      bayes_all_list <- bayes_allply(
        data_all = filtered$data,
        data_daily_all = filtered$data_daily,
        removed = filtered$removed,
        specs = specs
      )
      # if we saved the modeling object(s) in the list, pull them out now
      . <- '.dplyr.var'
      bayes_log <- bayes_all_list[c('compile_log', 'log')] |>
        setNames(c('Compilation', 'MCMC_All_Days')) |>
        (\(x) x[!vapply(x, is.null, logical(1))])()
      bayes_compile_time <- bayes_all_list[['compile_time']]
      bayes_mcmc <- bayes_all_list$mcmcfit
      bayes_mcmc_data <- bayes_all_list$mcmc_data
      # now a list of dfs, log, warnings, and errors
      bayes_all <- bayes_all_list[
        !(names(bayes_all_list) %in%
          c('compile_log', 'compile_time', 'log', 'mcmcfit', 'mcmc_data'))
      ]
    }
  })

  # Package and return results
  mm <- metab_model(
    model_class = "metab_bayes",
    info = info,
    fit = bayes_all,
    log = bayes_log,
    mcmc = bayes_mcmc,
    mcmc_data = bayes_mcmc_data,
    fitting_time = fitting_time - bayes_compile_time,
    compile_time = bayes_compile_time,
    specs = specs,
    data = dat_list$data, # keep the units if given
    data_daily = dat_list$data_daily
  )

  # Update data with DO predictions
  core_cols <- grepl("^(date|GPP|ER|K600)", names(bayes_all$daily))
  success <- any(complete.cases(bayes_all$daily[core_cols])) &&
    length(bayes_all$errors) == 0 &&
    !any(bayes_all$fit$errors[bayes_all$fit$valid_day] != '')
  if (success) {
    mm@data <- predict_DO(mm)
  } else {
    failure_message <- "Modeling failed"
    if (length(bayes_all$warnings) > 0) {
      failure_message <- c(
        failure_message,
        stats::setNames(
          bayes_all$warnings,
          rep("!", length(bayes_all$warnings))
        )
      )
    }
    if (length(bayes_all$errors) > 0) {
      failure_message <- c(
        failure_message,
        stats::setNames(bayes_all$errors, rep("x", length(bayes_all$errors)))
      )
    }
    .cli_warn(failure_message)
  }

  # Return
  mm
}


#### helpers ####

#' Make daily metabolism estimates from input parameters
#'
#' Called from metab_bayes().
#'
#' @inheritParams mm_model_by_ply_prototype
#' @inheritParams metab
#' @returns Data.frame of estimates and MCMC model diagnostics.
#' @importFrom stats setNames
#' @keywords internal
bayes_1ply <- function(
  data_ply,
  data_daily_ply,
  ply_date,
  ply_validity,
  ..., # inheritParams mm_model_by_ply_prototype
  specs # inheritParams metab
) {
  # Provide ability to skip a poorly-formatted day for calculating
  # metabolism, without breaking the whole loop. Just collect
  # problems/errors as a list of strings and proceed. Also collect warnings.
  stop_strs <- if (isTRUE(ply_validity)) character(0) else ply_validity
  warn_strs <- character(0)

  specs$keep_mcmc <- if (is.logical(specs$keep_mcmcs)) {
    isTRUE(specs$keep_mcmcs)
  } else {
    isTRUE(ply_date %in% specs$keep_mcmcs)
  }

  # Calculate metabolism by Bayesian MCMC
  data_list <- NULL # (in case it doesn't get assigned in the tryCatch)
  if (length(stop_strs) == 0) {
    bayes_1day <- withCallingHandlers(
      tryCatch(
        {
          # first: try to run the bayes fitting function
          data_list <- prepdata_bayes(
            data = data_ply,
            data_daily = data_daily_ply,
            ply_date = ply_date,
            specs = specs
          )
          do.call(runstan_bayes, c(list(data_list = data_list), specs))
        },
        error = function(err) {
          # on error: give up, remembering error. dummy values provided below
          stop_strs <<- c(stop_strs, err$message)
          NA
        }
      ),
      warning = function(war) {
        # on warning: record the warning and run again
        warn_strs <<- c(warn_strs, war$message)
        invokeRestart("muffleWarning")
      }
    )
  }

  # stop_strs may have accumulated during prepdata_bayes() or runstan_bayes()
  # calls. If failed, use dummy data to fill in the model output with NAs.
  if (length(stop_strs) > 0) {
    bayes_1day <- data.frame(
      GPP_daily_2.5pct = NA,
      GPP_daily_50pct = NA,
      GPP_daily_97.5pct = NA,
      ER_daily_2.5pct = NA,
      ER_daily_50pct = NA,
      ER_daily_97.5pct = NA,
      K600_daily_2.5pct = NA,
      K600_daily_50pct = NA,
      K600_daily_97.5pct = NA
    )
  }

  # package the results, data, warnings, and errors
  outdf <- data.frame(
    bayes_1day[!(names(bayes_1day) %in% c('mcmcfit', 'log', 'compile_log'))],
    valid_day = isTRUE(ply_validity),
    warnings = paste0(trimws(unique(warn_strs)), collapse = "; "),
    errors = paste0(trimws(unique(stop_strs)), collapse = "; "),
    stringsAsFactors = FALSE
  ) |>
    mutate(log = list(bayes_1day$log))

  # attach the compile_log, mcmcfit, & mcmcdata if requested/available
  if (exists('compile_log', bayes_1day)) {
    outdf$compile_log <- list(bayes_1day$compile_log)
  }
  if (specs$keep_mcmc) {
    outdf$mcmcfit <- bayes_1day$mcmcfit
  }
  keep_mcmc_dat <-
    if (is.logical(specs$keep_mcmc_data)) {
      isTRUE(specs$keep_mcmc_data)
    } else {
      isTRUE(ply_date %in% specs$keep_mcmc_data)
    }
  if (keep_mcmc_dat) {
    outdf$mcmc_data <- list(data_list)
  }

  # return
  outdf
}


#' Make daily metabolism estimates from input parameters using a hierarchical
#' approach.
#'
#' Called from metab_bayes().
#'
#' @param data_all Data.frame of the form `mm_data(solar.time, DO.obs,
#'   DO.sat, depth, temp.water, light)` and containing data for just one
#'   estimation-day (this may be >24 hours but only yields estimates for one
#'   24-hour period).
#' @param data_daily_all Data.frame of daily priors, if appropriate to the given
#'   model_path.
#' @param removed Data.frame of dates that were removed and why.
#' @inheritParams metab
#' @returns Data.frame of estimates and MCMC model diagnostics.
#' @keywords internal
bayes_allply <- function(
  data_all,
  data_daily_all,
  removed,
  specs
) {
  # Provide ability to skip a poorly-formatted dataset for calculating
  # metabolism. Collect problems/errors as a list of strings and proceed. Also
  # collect warnings.
  stop_strs <- warn_strs <- character(0)

  # Calculate metabolism by Bayesian MCMC
  data_list <- list(d = 1, n = 1) # (in case it doesn't get assigned in the tryCatch)
  bayes_allday <- withCallingHandlers(
    tryCatch(
      {
        if (is.null(data_all) || nrow(data_all) == 0) {
          .cli_abort("No valid days of data were available.")
        }
        # first: try to run the bayes fitting function
        data_list <- prepdata_bayes(
          data = data_all,
          data_daily = data_daily_all,
          ply_date = NA,
          specs = specs
        )
        specs$keep_mcmc <- specs$keep_mcmcs
        do.call(runstan_bayes, c(list(data_list = data_list), specs))
      },
      error = function(err) {
        # on error: give up, remembering error. dummy values provided below
        stop_strs <<- c(stop_strs, err$message)
        NA
      }
    ),
    warning = function(war) {
      # on warning: record the warning and run again
      warn_strs <<- c(warn_strs, war$message)
      invokeRestart("muffleWarning")
    }
  )

  # match date and time info to indices
  date_df <- tibble::tibble(
    date = as.Date(unique(data_all$date)),
    date_index = seq_len(data_list$d)
  )
  datetime_df <- tibble::tibble(
    solar.time = data_all$solar.time,
    date_index = rep(seq_len(data_list$d), each = data_list$n),
    time_index = rep(seq_len(data_list$n), times = data_list$d)
  ) |>
    left_join(date_df, by = join_by(date_index))

  # stop_strs may have accumulated during prepdata_bayes() or runstan_bayes()
  # calls. If failed, use dummy data to fill in the model output with NAs.
  if (
    length(stop_strs) > 0 ||
      any(grepl("^Stan model .* does not contain samples", warn_strs))
  ) {
    na_vec <- rep(as.numeric(NA), nrow(date_df))
    bayes_allday <- c(
      list(
        daily = data.frame(
          date = date_df$date,
          GPP_daily_mean = na_vec,
          ER_daily_mean = na_vec,
          K600_daily_mean = na_vec,
          GPP_daily_2.5pct = na_vec,
          GPP_daily_50pct = na_vec,
          GPP_daily_97.5pct = na_vec,
          ER_daily_2.5pct = na_vec,
          ER_daily_50pct = na_vec,
          ER_daily_97.5pct = na_vec,
          K600_daily_2.5pct = na_vec,
          K600_daily_50pct = na_vec,
          K600_daily_97.5pct = na_vec
        )
      ),
      list(
        log = if (exists('bayes_allday') && is.list(bayes_allday)) {
          bayes_allday[c('compile_log', 'log')]
        } else {
          NULL
        }
      )
    )
  } else {
    # match dates back to daily estimates, datetimes back to inst
    date_index <- time_index <- index <- '.dplyr.var'
    bayes_allday$daily <- bayes_allday$daily |>
      left_join(date_df, by = join_by(date_index)) |>
      select(-date_index, -time_index, -index) |>
      select(date, everything())
    if (!is.null(bayes_allday$inst)) {
      bayes_allday$inst <- bayes_allday$inst |>
        left_join(datetime_df, by = join_by(date_index, time_index)) |>
        select(-date_index, -time_index, -index) |>
        select(date, solar.time, everything())
    }
  }

  # add columns for compatibility with other dfs (e.g., removed) & methods
  # (e.g., predict_metab)
  bayes_allday$daily <- bayes_allday$daily |>
    mutate(valid_day = TRUE, warnings = '', errors = '')

  # add back the dates that were removed during date filtering
  if (nrow(removed) > 0) {
    if (nrow(bayes_allday$daily) > 0) {
      bayes_allday$daily <- bayes_allday$daily |>
        full_join(
          mutate(removed, valid_day = FALSE, warnings = ''),
          by = join_by(date, valid_day, warnings, errors)
        ) |>
        arrange(date)
    } else {
      GPP_daily_mean <- ER_daily_mean <- K600_daily_mean <- GPP_daily_2.5pct <- GPP_daily_50pct <- GPP_daily_97.5pct <- ER_daily_2.5pct <- ER_daily_50pct <- ER_daily_97.5pct <-
        K600_daily_2.5pct <- K600_daily_50pct <- K600_daily_97.5pct <- valid_day <- warnings <- errors <- '.dplyr.var'
      bayes_allday$daily <-
        mutate(
          removed,
          GPP_daily_mean = NA,
          ER_daily_mean = NA,
          K600_daily_mean = NA,
          GPP_daily_2.5pct = NA,
          GPP_daily_50pct = NA,
          GPP_daily_97.5pct = NA,
          ER_daily_2.5pct = NA,
          ER_daily_50pct = NA,
          ER_daily_97.5pct = NA,
          K600_daily_2.5pct = NA,
          K600_daily_50pct = NA,
          K600_daily_97.5pct = NA,
          valid_day = FALSE,
          warnings = ''
        ) |>
        select(
          date,
          GPP_daily_mean,
          ER_daily_mean,
          K600_daily_mean,
          GPP_daily_2.5pct,
          GPP_daily_50pct,
          GPP_daily_97.5pct,
          ER_daily_2.5pct,
          ER_daily_50pct,
          ER_daily_97.5pct,
          K600_daily_2.5pct,
          K600_daily_50pct,
          K600_daily_97.5pct,
          valid_day,
          warnings,
          errors
        )
    }
  }

  # Return, reporting any results, warnings, and errors
  c(
    bayes_allday,
    list(
      mcmc_data = if (specs$keep_mcmc_data) data_list else NULL,
      warnings = trimws(unique(warn_strs)),
      errors = trimws(unique(stop_strs))
    )
  )
}


#### helpers to the helper ####

#' Prepare data for passing to Stan
#'
#' This function accepts pre-validated data (though more problems may be
#' discovered here). It prepares the data needed to run a Bayesian MCMC method
#' to estimate GPP, ER, and K600.
#'
#' @inheritParams mm_model_by_ply_prototype
#' @inheritParams metab
#' @returns List of data for input to runstan_bayes.
#' @keywords internal
prepdata_bayes <- function(
  data,
  data_daily,
  ply_date = NA, # inheritParams mm_model_by_ply_prototype
  specs # inheritParams metab (for hierarchical priors, model_name)
) {
  # (formerly removed units here, no longer needed)
  if (length(ply_date) != 1) {
    .cli_abort("{.arg ply_date} must have length 1.")
  }
  if (!is.na(ply_date)) {
    data$date <- as.Date(ply_date)
  }

  # define a function to package 1+ days of obs of a variable into a time x date matrix
  date_table <- table(data$date)
  num_dates <- length(date_table)
  num_daily_obs <- unique(unname(date_table))
  if (length(num_daily_obs) > 1) {
    rows_by_date <- vapply(
      num_daily_obs,
      function(ndo) {
        tsdates <- names(date_table)[date_table == ndo]
        paste0(ndo, " rows per day: ", paste(tsdates, collapse = ", "))
      },
      character(1)
    )
    .cli_warn(c(
      "Dates contain differing numbers of observations.",
      stats::setNames(rows_by_date, rep("!", length(rows_by_date)))
    ))
    .cli_abort(
      "Observations cannot be combined because dates contain differing numbers of rows."
    )
  }
  time_by_date_matrix <- function(vec) {
    matrix(data = vec, nrow = num_daily_obs, ncol = num_dates, byrow = FALSE)
  }

  # double-check that our dates are going to line up with the input dates. this
  # should be redundant w/ above date_table checks, so just being extra careful
  obs_dates <- time_by_date_matrix(format(data$date, format = "%Y-%m-%d"))
  unique_dates <- apply(obs_dates, MARGIN = 2, FUN = function(timevec) {
    unique(timevec)
  })
  if (!isTRUE(all.equal(unique_dates, names(date_table)))) {
    .cli_abort("Could not align the supplied dates in a matrix.")
  }

  # confirm that every day has the same modal timestep and put a value on that
  # timestep. the tolerance for uniqueness within each day is set by the default
  # for mm_get_timestep. the tolerance for uniqueness across days is 10 digits
  # is 8/1000000 of a second. 14 digits exceeds machine precision for datetimes
  obs_times <- time_by_date_matrix(as.numeric(
    data$solar.time - data$solar.time[1],
    units = 'days'
  ))
  timestep_eachday <- apply(
    obs_times,
    MARGIN = 2,
    FUN = mm_get_timestep,
    format = 'mean',
    require_unique = TRUE
  )
  if (length(unique(round(timestep_eachday, digits = 10))) != 1) {
    .cli_abort("Could not determine a single timestep for all observations.")
  }
  timestep_days <- mean(timestep_eachday)
  n24 <- round(1 / timestep_days)

  # give message if day length is too short
  if (n24 > num_daily_obs) {
    .cli_abort(
      "{.arg day_end} - {.arg day_start} must span at least 24 hours for daily metabolism estimates."
    )
  }

  # parse model name into features for deciding what data to include
  features <- mm_parse_name(specs$model_name, expand = TRUE)

  # Bob Hall's light-varying process-error model scales the AR innovation SD
  # by the fraction of daily light at each timestep (not by raw light).
  light_frac <- NULL
  if (features$err_proc_acor_light) {
    mat_light <- time_by_date_matrix(data$light)
    in_solar_day <- apply(obs_times, MARGIN = 2, FUN = function(timevec) {
      timevec - timevec[1] <= 1
    })
    daily_light_totals <- colSums(mat_light * in_solar_day)
    if (any(daily_light_totals <= 0)) {
      bad_dates <- names(date_table)[which(daily_light_totals <= 0)]
      .cli_abort("Daily light total is not positive on {.val {bad_dates}}.")
    }
    light_frac <- sweep(
      mat_light,
      MARGIN = 2,
      STATS = daily_light_totals,
      FUN = `/`
    )
  }

  # Format the data for Stan. Stan disallows period-separated names, so
  # change all the input data to underscore-separated. parameters given in
  # specs are already underscore-separated for this reason
  data_list <- c(
    list(
      # Overall
      d = num_dates,
      timestep = timestep_days, # length of each timestep in days
      n24 = n24, # number of observations in first 24 hours, for computing GPP & ER

      # Daily
      n = num_daily_obs # one value applicable to every day
    ),

    switch(
      features$pool_K600_type,
      linear = list(
        lnQ_daily = array(
          time_by_date_matrix(data_daily$lnQ.daily),
          dim = num_dates
        )
      ),
      binned = list(
        b = length(specs$K600_lnQ_nodes_centers),
        lnQ_bins = rbind(data_daily$lnQ.bin1, data_daily$lnQ.bin2),
        lnQ_bin_weights = rbind(
          data_daily$lnQ.bin1.weight,
          data_daily$lnQ.bin2.weight
        )
      )
    ),

    list(
      DO_obs_1 = array(time_by_date_matrix(data$DO.obs)[1, ], dim = num_dates)
    ), # duplication of effort below should be small compared to MCMC time

    # Every timestep
    switch(
      features$GPP_fun,
      linlight = list(
        # X_mult_Y syntax: X = process reflected by multiplier, Y = quantity
        # modified by multiplier
        light_mult_GPP = {
          mat_light <- time_by_date_matrix(data$light)
          # normalize light by the sum of light in the first 24 hours of the time window
          in_solar_day <- apply(obs_times, MARGIN = 2, FUN = function(timevec) {
            timevec - timevec[1] <= 1
          })
          daily_totals <- colSums(mat_light * in_solar_day)
          if (any(daily_totals <= 0)) {
            bad_dates <- names(date_table)[which(daily_totals <= 0)]
            .cli_abort(
              "Daily light total is not positive on {.val {bad_dates}}."
            )
          }
          sweep(mat_light, MARGIN = 2, STATS = daily_totals, FUN = `/`) /
            timestep_days
        }
      ),
      satlight = list(
        light = time_by_date_matrix(data$light)
      )
    ),

    if (features$err_proc_acor_light) {
      list(light_frac = light_frac)
    },

    list(
      # X_mult_Y syntax: X = process reflected by multiplier, Y = quantity
      # modified by multiplier
      const_mult_ER = time_by_date_matrix(1),
      KO2_conv = {
        KO2_conv_vec <- suppressWarnings(convert_k600_to_kGAS(
          k600 = 1,
          temperature = data$temp.water,
          gas = "O2"
        ))
        if (any(is.nan(KO2_conv_vec))) {
          bad_rows <- which(is.nan(KO2_conv_vec))
          show_rows <- bad_rows[seq_len(min(length(bad_rows), 3))]
          more_rows <- if (length(bad_rows) > 3) length(bad_rows) - 3 else NA
          bad_times <- data$solar.time[show_rows]
          bad_temps <- data$temp.water[show_rows]
          bad_details <- paste0(
            format(bad_times, '%Y-%m-%d %H:%M:%S'),
            ' (temp.water=',
            format(bad_temps, digits = 2),
            ')'
          )
          failure_message <- c(
            "The KO2-to-K600 conversion produced {.val NaN}.",
            "x" = "Affected observation{?s}: {.val {bad_details}}."
          )
          if (!is.na(more_rows)) {
            failure_message <- c(
              failure_message,
              "i" = "{more_rows} additional row{?s} {?was/were} affected."
            )
          }
          .cli_abort(failure_message)
        }
        time_by_date_matrix(KO2_conv_vec)
      },
      depth = time_by_date_matrix(data$depth),
      DO_sat = time_by_date_matrix(data$DO.sat),
      DO_obs = time_by_date_matrix(data$DO.obs)
    ),

    specs[specs$params_in]
  )
  if (features$pool_K600_type == 'binned') {
    data_list$K600_lnQ_nodes_meanlog <- array(
      data_list$K600_lnQ_nodes_meanlog,
      dim = data_list$b
    )
    data_list$K600_lnQ_nodes_sdlog <- array(
      data_list$K600_lnQ_nodes_sdlog,
      dim = data_list$b
    )
  }

  # check that the params_out are unique (non-unique messes up our parsing of
  # the stanfit output)
  if (length(specs$params_out) != length(unique(specs$params_out))) {
    .cli_abort("All values in {.code specs$params_out} must be unique.")
  }

  data_list
}

#' Run Stan on a formatted data ply
#'
#' @param data_list A formatted list of inputs to the Stan model.
#' @param model_path The Stan model file to use, as a full file path.
#' @param model_name The coded model name, as from mm_name, giving the model
#'   structure.
#' @param params_out A character vector of parameters whose values in the MCMC
#'   runs should be recorded and summarized.
#' @param keep_mcmc Logical. If TRUE, the Stan output object will be saved. Be
#'   careful; these can be big, and a run with many models might overwhelm R's
#'   memory.
#' @param n_chains The number of chains to run.
#' @param n_cores The number of cores to apply to this run.
#' @param burnin_steps The number of steps per chain to run and ignore before
#'   starting to collect MCMC 'data'.
#' @param saved_steps The number of MCMC steps per chain to save.
#' @param thin_steps The number of steps to move before saving another step. 1
#'   means save all steps.
#' @param stan_engine Character string specifying which Stan R interface to use.
#'   Either "rstan" or "cmdstanr". Defaults to "rstan" to preserve the original
#'   behavior of the streamMetabolizer package. CmdStanR requires both the R
#'   package and a configured CmdStan installation; see
#'   [cmdstanr::install_cmdstan()].
#' @param verbose Logical. give status messages?
#' @param ... Ignored arguments.
#' @returns A list of parameter summaries, run logs, and compilation time.
#'   It includes the fitted Stan object when requested.
#' @details Compiled Stan models are cached by interface/compiler version,
#'   platform, and model content in the user cache directory. Set the
#'   `streamMetabolizer.rstan_cache_dir` or
#'   `streamMetabolizer.cmdstan_cache_dir` option to use a different directory.
#' @import dplyr
#' @import tibble
#' @importFrom tidyr pivot_longer pivot_wider
#' @keywords internal
runstan_bayes <- function(
  data_list,
  model_path,
  model_name,
  params_out,
  split_dates,
  keep_mcmc = FALSE,
  n_chains = 4,
  n_cores = 4,
  burnin_steps = 1000,
  saved_steps = 1000,
  thin_steps = 1,
  stan_engine = c('rstan', 'cmdstanr'),
  verbose = FALSE,
  ...
) {
  # determine how many cores to use
  tot_cores <- parallel::detectCores()
  if (!is.finite(tot_cores)) {
    tot_cores <- 1
  }
  n_cores <- min(tot_cores, n_cores)
  stan_engine <- match.arg(stan_engine)
  if (verbose) {
    .cli_inform(
      "MCMC ({.val {stan_engine}}): requesting {n_chains} chain{?s} on {n_cores} of {tot_cores} available core{?s}."
    )
  }

  if (stan_engine == 'rstan') {
    if (!requireNamespace("rstan", quietly = TRUE)) {
      .cli_abort("{.pkg rstan} is required for Stan MCMC models.")
    }

    compiled <- load_rstan_model(model_path, verbose = verbose)
    stan_mobj <- compiled$model
    compile_time <- compiled$compile_time
    if (!is.null(compiled$compile_log)) {
      compile_log <- compiled$compile_log
    }

    oldlogfiles <- normalizePath(
      file.path(
        tempdir(),
        grep("_StanProgress.txt", dir(tempdir()), value = TRUE)
      ),
      mustWork = FALSE
    )

    if (verbose) {
      .cli_inform("Sampling the Stan model.")
    }
    # chains run in parallel write to the console from worker processes, where
    # capture.output() cannot reach them, so silence them unless verbose
    n_parallel <- min(n_chains, n_cores)
    stan_iter <- saved_steps + burnin_steps
    consolelog <- capture.output(
      {
        runstan_out <- rstan::sampling(
          object = stan_mobj,
          data = data_list,
          pars = params_out,
          include = TRUE,
          chains = n_chains,
          warmup = burnin_steps,
          iter = stan_iter,
          thin = thin_steps,
          init = "random",
          verbose = verbose,
          open_progress = FALSE,
          refresh = if (!verbose && n_parallel > 1) {
            0
          } else {
            max(stan_iter %/% 10, 1)
          },
          cores = n_parallel
        )
      },
      split = verbose
    )
  } else {
    if (!requireNamespace('cmdstanr', quietly = TRUE)) {
      .cli_abort("{.pkg cmdstanr} is required for Stan MCMC models.")
    }
    cmdstan_version <- cmdstanr::cmdstan_version(error_on_NA = FALSE)
    if (
      is.null(cmdstan_version) ||
        length(cmdstan_version) != 1 ||
        is.na(cmdstan_version)
    ) {
      .cli_abort(
        c(
          "CmdStan is not configured",
          "i" = "Install it with {.fn cmdstanr::install_cmdstan} and try again."
        )
      )
    }
    # cmdstanr prints compile notes and its sampler diagnostic summary with
    # message() whatever `quiet` and `show_messages` say
    quietly <- if (verbose) identity else suppressMessages
    cache_dir <- cmdstan_cache_dir(model_path, cmdstan_version)
    compile_time <- system.time({
      stan_mobj <- quietly(cmdstanr::cmdstan_model(
        model_path,
        quiet = !verbose,
        dir = cache_dir
      ))
    })
    consolelog <- capture.output(
      {
        runstan_out <- quietly(stan_mobj$sample(
          data = data_list,
          chains = n_chains,
          parallel_chains = min(n_chains, n_cores),
          iter_warmup = burnin_steps,
          iter_sampling = saved_steps,
          thin = thin_steps,
          refresh = if (verbose) 100 else 0,
          show_messages = verbose,
          show_exceptions = verbose
        ))
      },
      type = "output",
      split = verbose
    )
    consolelog <- unlist(runstan_out$output(), use.names = FALSE)
    return_codes <- runstan_out$return_codes()
    if (any(is.na(return_codes) | return_codes != 0)) {
      failed_chains <- which(is.na(return_codes) | return_codes != 0)
      failed_return_codes <- return_codes[failed_chains]
      failure_message <- c(
        "CmdStan sampling failed",
        "x" = "Failed chain indices: {.val {failed_chains}}; return codes: {.val {failed_return_codes}}."
      )
      if (length(consolelog) > 0) {
        console_tail <- paste(tail(consolelog, 20), collapse = '\n')
        failure_message <- c(
          failure_message,
          "i" = "Last console output:\n{console_tail}"
        )
      }
      .cli_abort(failure_message)
    }
    warn_sampler_diagnostics(runstan_out$diagnostic_summary(quiet = TRUE))
  }

  # format output (but first detect and handle a failed model run)
  if (stan_engine == 'rstan') {
    if (runstan_out@mode == 2L) {
      stan_output <- paste(capture.output(print(runstan_out)), collapse = '\n')
      .cli_abort(
        c(
          "RStan sampling failed",
          "i" = "Sampler output:\n{stan_output}"
        )
      )
    }
    stan_mat <- rstan::summary(
      runstan_out,
      pars = params_out,
      probs = c(0.025, 0.25, 0.5, 0.75, 0.975),
      use_cache = FALSE
    )$summary
  } else {
    stan_sum <- posterior::summarise_draws(
      runstan_out$draws(variables = params_out),
      mean,
      se_mean = posterior::mcse_mean,
      sd,
      posterior::default_convergence_measures(),
      `2.5%` = function(x) quantile(x, probs = 0.025),
      `25%` = function(x) quantile(x, probs = 0.25),
      `50%` = function(x) quantile(x, probs = 0.50),
      `75%` = function(x) quantile(x, probs = 0.75),
      `97.5%` = function(x) quantile(x, probs = 0.975),
      # Can't fork R session in RStudio/Positron, so only use 1 core
      .cores = if (any(Sys.getenv(c("POSITRON", "RSTUDIO")) == "1")) {
        1L
      } else {
        n_cores
      }
    )
    names(stan_sum)[names(stan_sum) == "rhat"] <- "Rhat"
    stan_sum <- stan_sum[, c(
      "variable",
      "mean",
      "se_mean",
      "sd",
      "2.5%",
      "25%",
      "50%",
      "75%",
      "97.5%",
      "ess_bulk",
      "ess_tail",
      "Rhat"
    )]
    stan_sum <- as.data.frame(stan_sum)
    rownames(stan_sum) <- stan_sum[, "variable"]
    stan_sum <- stan_sum[, names(stan_sum) != "variable"]
    stan_mat <- as.matrix(stan_sum)
    if (keep_mcmc) {
      # CmdStan output files are temporary and fit contents are read lazily.
      # Load all draws and diagnostics so a metab_model saved with saveRDS()
      # remains usable after those files disappear.
      runstan_out$draws()
      try(runstan_out$sampler_diagnostics(), silent = TRUE)
    }
  }

  if (split_dates) {
    names_params <- rep(
      gsub("\\[1\\]", "", rownames(stan_mat)),
      each = ncol(stan_mat)
    )
    names_stats <- rep(
      gsub("%", "pct", colnames(stan_mat)),
      times = nrow(stan_mat)
    )
    stan_out <- format_mcmc_mat_split(
      stan_mat,
      names_params,
      names_stats,
      keep_mcmc,
      runstan_out
    )
  } else {
    stan_out <- format_mcmc_mat_nosplit(
      stan_mat,
      data_list$d,
      data_list$n,
      model_name,
      keep_mcmc,
      runstan_out
    )
  }

  if (stan_engine == 'rstan') {
    newlogfiles <- normalizePath(file.path(
      tempdir(),
      grep("_StanProgress.txt", dir(tempdir()), value = TRUE)
    ))
    logfile <- setdiff(newlogfiles, oldlogfiles)
    log <- if (length(logfile) > 0) readLines(logfile) else consolelog
  } else {
    log <- consolelog
  }
  stan_out <- c(
    stan_out,
    c(
      list(log = log),
      if (exists('compile_log')) list(compile_log = compile_log),
      list(compile_time = compile_time)
    )
  )

  return(stan_out)
}

#' Compile a Stan program with RStan
#'
#' @param ... Arguments passed to `rstan::stan_model()`.
#' @returns The compiled RStan `stanmodel` object.
#' @keywords internal
rstan_stan_model <- function(...) {
  rstan::stan_model(...)
}

#' Load or compile an RStan model using a persistent cache
#'
#' @param model_path Path to a Stan program.
#' @param stan_model_fn Internal function used to compile the Stan model.
#' @inheritParams runstan_bayes
#' @returns A list containing the `stanmodel`, compilation time, compilation
#'   output, and cache file.
#' @keywords internal
load_rstan_model <- function(
  model_path,
  verbose = FALSE,
  stan_model_fn = rstan_stan_model
) {
  cache_file <- rstan_cache_file(model_path)
  model_name <- tools::file_path_sans_ext(basename(model_path))
  stan_mobj <- NULL
  if (file.exists(cache_file)) {
    stan_mobj <- tryCatch(
      readRDS(cache_file),
      error = function(e) NULL
    )
    # models cached before they were named after their file are recompiled
    if (
      !inherits(stan_mobj, 'stanmodel') || stan_mobj@model_name != model_name
    ) {
      stan_mobj <- NULL
    } else if (verbose) {
      .cli_inform("Loading the cached RStan model from {.file {cache_file}}.")
    }
  }

  compile_time <- system.time({})
  compile_log <- NULL
  if (is.null(stan_mobj)) {
    if (verbose) {
      .cli_inform("Compiling the RStan model in {.file {model_path}}.")
    }
    compile_time <- system.time({
      stan_mobj <- stan_model_fn(
        file = model_path,
        model_name = model_name,
        save_dso = TRUE,
        auto_write = FALSE,
        verbose = verbose
      )
    })
    cache_temp <- tempfile(
      pattern = paste0(basename(cache_file), '-'),
      tmpdir = dirname(cache_file)
    )
    cache_saved <- tryCatch(
      {
        saveRDS(stan_mobj, cache_temp)
        if (!file.rename(cache_temp, cache_file)) {
          copied <- file.copy(cache_temp, cache_file, overwrite = TRUE)
          file.remove(cache_temp)
          copied
        } else {
          TRUE
        }
      },
      error = function(e) FALSE
    )
    if (!cache_saved) {
      .cli_warn(
        "Could not save the compiled RStan model cache at {.file {cache_file}}."
      )
    }
  }

  list(
    model = stan_mobj,
    compile_time = compile_time,
    compile_log = compile_log,
    cache_file = cache_file
  )
}

#' Locate the persistent compilation cache for an RStan model
#'
#' @param model_path Path to a Stan program.
#' @returns A cache file unique to the model contents and RStan toolchain.
#' @keywords internal
rstan_cache_file <- function(model_path) {
  model_hash <- stan_model_hash(model_path)
  dependency_versions <- vapply(
    c('StanHeaders', 'Rcpp', 'RcppEigen', 'RcppParallel', 'BH'),
    package_version_for_cache,
    character(1)
  )
  cache_key <- cli::hash_obj_sha256(list(
    rstan = package_version_for_cache('rstan'),
    stan = rstan::stan_version(),
    dependencies = dependency_versions,
    r = getRversion(),
    platform = R.version$platform
  ))
  cache_dir <- stan_cache_directory('rstan', cache_key)
  file.path(cache_dir, paste0(model_hash, '.rds'))
}

#' Get a package version for a Stan cache key
#'
#' @param package Package name.
#' @returns The version as a string, or `"not-installed"` if the lookup fails.
#' @keywords internal
package_version_for_cache <- function(package) {
  tryCatch(
    as.character(utils::packageVersion(package)),
    error = function(e) 'not-installed'
  )
}

#' Report CmdStan sampler diagnostics as warnings
#'
#' Turns low E-BFMI, divergent transitions, and maximum tree depth hits into R
#' warnings, which `bayes_allply()` records in the fit instead of printing.
#'
#' @param diagnostics A list of per-chain sampler diagnostics with elements
#'   `ebfmi`, `num_divergent`, and `num_max_treedepth`, as returned by the
#'   `$diagnostic_summary()` method of a [cmdstanr::CmdStanMCMC] object.
#' @returns `diagnostics`, invisibly. Called for its warnings.
#' @keywords internal
warn_sampler_diagnostics <- function(diagnostics) {
  low_ebfmi <- sum(diagnostics$ebfmi < 0.3, na.rm = TRUE)
  n_chains <- length(diagnostics$ebfmi)
  n_divergent <- sum(diagnostics$num_divergent)
  n_max_treedepth <- sum(diagnostics$num_max_treedepth)
  if (low_ebfmi > 0) {
    .cli_warn("{low_ebfmi} of {n_chains} chain{?s} had an E-BFMI below 0.3.")
  }
  if (n_divergent > 0) {
    .cli_warn("{n_divergent} divergent transition{?s} after warmup.")
  }
  if (n_max_treedepth > 0) {
    .cli_warn(
      "{n_max_treedepth} transition{?s} hit the maximum tree depth."
    )
  }
  invisible(diagnostics)
}

#' Locate the persistent compilation cache for a CmdStan model
#'
#' @param model_path Path to a Stan program.
#' @param cmdstan_version The configured CmdStan version.
#' @param cmdstanr_version The installed CmdStanR version.
#' @param platform The platform on which the model executable will run.
#' @returns A writable cache directory unique to the model contents and CmdStan
#'   toolchain.
#' @keywords internal
cmdstan_cache_dir <- function(
  model_path,
  cmdstan_version,
  cmdstanr_version = package_version_for_cache('cmdstanr'),
  platform = R.version$platform
) {
  model_hash <- stan_model_hash(model_path)
  cache_key <- cli::hash_obj_sha256(list(
    cmdstan = cmdstan_version,
    cmdstanr = cmdstanr_version,
    platform = platform,
    model = model_hash
  ))
  stan_cache_directory('cmdstan', cache_key)
}

#' Hash the contents of a Stan program
#'
#' @param model_path Path to an existing Stan file.
#' @returns The SHA-256 hash of the file contents as a string.
#' @keywords internal
stan_model_hash <- function(model_path) {
  if (
    !is.character(model_path) ||
      length(model_path) != 1 ||
      is.na(model_path) ||
      !nzchar(model_path) ||
      !file.exists(model_path) ||
      dir.exists(model_path)
  ) {
    .cli_abort("{.arg model_path} must identify an existing Stan file.")
  }

  model_hash <- cli::hash_file_sha256(model_path)
  if (length(model_hash) != 1 || is.na(model_hash) || !nzchar(model_hash)) {
    .cli_abort("Could not hash the Stan model at {.file {model_path}}.")
  }
  model_hash
}

#' Locate or create a writable Stan cache directory
#'
#' An engine-specific cache option sets the root directory. If the default
#' location is unavailable, the function tries the session temporary directory.
#' An unwritable user-specified location raises an error.
#'
#' @param engine Cache name for the Stan interface (`"rstan"` or `"cmdstan"`).
#' @param cache_key Subdirectory name that identifies the compilation inputs.
#' @returns The path to the writable cache directory.
#' @keywords internal
stan_cache_directory <- function(engine, cache_key) {
  cache_root <- getOption(paste0('streamMetabolizer.', engine, '_cache_dir'))
  use_default_cache <- is.null(cache_root)
  if (use_default_cache) {
    cache_root <- if (getRversion() >= '4.0.0') {
      tools::R_user_dir('streamMetabolizer', which = 'cache')
    } else {
      file.path(tempdir(), 'streamMetabolizer-cache')
    }
  }

  cache_dir <- file.path(cache_root, engine, cache_key)
  if (!cache_dir_is_writable(cache_dir) && use_default_cache) {
    cache_dir <- file.path(
      tempdir(),
      'streamMetabolizer-cache',
      engine,
      cache_key
    )
  }
  if (!cache_dir_is_writable(cache_dir)) {
    .cli_abort(
      "Could not create a writable {engine} model cache at {.path {cache_dir}}."
    )
  }
  cache_dir
}

#' Test write access to a cache directory
#'
#' @param cache_dir Directory path. The function attempts to create missing
#'   directories along the path.
#' @returns `TRUE` if the directory exists and permits writes, otherwise
#'   `FALSE`.
#' @keywords internal
cache_dir_is_writable <- function(cache_dir) {
  if (!dir.exists(cache_dir)) {
    suppressWarnings(dir.create(cache_dir, recursive = TRUE))
  }
  dir.exists(cache_dir) && file.access(cache_dir, mode = 2) == 0
}

#' Format MCMC output into a one-row data frame
#'
#' For split_dates models. Formats output into a one-row data.frame for
#' row-binding with other such data.frames
#'
#' @param mcmc_mat Matrix as extracted from Stan.
#' @param names_params Character vector of the names of the parameters.
#' @param names_stats Character vector of the names of the statistics.
#' @inheritParams runstan_bayes
#' @param runmcmc_out Fitted object from the selected Stan interface.
#' @returns A one-row data frame with one column per parameter and statistic.
#'   When requested, the `mcmcfit` list column holds the fit.
#' @import dplyr
#' @keywords internal
format_mcmc_mat_split <- function(
  mcmc_mat,
  names_params,
  names_stats,
  keep_mcmc,
  runmcmc_out
) {
  # format the matrix into a 1-row df
  mcmc_out <- mcmc_mat |>
    t() |>
    c() |> # get a 1D vector of GPP_daily_mean, GPP_sd, ..., ER_daily_mean, ER_daily_sd, ... etc
    t() |>
    as.data.frame() |> # convert from 1D vector to 1-row data.frame
    setNames(paste0(names_params, "_", names_stats))

  # add the model object as a df column if requested
  if (keep_mcmc) {
    mcmc_out <- mutate(mcmc_out, mcmcfit = list(runmcmc_out))
  }

  mcmc_out
}

#' Format MCMC output into a list of data frames
#'
#' For multi-day or unsplit models. Formats output into a list of data.frames,
#' one per unique number of nodes sharing a variable name
#'
#' @param mcmc_mat Matrix as extracted from Stan.
#' @inheritParams runstan_bayes
#' @param data_list_d,data_list_n Unused dimensions from the Stan input data.
#' @param runmcmc_out Fitted object from the selected Stan interface.
#' @returns A named list of summary tables grouped by parameter dimensions.
#'   When requested, the `mcmcfit` element holds the fit.
#' @import dplyr
#' @keywords internal
format_mcmc_mat_nosplit <- function(
  mcmc_mat,
  data_list_d,
  data_list_n,
  model_name,
  keep_mcmc,
  runmcmc_out
) {
  # assign parameters to appropriately sized data.frames. list every anticipated
  # parameter here, but also catch other parameters below (for custom models, or
  # unusual parameters like err_proc_iid_sigma_scaled). pull the list (manually)
  # from the parameters block of mm_generate_mcmc_file. it's only important to
  # distinguish among model types when the resulting dimensions differ between
  # types and would imply conflicting ideas for nrows of the named data.frame
  features <- mm_parse_name(model_name, expand = TRUE)
  par_homes <- list(
    overall = c(
      'err_obs_iid_sigma',
      'err_obs_iid_sigma_scaled',
      'err_proc_iid_sigma',
      'err_proc_iid_sigma_scaled',
      'err_proc_acor_phi',
      'err_proc_acor_sigma',
      'err_proc_acor_sigma_scaled',
      'err_proc_acor_light_alpha',
      'err_proc_acor_light_alpha_scaled',
      'lp__'
    ),
    KQ_overall = c(
      # n=1
      switch(
        features$pool_K600_type,
        none = c(),
        normal = c('K600_daily_predlog'),
        linear = c('lnK600_lnQ_intercept', 'lnK600_lnQ_slope'),
        binned = c()
      ),
      'K600_daily_sdlog',
      'K600_daily_sdlog_scaled',
      'K600_daily_sigma',
      'K600_daily_sigma_scaled'
    ),
    KQ_binned = c(
      # n=few to many
      'lnK600_lnQ_nodes'
    ),
    daily = c(
      'GPP',
      'ER',
      'GPP_daily',
      'Pmax',
      'alpha',
      'ER_daily',
      'K600_daily',
      'DO_R2',
      if (features$pool_K600_type %in% c('linear', 'binned')) {
        'K600_daily_predlog'
      },
      if (features$err_proc_GPP) 'GPP_pseudo_R2'
    ),
    inst = c(
      'DO_mod',
      'DO_mod_partial', # d*n
      'DO_mod_partial_sigma', # d*n
      'GPP_inst',
      'ER_inst',
      'KO2_inst', # d*n
      'GPP_inst_partial',
      'err_proc_GPP', # d*n for GPP process error
      'err_proc_acor_inc',
      'err_proc_acor', # can be d*n (trapezoid) or d*(n-1) (euler), same timestamp indexing as GPP_inst
      'err_obs_iid',
      'err_proc_iid' # d*(n-1), timestamp[i+1] relates to var[i:i+1]
    )
  )

  # declare dplyr variables
  stat <- val <- . <- rowname <- variable <- varstat <-
    indexstr <- date_index <- time_index <- index <- '.dplyr_var'

  # determine which data.frames to create and which params to include in each
  var_table <- table(gsub("\\[[[:digit:]|,]+\\]", "", rownames(mcmc_mat)))
  par_dfs <- sapply(names(var_table), function(parname) {
    home <- names(par_homes)[which(sapply(par_homes, function(vd) {
      parname %in% vd
    }))]
    if (length(home) == 0) {
      home <- var_table[[parname]]
    }
    return(home)
  })
  # remove temp vars from output
  par_dfs <- par_dfs[par_dfs != "144"]
  all_dims <- lapply(setNames(nm = unique(par_dfs)), function(upd) {
    names(par_dfs)[which(par_dfs == upd)]
  })

  # for each unique nrows, create the data.frame with vars in columns and indices in rows
  colnames(mcmc_mat) <- gsub("%", "pct", colnames(mcmc_mat))
  mcmc_out <- lapply(setNames(nm = names(all_dims)), function(dfname) {
    df_params <- all_dims[[dfname]]
    dim_rows <- sort(do.call(
      c,
      lapply(df_params, function(dp) {
        grep(paste0("^", dp, "(\\[|$)"), rownames(mcmc_mat))
      })
    ))
    row_order <- names(sort(sapply(df_params, function(dp) {
      grep(paste0("^", dp, "(\\[|$)"), rownames(mcmc_mat))[1]
    }))) # use the same order as mcmc_mat
    varstat_order <- paste0(
      rep(row_order, each = ncol(mcmc_mat)),
      '_',
      rep(colnames(mcmc_mat), times = length(row_order))
    )
    par_dims <- sapply(df_params, function(dp) {
      length(grep(paste0("^", dp, "(\\[|$)"), rownames(mcmc_mat)))
    })

    tibble::as_tibble(mcmc_mat[dim_rows, , drop = FALSE]) |>
      mutate(rowname = rownames(mcmc_mat[dim_rows, , drop = FALSE])) |>
      select(rowname, everything()) |>
      tidyr::pivot_longer(
        cols = -rowname,
        names_to = 'stat',
        values_to = 'val'
      ) |>
      mutate(
        variable = gsub("\\[[[:digit:]|,]+\\]", "", rowname),
        indexstr = if (1 %in% par_dims) {
          '1'
        } else {
          sapply(strsplit(rowname, "\\[|\\]"), `[[`, 2)
        },
        # parse/factorify the index for ordering
        index = if (
          dfname %in% c('daily', 'inst') || any(grepl(',', indexstr))
        ) {
          indexstr
        } else {
          as.numeric(indexstr)
        },
        date_index = if (dfname == 'daily') {
          as.numeric(indexstr)
        } else if (dfname == 'inst' || any(grepl(',', indexstr))) {
          sapply(strsplit(indexstr, ','), function(ind) as.numeric(ind[2]))
        } else {
          NA
        },
        time_index = if (dfname == 'inst' || any(grepl(',', indexstr))) {
          sapply(strsplit(indexstr, ','), function(ind) as.numeric(ind[1]))
        } else {
          NA
        },
        # determine the order of statistics for each variable (mean, se_mean, etc.)
        varstat = ordered(paste0(variable, '_', stat), varstat_order)
      ) |>
      select(date_index, time_index, index, varstat, val) |>
      arrange(date_index, time_index, index) |>
      tidyr::pivot_wider(names_from = varstat, values_from = val)
  })

  # add the model object as a list item if requested
  if (keep_mcmc) {
    mcmc_out <- c(mcmc_out, list(mcmcfit = runmcmc_out))
  }

  mcmc_out
}


#### metab_bayes class ####

#' Metabolism model fitted by Bayesian MCMC
#'
#' `metab_bayes` models use Bayesian MCMC methods to fit values of GPP, ER,
#' and K for a given DO curve.
#'
#' @exportClass metab_bayes
#' @family metab.model.classes
setClass(
  "metab_bayes",
  contains = "metab_model",
  slots = c(log = "ANY", mcmc = "ANY", mcmc_data = "ANY", compile_time = "ANY")
)

#' Extract any MCMC model objects that were stored with the model
#'
#' A function specific to metab_bayes models. Returns the fitted object from the
#' selected Stan interface: a `stanfit` ([rstan::stanfit-class]) for RStan or a
#' `CmdStanMCMC` ([cmdstanr::CmdStanMCMC]) for CmdStanR. The object is saved in
#' the metab_model by default because you should almost always inspect it; see
#' the `keep_mcmcs` argument to [specs()] for options for saving space. See the
#' interface documentation for available summaries, diagnostics, draws, and
#' plotting methods.
#'
#' @param metab_model A Bayesian metabolism model (metab_bayes) from which to
#'   return the MCMC model object(s).
#' @returns The MCMC model object(s).
#' @examples
#' mm <- metab_model("metab_bayes", mcmc = list(chain = 1))
#' get_mcmc(mm)
#' @export
get_mcmc <- function(metab_model) {
  UseMethod("get_mcmc")
}

#' @describeIn get_mcmc Get the Bayesian MCMC model object
#' @export
get_mcmc.metab_bayes <- function(metab_model) {
  metab_model@mcmc
}

#' Extract any MCMC data list(s) that were stored with the model
#'
#' A function specific to metab_bayes models. Returns data as formatted to run
#' through the MCMC process or, for nopool models, a list of data lists. These
#' lists are not saved by default; see `keep_mcmc_data` argument to
#' [specs()] for options.
#'
#' @param metab_model A Bayesian metabolism model (metab_bayes) from which to
#'   return the data list that was passed to the MCMC.
#' @returns The MCMC data list.
#' @examples
#' mm <- metab_model("metab_bayes", mcmc_data = list(n = 10))
#' get_mcmc_data(mm)
#' @export
get_mcmc_data <- function(metab_model) {
  UseMethod("get_mcmc_data")
}

#' @describeIn get_mcmc_data Retrieve any MCMC data list(s) that were saved with
#'   a metab_bayes model
#' @export
get_mcmc_data.metab_bayes <- function(metab_model) {
  metab_model@mcmc_data
}

#' Return the log file(s) from a model run
#'
#' If a log file was created during a model run, this function can retrieve it.
#'
#' @param metab_model A Bayesian metabolism model (metab_bayes) from which to
#'   return the log file, if available.
#' @returns The MCMC log file(s) lines.
#' @examples
#' mm <- metab_model("metab_bayes", log = "Sampling complete")
#' get_log(mm)
#' @export
get_log <- function(metab_model) {
  UseMethod("get_log")
}

#' @describeIn get_log If a log file was created during the Bayesian MCMC run,
#'   metab_bayes() attempted to capture it. Retrieve what was captured with this
#'   function.
#' @export
get_log.metab_bayes <- function(metab_model) {
  out <- metab_model@log
  if (!is.null(out) && length(out) > 0) {
    if (is.list(out)) {
      out <- lapply(out, function(o) {
        if (!is.null(o)) {
          class(o) <- c('logs_metab', class(o))
        }
        o
      })
    }
    class(out) <- c('logs_metab', class(out))
  } else {
    .cli_inform("No log files were found.")
  }
  out
}

#' Print metab logs
#'
#' Print metab model compilation and/or fitting logs
#' @param x An object to print.
#' @param ... Ignored; included only for compatibility with `base::print`.
#' @returns `x`, invisibly.
#' @examples
#' print(structure("Sampling complete", class = "logs_metab"))
#' @export
print.logs_metab <- function(x, ...) {
  if (is.list(x)) {
    outcat <- do.call(
      c,
      lapply(names(x), function(llname) {
        c(paste0("### ", llname, " ###"), '', x[[llname]], '')
      })
    )
  } else {
    outcat <- x
  }
  cat(paste(outcat, collapse = '\n'))
  invisible(x)
}

#' @describeIn predict_metab Pulls daily metabolism estimates out of the Stan
#'   model results; looks for `GPP` or `GPP_daily` and for `ER`
#'   or `ER_daily` among the `params_out` (see [specs()]),
#'   which means you can save just one (or both) of those sets of daily
#'   parameters when running the Stan model. Saving fewer parameters can help
#'   models run faster and use less RAM.
#' @export
#' @import dplyr
#' @importFrom lifecycle deprecated is_present
predict_metab.metab_bayes <- function(
  metab_model,
  date_start = NA,
  date_end = NA,
  ...,
  attach.units = deprecated()
) {
  # with Bayesian models, the daily mean metabolism values of GPP, ER, and D
  # should have been produced during the model fitting

  # check units-related arguments
  if (lifecycle::is_present(attach.units)) {
    unitted_deprecate_warn("predict_metab(attach.units)")
  } else {
    attach.units <- FALSE
  }

  # decide on the column names to pull and their new values. fit.names and metab.names should be parallel
  Var1 <- Var2 <- '.dplyr.var'
  fit.names.metab <- expand.grid(
    c('50pct', '2.5pct', '97.5pct'),
    c('GPP', 'ER'),
    stringsAsFactors = FALSE
  ) |> #,'D'
    select(Var2, Var1) |> # variables were in their expand.grid order; now reshuffle them into their paste order
    apply(MARGIN = 1, FUN = function(row) {
      do.call(paste, c(as.list(row), list(sep = '_')))
    })
  fit.names.param <- expand.grid(
    c('50pct', '2.5pct', '97.5pct'),
    c('GPP_daily', 'ER_daily'),
    stringsAsFactors = FALSE
  ) |> #,'D'
    select(Var2, Var1) |> # variables were in their expand.grid order; now reshuffle them into their paste order
    apply(MARGIN = 1, FUN = function(row) {
      do.call(paste, c(as.list(row), list(sep = '_')))
    })
  metab.names <- expand.grid(
    c('', '.lower', '.upper'),
    c('GPP', 'ER'),
    stringsAsFactors = FALSE
  ) |> #,'D'
    select(Var2, Var1) |> # variables were in their expand.grid order; now reshuffle them into their paste order
    apply(MARGIN = 1, FUN = function(row) do.call(paste0, as.list(row)))

  # pull and retrieve the columns
  fit <- metab_model@fit$daily |>
    mm_filter_dates(date_start = date_start, date_end = date_end)
  fit.names <- if (all(fit.names.metab %in% names(fit))) {
    fit.names.metab
  } else if (all(fit.names.param %in% names(fit))) {
    fit.names.param
  } else {
    .cli_abort(
      "The model fit contains neither {.var GPP} and {.var ER} nor {.var GPP_daily} and {.var ER_daily}."
    )
  }
  preds <- fit[c('date', fit.names)] |>
    setNames(c('date', metab.names)) # these errors & warnings will mostly be date validity notes, unless split_dates==T

  # add date-specific fitting warnings and errors as msgs.fit. though these
  # could also be prediction messages if split_dates==T, we're planning to force
  # split_dates to always be F in the near future. and whenever split_dates==F,
  # date-specific messages are all just date validity notes and belong in
  # fitting alone. general messages apply mostly to fitting so are noted here.
  # get_params also handles general messages, but because we don't call
  # get_params from this predict_metab function, we need to add those messages
  # separately here
  warnings <- errors <- '.dplyr.var'
  if (!is.null(fit) && all(c('date', 'warnings', 'errors') %in% names(fit))) {
    messages <- fit |>
      select(date, warnings, errors) |>
      compress_msgs(
        'msgs.fit',
        warnings.overall = metab_model@fit$warnings,
        errors.overall = metab_model@fit$errors
      )
    preds <- full_join(preds, messages, by = join_by(date), copy = TRUE)
  } else {
    preds <- mutate(preds, msgs.fit = NA)
  }

  # add general fitting warnings and errors. almost always, general errors
  # during fitting prohibit prediction and general warnings don't affect
  # prediction; treat them here as if this is always the case (because
  # prediction-specific errors or warnings would probably be due to a poorly
  # written model, which I hope we'll have few of, and I don't know how I'd
  # distinguish since both types of messages come out of Stan)
  preds <- mutate(
    preds,
    warnings = if (length(metab_model@fit$errors) > 0) NA else '',
    errors = if (length(metab_model@fit$errors) > 0) NA else ''
  )

  preds
}

#' @describeIn get_params Does a little formatting to convert from Stan output
#'   to streamMetabolizer parameter names; otherwise the same as
#'   `get_params.metab_model`
#' @importFrom lifecycle deprecated is_present
#' @export
get_params.metab_bayes <- function(
  metab_model,
  date_start = NA,
  date_end = NA,
  uncertainty = 'ci',
  messages = TRUE,
  ...,
  attach.units = deprecated()
) {
  # check units-related arguments
  if (lifecycle::is_present(attach.units)) {
    lifecycle::deprecate_warn(
      "0.12.0",
      "streamMetabolizer::get_params(attach.units)"
    )
  } else {
    attach.units <- FALSE
  }

  # Stan prohibits '.' in variable names, so we have to convert back from '_' to
  # '.' here to become consistent with the non-Bayesian models
  parnames <- setNames(
    gsub('_', '\\.', metab_model@specs$params_out),
    metab_model@specs$params_out
  )
  parnames <- parnames[order(nchar(parnames), decreasing = TRUE)]
  for (i in seq_along(parnames)) {
    names(metab_model@fit$daily) <- gsub(
      names(parnames[i]),
      parnames[[i]],
      names(metab_model@fit$daily)
    )
  }
  names(metab_model@fit$daily) <- gsub(
    '_mean$',
    '',
    names(metab_model@fit$daily)
  )
  names(metab_model@fit$daily) <- gsub(
    '_sd$',
    '.sd',
    names(metab_model@fit$daily)
  )
  names(metab_model@fit$daily) <- gsub(
    '_50pct$',
    '.median',
    names(metab_model@fit$daily)
  )
  names(metab_model@fit$daily) <- gsub(
    '_2.5pct$',
    '.lower',
    names(metab_model@fit$daily)
  )
  names(metab_model@fit$daily) <- gsub(
    '_97.5pct$',
    '.upper',
    names(metab_model@fit$daily)
  )
  # code duplicated in get_params.metab_Kmodel:
  if (length(metab_model@fit$warnings) > 0) {
    omsg <- 'overall warnings'
    dmsg <- metab_model@fit$daily$warnings
    metab_model@fit$daily$warnings <- ifelse(
      dmsg == '',
      omsg,
      paste(omsg, dmsg, sep = ';')
    )
  }
  if (length(metab_model@fit$errors) > 0) {
    omsg <- 'overall errors'
    dmsg <- metab_model@fit$daily$errors
    metab_model@fit$daily$errors <- ifelse(
      dmsg == '',
      omsg,
      paste(omsg, dmsg, sep = ';')
    )
  }
  metab_model@fit <- metab_model@fit$daily # TEMPORARY we're still converting fit$daily to fit until #247, #229
  NextMethod()
}
