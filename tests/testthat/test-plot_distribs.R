test_that("plot_distribs() matches the AR process-error sigma prior family", {
  acor_specs <- function(light) {
    specs(
      mm_name(
        'bayes',
        err_obs_iid = FALSE,
        err_proc_acor = TRUE,
        err_proc_acor_light = light,
        err_proc_iid = FALSE,
        deficit_src = 'DO_obs'
      ),
      err_proc_acor_sigma_scale = 0.5
    )
  }
  prior_at_zero <- function(light) {
    plot_distribs(
      acor_specs(light),
      'err_proc_acor_sigma',
      style = 'ggplot2'
    )$data$y[1]
  }

  expect_equal(prior_at_zero(FALSE), dcauchy(0, scale = 0.5))
  expect_equal(prior_at_zero(TRUE), dnorm(0, sd = 0.5))
})
