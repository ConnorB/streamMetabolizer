test_that("metab_model objects can be created and accessed", {
  # basic structure of metab_model parent class
  mm <- metab_model()
  expect_output(
    print(slot(mm, "fit")),
    "generic metab_model class; no actual fit"
  )
  expect_contains(
    names(getSlots('metab_model')),
    names(formals(metab))
  )
  expect_s3_class(
    slot(mm, "fitting_time"),
    "proc_time"
  )
  expect_s3_class(
    slot(mm, "data"),
    "data.frame"
  )
  expect_type(
    slot(mm, "pkg_version"),
    "character"
  )

  # display
  expect_output(print(mm), "metab_model", info = "model type should be shown")

  # accessors
  expect_equal(slot(mm, "fit"), get_fit(mm))
  expect_equal(slot(mm, "specs"), get_specs(mm))
  expect_equal(slot(mm, "data"), get_data(mm))
  expect_equal(slot(mm, "pkg_version"), get_version(mm))
  expect_equal(slot(mm, "info"), get_info(mm))
})

test_that("metab_models have default predict_metab and predict_DO methods", {
  mm <- metab_model()
  expect_null(get_params(mm))
  expect_null(predict_metab(mm))
  expect_null(predict_DO(mm))
})

test_that("metab_models can be saved & reloaded (see helper-save_load.R)", {
  test_save_load_recovery(metab_model())
})

test_that("summarize_stopwarn_msgs accepts all-NA message columns", {
  expect_null(summarize_stopwarn_msgs(NA))
  expect_equal(
    summarize_stopwarn_msgs(c('a; b', 'a')),
    c('1 date: b', '2 dates: a')
  )
})
