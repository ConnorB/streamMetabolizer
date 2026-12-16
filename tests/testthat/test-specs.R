test_that("specs(split_dates) is deprecated", {
  expect_snapshot(. <- specs(mm_name("bayes"), split_dates = FALSE))
  expect_snapshot(specs(mm_name("bayes"), split_dates = TRUE), error = TRUE)
})

test_that("specs() no longer returns split_dates", {
  expect_null(specs(mm_name("bayes"))[["split_dates"]])
})

test_that("specs() keeps Stan sampler controls for Bayesian models", {
  bayes_specs <- specs(mm_name("bayes"), adapt_delta = 0.95, max_treedepth = 12)
  expect_equal(
    bayes_specs[c("adapt_delta", "max_treedepth")],
    list(adapt_delta = 0.95, max_treedepth = 12)
  )
  expect_equal(
    specs(mm_name("bayes"))[c("adapt_delta", "max_treedepth")],
    list(adapt_delta = 0.8, max_treedepth = 10)
  )
})
