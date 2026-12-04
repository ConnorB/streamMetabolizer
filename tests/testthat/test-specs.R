test_that("specs(split_dates) is deprecated", {
  expect_snapshot(. <- specs(mm_name("bayes"), split_dates = FALSE))
  expect_snapshot(specs(mm_name("bayes"), split_dates = TRUE), error = TRUE)
})

test_that("specs() no longer returns split_dates", {
  expect_null(specs(mm_name("bayes"))[["split_dates"]])
})
