# specs(split_dates) is deprecated

    Code
      . <- specs(mm_name("bayes"), split_dates = FALSE)
    Condition
      Warning:
      The `split_dates` argument of `specs()` is deprecated as of streamMetabolizer 0.13.0.

---

    Code
      specs(mm_name("bayes"), split_dates = TRUE)
    Condition
      Error:
      ! The `split_dates` argument of `specs()` was deprecated in streamMetabolizer 0.13.0 and is now defunct.
      i Bayesian models now always fit all valid days in one model.

