# CmdStan sampler diagnostics become warnings

    Code
      warn_sampler_diagnostics(list(ebfmi = c(0.2, 0.25, 0.8, NA), num_divergent = c(
        1, 0, 0, 0), num_max_treedepth = c(0, 3, 2, 0)))
    Condition
      Warning:
      2 of 4 chains had an E-BFMI below 0.3.
      Warning:
      1 divergent transition after warmup.
      Warning:
      5 transitions hit the maximum tree depth.

