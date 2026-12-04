# Report CmdStan sampler diagnostics as warnings

Turns low E-BFMI, divergent transitions, and maximum tree depth hits
into R warnings, which
[`bayes_allply()`](https://connorb.github.io/streamMetabolizer/reference/bayes_allply.md)
records in the fit instead of printing.

## Usage

``` r
warn_sampler_diagnostics(diagnostics)
```

## Arguments

- diagnostics:

  A list of per-chain sampler diagnostics with elements `ebfmi`,
  `num_divergent`, and `num_max_treedepth`, as returned by the
  `$diagnostic_summary()` method of a
  [cmdstanr::CmdStanMCMC](https://mc-stan.org/cmdstanr/reference/CmdStanMCMC.html)
  object.

## Value

`diagnostics`, invisibly. Called for its warnings.
