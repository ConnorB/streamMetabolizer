# Run Stan on a formatted data ply

Run Stan on a formatted data ply

## Usage

``` r
runstan_bayes(
  data_list,
  model_path,
  model_name,
  params_out,
  keep_mcmc = FALSE,
  n_chains = 4,
  n_cores = 4,
  burnin_steps = 1000,
  saved_steps = 1000,
  thin_steps = 1,
  adapt_delta = 0.8,
  max_treedepth = 10,
  stan_engine = c("rstan", "cmdstanr"),
  verbose = FALSE,
  ...
)
```

## Arguments

- data_list:

  A formatted list of inputs to the Stan model.

- model_path:

  The Stan model file to use, as a full file path.

- model_name:

  The coded model name, as from mm_name, giving the model structure.

- params_out:

  A character vector of parameters whose values in the MCMC runs should
  be recorded and summarized.

- keep_mcmc:

  Logical. If TRUE, the Stan output object will be saved. Be careful;
  these can be big, and a run with many models might overwhelm R's
  memory.

- n_chains:

  The number of chains to run.

- n_cores:

  The number of cores to apply to this run.

- burnin_steps:

  The number of steps per chain to run and ignore before starting to
  collect MCMC 'data'.

- saved_steps:

  The number of MCMC steps per chain to save.

- thin_steps:

  The number of steps to move before saving another step. 1 means save
  all steps.

- adapt_delta:

  Target acceptance rate for Stan's step-size adaptation, between 0
  and 1. Values closer to 1 take smaller steps, which can remove
  divergent transitions at the cost of slower sampling. Stan's default
  is 0.8.

- max_treedepth:

  Maximum tree depth for Stan's NUTS sampler. Raise it when transitions
  hit the maximum tree depth; each extra level can double the work per
  step. Stan's default is 10.

- stan_engine:

  Character string specifying which Stan R interface to use. Either
  "rstan" or "cmdstanr". Defaults to "rstan" to preserve the original
  behavior of the streamMetabolizer package. CmdStanR requires both the
  R package and a configured CmdStan installation; see
  [`cmdstanr::install_cmdstan()`](https://mc-stan.org/cmdstanr/reference/install_cmdstan.html).

- verbose:

  Logical. give status messages?

- ...:

  Ignored arguments.

## Value

A list of parameter summaries, run logs, and compilation time. It
includes the fitted Stan object when requested.

## Details

Compiled Stan models are cached by interface/compiler version, platform,
and model content in the user cache directory. Set the
`streamMetabolizer.rstan_cache_dir` or
`streamMetabolizer.cmdstan_cache_dir` option to use a different
directory.
