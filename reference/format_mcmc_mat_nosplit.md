# Format MCMC output into a list of data frames

For multi-day or unsplit models. Formats output into a list of
data.frames, one per unique number of nodes sharing a variable name

## Usage

``` r
format_mcmc_mat_nosplit(
  mcmc_mat,
  data_list_d,
  data_list_n,
  model_name,
  keep_mcmc,
  runmcmc_out
)
```

## Arguments

- mcmc_mat:

  Matrix as extracted from Stan.

- data_list_d, data_list_n:

  Unused dimensions from the Stan input data.

- model_name:

  The coded model name, as from mm_name, giving the model structure.

- keep_mcmc:

  Logical. If TRUE, the Stan output object will be saved. Be careful;
  these can be big, and a run with many models might overwhelm R's
  memory.

- runmcmc_out:

  Fitted object from the selected Stan interface.

## Value

A named list of summary tables grouped by parameter dimensions. When
requested, the `mcmcfit` element holds the fit.
