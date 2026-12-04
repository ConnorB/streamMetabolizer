# Locate or create a writable Stan cache directory

An engine-specific cache option sets the root directory. If the default
location is unavailable, the function tries the session temporary
directory. An unwritable user-specified location raises an error.

## Usage

``` r
stan_cache_directory(engine, cache_key)
```

## Arguments

- engine:

  Cache name for the Stan interface (`"rstan"` or `"cmdstan"`).

- cache_key:

  Subdirectory name that identifies the compilation inputs.

## Value

The path to the writable cache directory.
