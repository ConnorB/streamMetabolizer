# Test write access to a cache directory

Test write access to a cache directory

## Usage

``` r
cache_dir_is_writable(cache_dir)
```

## Arguments

- cache_dir:

  Directory path. The function attempts to create missing directories
  along the path.

## Value

`TRUE` if the directory exists and permits writes, otherwise `FALSE`.
