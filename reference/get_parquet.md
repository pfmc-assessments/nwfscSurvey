# Get Parquet content from a URL

Get Parquet content from a URL

## Usage

``` r
get_parquet(url)
```

## Arguments

- url:

  A string containing a valid URL to pull the data from the data
  warehouse.

## Value

A data frame.

## Details

This function retains its historical name for compatibility, but reads
Parquet data returned by the URL as raw bytes and converts it to a data
frame.

## See also

See all the `pull_*` functions for examples where this function is used,
e.g., [`pull_catch()`](pull_catch.md).

## Author

Chantel Wetzel (via copilot)
