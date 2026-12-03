# Bucket sums and counts

Cuts `df` into quantile buckets of each column of `variable_set_1` and
reports, for each column of `variable_set_2`, the bucket sum and count
and their cumulative values.

## Usage

``` r
bucket_moments(df, variable_set_1, variable_set_2, ncuts = 100)
```

## Arguments

- df:

  `data.frame`.

- variable_set_1:

  Columns used to make the buckets.

- variable_set_2:

  Columns summed in each bucket.

- ncuts:

  Number of quantile buckets.

## Value

`data.frame` with one row per bucket and pair of columns.
