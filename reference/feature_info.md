# Summary statistics of columns

Statistics used in the feature table of a model when
`eda.enabled = TRUE`. Numeric columns get raw moments `M1..M4`, missing,
value and distinct counts and quantiles; categorical columns get counts
and example values.

## Usage

``` r
feature_info_numeric(X, probs = seq(0, 1, 0.25))

feature_info_categorical(X)
```

## Arguments

- X:

  `data.frame` (or WIDETABLE).

- probs:

  Quantile probabilities.

## Value

`data.frame` with one row per column, `fname` holding the column name.
