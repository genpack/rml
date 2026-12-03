# Score each column against the target

Correlation metrics of each column with `y`, plus summary statistics
when `extra_info = TRUE`.

## Usage

``` r
evaluate_features(X, y, metrics = "gini", extra_info = T, ...)
```

## Arguments

- X:

  `data.frame`.

- y:

  Target.

- metrics:

  Metrics of
  [`correlation`](https://genpack.github.io/rml/reference/correlation.md).

- extra_info:

  `logical` add counts, quantiles, mean, sd and most frequent value.

- ...:

  Passed to
  [`correlation`](https://genpack.github.io/rml/reference/correlation.md).

## Value

`data.frame` with one row per column.
