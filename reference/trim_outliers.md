# Clip outliers

Replaces outliers (see
[`outlier`](https://genpack.github.io/rml/reference/outlier.md)) of each
column by the largest (or smallest) non-outlier value, or compresses
them logarithmically.

## Usage

``` r
trim_outliers(X, adaptive = F, ...)
```

## Arguments

- X:

  `data.frame` of numeric columns.

- adaptive:

  `logical` compress outliers with `log(1 + excess)` instead of
  clipping.

- ...:

  Passed to
  [`outlier`](https://genpack.github.io/rml/reference/outlier.md):
  `sd_threshold`, `recursive`.

## Value

`data.frame`.

## Examples

``` r
X = data.frame(a = c(rnorm(100), 50))
max(trim_outliers(X)$a)
#> [1] 2.22043
```
