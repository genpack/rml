# Error metrics for numeric predictions

Root mean squared error, mean absolute error and median absolute error
between two numeric vectors (missing values ignored).

## Usage

``` r
rmse(y1, y2)

mae(y1, y2)

medae(y1, y2)
```

## Arguments

- y1:

  `numeric` predictions.

- y2:

  `numeric` actual values.

## Value

`numeric` scalar.

## Examples

``` r
rmse(c(1, 2, 3), c(1, 2, 5))
#> [1] 1.154701
mae(c(1, 2, 3), c(1, 2, 5))
#> [1] 0.6666667
```
