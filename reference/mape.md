# Mean absolute percentage error

`mape` is the mean of `|actual - pred|/|actual|` over non-zero actual
values; `geo_mape` uses the geometric mean.

## Usage

``` r
mape(actual, pred)

geo_mape(actual, pred)
```

## Arguments

- actual:

  `numeric` actual values.

- pred:

  `numeric` predictions.

## Value

`numeric` scalar.
