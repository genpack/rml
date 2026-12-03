# Accuracy and F1 between binary vectors

`cross_accuracy` is the share of agreeing elements (or of disagreeing
ones if larger). `cross_f1` is the F1 score of `v1` as prediction of
`v2`. If `v1` is a matrix, the score is computed for each column.

## Usage

``` r
cross_accuracy(v1, v2)

cross_f1(v1, v2)
```

## Arguments

- v1:

  `logical` vector or matrix (predictions).

- v2:

  `logical` vector (actual classes).

## Value

`numeric` score(s).
