# This function gets a data.frame and replaces each cell with its rank among all the cells in its column.

This function gets a data.frame and replaces each cell with its rank
among all the cells in its column.

## Usage

``` r
ranker(X)
```

## Arguments

- X:

  `data.frame` or `matrix`: Input table to be ranked

## Value

`data.frame` containing ranked values. Suffix `_rank` is added to each
column header.
