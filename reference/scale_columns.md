# Scale columns

Returns `(X[[col]] - center)/scale` for each column; missing and
infinite results become 0.

## Usage

``` r
scale_columns(X, columns, center, scale)
```

## Arguments

- X:

  `data.frame`.

- columns:

  Column names.

- center:

  `numeric` centre per column.

- scale:

  `numeric` scale per column.

## Value

`data.frame`.
