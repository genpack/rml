# Group columns by number of distinct values

Group columns by number of distinct values

## Usage

``` r
group_features(X, nominals_only = F)
```

## Arguments

- X:

  `data.frame`.

- nominals_only:

  `logical` only consider categorical columns.

## Value

Named `list` of column names: `unique`, `binary`, `triple`, `lest10`,
`lest20`, `lest50`, `numers`.
