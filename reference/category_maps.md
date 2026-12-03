# Category grouping maps

Used by
[`BIN.RML.GROUPER-class`](https://genpack.github.io/rml/reference/BIN.RML.GROUPER-class.md):
`fit_map_new` learns a grouping of the values of categorical columns,
`predict_map` applies it.

## Usage

``` r
fit_map_new(X, y, cats, encoding = "target_ratio")

predict_map(X, maplist)
```

## Arguments

- X:

  `data.frame`.

- y:

  Binary target.

- cats:

  Categorical column names.

- encoding:

  `'target_ratio'` or `'flasso'`.

- maplist:

  Output of `fit_map_new`.

## Value

A list of maps, or the mapped `data.frame`.
