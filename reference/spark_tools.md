# Optimal splits and scores on Spark tables

Spark (sparklyr) versions of
[`optSplit.chi`](https://genpack.github.io/rml/reference/optimal_split.md),
[`optSplit.f1`](https://genpack.github.io/rml/reference/optimal_split.md),
[`dte`](https://genpack.github.io/rml/reference/optimal_split.md) and
[`scorer`](https://genpack.github.io/rml/reference/scorer.md), computed
inside Spark.

## Usage

``` r
spark.binchisq(tbl, col1, col2)

spark.optSplit.chi(tbl, num_col, cat_col, breaks = 1000, fun = NULL)

spark.dte(tbl, prob_col, label_col, breaks = 1000, fun = NULL)

spark.optSplitColumns.chi(tbl, columns, label_col = "label", fun = NULL)

spark.optSplitColumns.f1(tbl, columns, label_col = "label", fun = NULL)

spark.optSplit.f1(tbl, prob_col, label_col, breaks = 1000, fun = NULL)

spark.scorer(tbl, prediction_col, actual_col)
```

## Arguments

- tbl:

  Spark table.

- col1, col2:

  Columns of the chi-square test.

- num_col, prob_col, prediction_col:

  Score column.

- cat_col, label_col, actual_col:

  Binary label column.

- breaks:

  Number of grid points.

- fun:

  Optional function applied to the score first.

- columns:

  Score columns.

## Value

Same as the non-Spark versions.
