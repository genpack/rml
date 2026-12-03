# Optimal binary split of a score

Finds the cut point of a numeric column that best separates a binary
label: by chi-square association (`optSplit.chi`) or by F1 score
(`optSplit.f1`). The `Columns` versions do this for several columns.
`dte` returns the confusion table for a grid of cut points.

## Usage

``` r
optSplit.chi(tbl, num_col, cat_col, fun = NULL)

optSplitColumns.f1(df, columns = NULL, label_col = "label", fun = NULL)

optSplitColumns.chi(
  df,
  columns = numerics(df),
  label_col = "label",
  fun = NULL
)

dte(df, prob_col, label_col, breaks = 1000, fun = NULL)

optSplit.f1(df, prob_col, label_col, breaks = 1000, fun = NULL)
```

## Arguments

- tbl, df:

  `data.frame` holding the columns.

- num_col, prob_col:

  Name of the numeric (score) column.

- cat_col, label_col:

  Name of the binary label column.

- fun:

  Optional function applied to the score first.

- columns:

  Names of the numeric columns to split.

- breaks:

  Number of grid points.

## Value

`list` (one column) or `data.frame` (several columns) with the cut point
(`split`) and its score.
