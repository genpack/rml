# Use this function to get correlation of two vectors with various metrics.

Use this function to get correlation of two vectors with various
metrics.

## Usage

``` r
correlation(x, y, metrics = "pearson", threshold = NULL, quantiles = NULL)
```

## Arguments

- x:

  `vector or table` first vector. If a table or matrix is passed,
  correlation is measured for each column of the table.

- y:

  `vector` second vector (must have the same number of elements/rows as
  vector/table `x`)

- metrics:

  `character` specifying which metrics you desire to be computed. Valid
  values are
  `pearson, log_loss, aurc, gini, mae, rmse, medae, r_squared, mape, geo_mape, tp, fn, fp, tn, tpr, fnr, fpr, tnr, ppv, fdr, npv, pt, ts, csi, ba, recall, sensitivity, hit_rate, miss_rate, f1, specificity, selectivity, fall_out, precision, accuracy, fmi, informedness, markedness, mcc, for, lift, optsplit.chi, optsplit.f1`

- threshold:

  `numeric` cut point turning `x` into binary predictions for
  threshold-based metrics (tp, f1, ...).

- quantiles:

  `numeric` alternative to `threshold`: cut points are these quantiles
  of `x`.

## Value

`list` The values of specified correlation metrics between two given
vectors by the specified metrics.
