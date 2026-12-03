# Computes actual performance scores assuming the test set is down-sampled for class 0, by 'weight' times The precision is expected to be lower than scorer, but recall remains the same.

Computes actual performance scores assuming the test set is down-sampled
for class 0, by 'weight' times The precision is expected to be lower
than scorer, but recall remains the same.

## Usage

``` r
scorer_downsampled(tbl, prediction_col, actual_col, weight = 2)
```

## Arguments

- tbl:

  `data.frame`.

- prediction_col, actual_col:

  Column names of predicted and actual binary classes.

- weight:

  Down-sampling factor of class 0.
