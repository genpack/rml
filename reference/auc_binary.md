# Area under the ROC curve

AUC of a numeric score for binary labels, computed with the Mann-Whitney
statistic (ties count half). Gini is `2*AUC - 1`.

## Usage

``` r
auc_binary(score, labels)
```

## Arguments

- score:

  `numeric` score, higher meaning more likely class 1.

- labels:

  `numeric` or `logical` binary labels.

## Value

`numeric` AUC between 0 and 1, or `NA` if only one class is present.

## Examples

``` r
auc_binary(c(0.1, 0.4, 0.35, 0.8), c(0, 0, 1, 1))
#> [1] 0.75
```
