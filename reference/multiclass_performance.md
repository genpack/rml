# Performance of a multi-class classifier

Scores class probabilities against the true labels.

## Usage

``` r
multiclass_performance(probs, y, metrics = "log_loss")
```

## Arguments

- probs:

  `data.frame` or `matrix` of class probabilities, one column per class,
  named by class label.

- y:

  Vector of true labels.

- metrics:

  Any of `'accuracy'`, `'log_loss'` (multinomial), `'brier'`
  (multi-class Brier score), `'f1'` (macro-averaged F1 of the most
  likely class), `'auc'` (macro-averaged one-vs-rest AUC) and `'gini'`
  (`2*auc - 1`).

## Value

A number for one metric, otherwise a named `list`.

## Examples

``` r
P = data.frame(a = c(0.7, 0.2, 0.1), b = c(0.2, 0.5, 0.3), c = c(0.1, 0.3, 0.6))
multiclass_performance(P, c('a', 'b', 'c'), metrics = c('accuracy', 'log_loss'))
#> $accuracy
#> [1] 1
#> 
#> $log_loss
#> [1] 0.5202159
#> 
```
