# Custom xgboost evaluation functions

Evaluation functions for `feval` of
[`CLS.XGBOOST-class`](https://genpack.github.io/rml/reference/CLS.XGBOOST-class.md):
gini, accuracy, log loss and lift of the predicted log-odds.

## Usage

``` r
pmg_accuracy(preds, dtrain)

pmg_gini(preds, dtrain)

pmg_logloss(preds, dtrain)

pmg_lift(preds, dtrain)
```

## Arguments

- preds:

  Predicted log-odds.

- dtrain:

  `xgb.DMatrix` with labels.

## Value

`list(metric = , value = )`.
