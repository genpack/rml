# Fit, score and rank a list of models

Fits each model on the training set, predicts the test set and scores
the predictions.

## Usage

``` r
service_models(
  modlist,
  X_train,
  y_train,
  X_test,
  y_test,
  num_cores = 1,
  metrics = "gini",
  quantiles = NULL,
  reported_parameters = character()
)
```

## Arguments

- modlist:

  `list` of models.

- X_train, y_train:

  Training data.

- X_test, y_test:

  Test data.

- num_cores:

  Cores for fitting and prediction.

- metrics:

  Metrics of
  [`correlation`](https://genpack.github.io/rml/reference/correlation.md);
  the first ranks the models.

- quantiles:

  Optional quantiles for threshold-based metrics.

- reported_parameters:

  Config names added to the results table.

## Value

`list(best_model, best_performance, results)`.
