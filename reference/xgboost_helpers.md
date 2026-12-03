# xgboost helpers

Build an `xgb.DMatrix` (with optional base margin) and call `xgb.train`
with the argument names of the installed xgboost version (1.x or 3.x).

## Usage

``` r
xgb_dmatrix(X, label = NULL, base_margin = NULL)

xgb_train(params, data, nrounds, evals = list(), obj = NULL, feval = NULL, ...)
```

## Arguments

- X:

  `data.frame` or matrix of numeric features.

- label:

  Target vector.

- base_margin:

  Optional starting log-odds (or raw score) per row.

- params:

  Booster parameters.

- data:

  `xgb.DMatrix`.

- nrounds:

  Boosting rounds.

- evals:

  Named list of DMatrix objects to evaluate on.

- obj:

  Custom objective function.

- feval:

  Custom evaluation function.

- ...:

  Other arguments of `xgb.train`.

## Value

An `xgb.DMatrix` or a trained booster.
