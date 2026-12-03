# XGBoost classifier (R xgboost)

Gradient boosted trees with
[`xgboost::xgb.train`](https://rdrr.io/pkg/xgboost/man/xgb.train.html).
Any booster parameter (`max_depth`, `eta`, `subsample`,
`colsample_bytree`, `scale_pos_weight`, ...) can be passed. Works with
xgboost 1.x and 3.x. Supports gradient transformers: their log-odds are
set as the base margin of the training data.

Inherits from
[`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `nrounds`:

  Number of boosting rounds. Default 100.

- `objective`:

  Default `'binary:logistic'`.

- `nthread`:

  Threads. Default 1.

- `early_stopping_rounds`:

  Stop when the validation metric has not improved for this many rounds
  (uses `cv.set`).

- `show_progress`:

  Print evaluation progress. Default FALSE.

- `print_every_n`:

  Default 1.

- `eval_metric`:

  Evaluation metric when progress or early stopping is on. Default
  `'auc'`.

- `obj`:

  Custom objective function.

- `feval`:

  Custom evaluation function, e.g.
  [`pmg_gini`](https://genpack.github.io/rml/reference/xgboost_eval_functions.md).

- `maximize`:

  Whether `feval` is maximised.

- `xgb_model`:

  Model to continue training from.

- `callbacks`:

  List of xgboost callbacks.

- `save_period, save_name`:

  Periodic saving during training.

## Examples

``` r
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
if(requireNamespace('xgboost', quietly = TRUE)){
  m = CLS.XGBOOST(nrounds = 20, max_depth = 3, eta = 0.2, verbose = 0)
  m$fit(X, y)
  head(m$predict(X))
}
#>   XGB89161_probs
#> 1     0.91639149
#> 2     0.89152706
#> 3     0.75167535
#> 4     0.76274226
#> 5     0.04667994
#> 6     0.80952781
```
