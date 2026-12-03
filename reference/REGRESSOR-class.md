# Abstract base class of regressors

Regressors predict a numeric target. Every regressor supports gradient
transformers: it is trained on the residual `y - g`, where g is the
aggregated gradient transformer output, and g is added back at
prediction. Inherit from this class to write your own regressor.

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `metrics`:

  Default metrics of `performance()`, default `'mae'`.

- `sig_level`:

  Significance level used by some subclasses. Default 0.05.

- `sfs.enabled`:

  Stepwise feature selection where supported. Default FALSE.

## Plotters

Every regressor inherits these methods. Charts are interactive plotly
widgets when plotly is installed, otherwise base graphics (argument
`plotter`, see
[`rml_charts`](https://genpack.github.io/rml/reference/rml_charts.md)):

- `plot.actual_vs_predicted(X, y)`:

  Scatter of actual against predicted values with the diagonal.

- `plot.residuals(X, y, against = NULL)`:

  Residuals against the prediction, or against column `against` of `X`,
  with a trend line.

- `plot.residual_distribution(X, y, kind = 'histogram')`:

  Histogram or density of the residuals, with the normal curve.

- `plot.variance_explained(X, y, kind = 'pie')`:

  Share of the variance of `y` explained by each boosting stage (base
  models, then this model) and the share left unexplained, as a ring
  (`'pie'`) or a 100% bar.

- `plot.stages(X, y, metric)`:

  Score after each boosting stage.

- `plot.learning_curve(X, y, metric, X_train, y_train)`:

  Score against the number of trees (`REG.XGBOOST`, `REG.RANGER.RF`) or
  epochs (`REG.KERAS.DNN`).

Helpers behind them: `prediction_frame(X, y)` (actual, predicted,
residual), `info.stages(X)` (predictions after each stage) and
`info.variance_explained(X, y)`.

## See also

[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md),
[`plot_metrics`](https://genpack.github.io/rml/reference/plot_metrics.md)

## Examples

``` r
X = data.frame(a = rnorm(200), b = runif(200))
y = 2*X$a + sin(4*X$b) + rnorm(200, sd = 0.1)
m = REG.STATS.LNR(name = 'lm')
m$fit(X, y)
m$performance(X, y, metrics = c('mae', 'rmse'))
#> $mae
#> [1] 0.3683538
#> 
#> $rmse
#> [1] 0.4237597
#> 
m$plot.residuals(X, y, plotter = 'base')
```
