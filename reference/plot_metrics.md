# Compare models in charts

Charts comparing fitted models on the same rows:

- `plot_metrics`:

  Bar chart of one or more metrics per model (see
  [`correlation`](https://genpack.github.io/rml/reference/correlation.md)
  for the metrics).

- `plot_variance_explained`:

  100% bars: the share of the variance of `y` each model explains
  (R-squared) and the share it leaves unexplained. A model with gradient
  transformers is split into its boosting stages, so the bar shows how
  much each base model and each booster adds.

- `plot_residual_distributions`:

  Overlaid densities (or histograms) of the residuals of each model.

- `plot_metric_vs_time`:

  Each model as a point: fitting time against a metric.

Charts are plotly widgets when plotly is installed, otherwise base
graphics (see
[`rml_charts`](https://genpack.github.io/rml/reference/rml_charts.md)).

## Usage

``` r
plot_metrics(
  models,
  X,
  y,
  metrics = c("mae", "rmse"),
  predictions = NULL,
  sort = TRUE,
  title = NULL,
  plotter = NULL
)

plot_variance_explained(
  models,
  X,
  y,
  predictions = NULL,
  title = NULL,
  plotter = NULL
)

plot_residual_distributions(
  models,
  X,
  y,
  predictions = NULL,
  type = c("density", "histogram"),
  title = NULL,
  plotter = NULL
)

plot_metric_vs_time(models, X, y, metric = "mae", title = NULL, plotter = NULL)

plot_importance(
  models,
  features = NULL,
  scale = TRUE,
  title = NULL,
  plotter = NULL
)
```

## Arguments

- models:

  Named `list` of fitted models (names default to the model names), or
  one model.

- X:

  `data.frame` of the rows to score, usually test rows.

- y:

  Target of those rows.

- metrics, metric:

  Metric names; for `plot_metric_vs_time` one metric.

- predictions:

  Optional named `list` of prediction vectors shown next to the models,
  for example references such as the training mean or the true signal.

- sort:

  `logical` order the models from best to worst by the first metric.

- title:

  Chart title.

- plotter:

  `'plotly'` or `'base'`, see
  [`rml_charts`](https://genpack.github.io/rml/reference/rml_charts.md).

- type:

  `'density'` or `'histogram'`.

- features:

  Columns to show; default all features used by any of the models.

- scale:

  `logical` divide each model's importance by its maximum, so models
  that measure importance differently can be compared.

## Value

A plotly htmlwidget, or (base graphics) the chart data, invisibly.

## Examples

``` r
X = data.frame(a = rnorm(300), b = runif(300))
y = 2*X$a + sin(4*X$b) + rnorm(300, sd = 0.1)
m1 = REG.STATS.LNR(name = 'lm'); m1$fit(X, y)
plot_metrics(list(lm = m1), X, y, metrics = c('mae', 'rmse'), plotter = 'base')

plot_variance_explained(list(lm = m1), X, y, plotter = 'base')
```
