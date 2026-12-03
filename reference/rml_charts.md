# Chart helpers used by rml plotters

Small chart functions shared by the plotter methods of rml models (for
example `plot.residuals()` of
[`REGRESSOR-class`](https://genpack.github.io/rml/reference/REGRESSOR-class.md))
and by
[`plot_metrics`](https://genpack.github.io/rml/reference/plot_metrics.md)
and the other comparison plotters. They are exported so that model
classes written outside rml can draw charts in the same style.

Each function draws with plotly when `plotter = 'plotly'` (default when
plotly is installed; the result is an interactive htmlwidget) or with
base graphics when `plotter = 'base'` (the chart is drawn and its data
is returned invisibly). The default backend can be set with
`options(rml.plotter = 'base')`.

## Usage

``` r
rml_palette(n = 10)

chart_backend(plotter = NULL)

chart_scatter(
  x,
  y,
  group = NULL,
  text = NULL,
  lines = list(),
  title = NULL,
  xlab = NULL,
  ylab = NULL,
  colors = NULL,
  opacity = 0.5,
  show_text = FALSE,
  size = 5,
  plotter = NULL
)

chart_distribution(
  values,
  type = c("density", "histogram"),
  bins = 40,
  normal = FALSE,
  title = NULL,
  xlab = NULL,
  ylab = "density",
  colors = NULL,
  plotter = NULL
)

chart_bar(
  data,
  type = c("group", "stack", "percent"),
  horizontal = TRUE,
  title = NULL,
  xlab = NULL,
  ylab = NULL,
  colors = NULL,
  value_format = "%.3g",
  plotter = NULL
)

chart_lines(
  data,
  title = NULL,
  xlab = NULL,
  ylab = NULL,
  colors = NULL,
  log_x = FALSE,
  hline = NULL,
  markers = FALSE,
  plotter = NULL
)

chart_pie(values, title = NULL, colors = NULL, hole = 0.45, plotter = NULL)

chart_heatmap(
  z,
  title = NULL,
  xlab = NULL,
  ylab = NULL,
  digits = 2,
  plotter = NULL
)
```

## Arguments

- n:

  Number of colours.

- plotter:

  `'plotly'` or `'base'`. Default `getOption('rml.plotter', 'plotly')`;
  falls back to `'base'` when plotly is not installed.

- x, y:

  `numeric` coordinates.

- group:

  Optional grouping vector: one colour per group.

- text:

  Optional hover text per point.

- lines:

  Optional list of reference lines, each a list with `x`, `y`, `name`
  and optional `color`, `dash`.

- title, xlab, ylab:

  Chart title and axis titles.

- colors:

  Colours, one per group. Default `rml_palette()`.

- opacity:

  Opacity of the points.

- show_text:

  `logical` write `text` next to each point (for charts with few
  points).

- size:

  Size of the points.

- values:

  `numeric` vector, or a named list of vectors (one distribution per
  element).

- type:

  `'histogram'` or `'density'` for `chart_distribution`; `'group'`,
  `'stack'` or `'percent'` for `chart_bar`.

- bins:

  Number of histogram bins.

- normal:

  `logical` overlay the normal density with the same mean and standard
  deviation (one distribution only).

- data:

  For `chart_bar`: `data.frame` with columns `category`, `value` and
  optionally `group` (one colour per group) and `label` (text shown on
  the bars). For `chart_lines`: `data.frame` with columns `x`, `y` and
  optionally `group`.

- horizontal:

  `logical` horizontal bars.

- value_format:

  `sprintf` format of the values shown on the bars.

- log_x:

  `logical` logarithmic x axis.

- hline:

  Optional `numeric` value of a dashed horizontal reference line, named
  by its label.

- markers:

  `logical` show points on the lines.

- hole:

  Size of the hole in the middle (0 for a pie, up to 0.9 for a ring).

- z:

  `matrix` of values, with row and column names.

- digits:

  Digits of the values written in the cells.

## Value

A plotly htmlwidget, or (base graphics) the chart data, invisibly.

## Examples

``` r
chart_bar(data.frame(category = c('a', 'b'), value = c(2, 3)), plotter = 'base')

chart_pie(c(explained = 0.8, unexplained = 0.2), plotter = 'base')
```
