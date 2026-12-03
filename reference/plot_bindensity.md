# This function plots density of vector `x` for elements for which `y` is 0 in black and another density plot for elements for which `y` is 1 in red.

Outliers are removed first, unless `remove_outliers = FALSE`. Both
densities share one y axis, so neither curve is cut off.

## Usage

``` r
plot_bindensity(
  x,
  y,
  main = "",
  xlab = "",
  labels = c("0", "1"),
  legend = TRUE,
  remove_outliers = TRUE,
  ...
)
```

## Arguments

- x:

  `numeric` vector.

- y:

  binary vector of the same length.

- main:

  `character` chart title. Default is no title.

- xlab:

  `character` x axis label.

- labels:

  `character` names of class 0 and class 1, shown in the legend.

- legend:

  `logical` add a legend? Default `TRUE`.

- remove_outliers:

  `logical` drop outliers of `x` first? Default `TRUE`. Use `FALSE` for
  model scores, whose extreme values matter.

- ...:

  further arguments passed to
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html).
