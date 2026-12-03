# Quantile transformer (scikit-learn)

Wraps `sklearn.preprocessing.QuantileTransformer`. Its arguments can be
passed. Requires Python with the module named below, reachable through
reticulate. Set `python_address` to choose the Python executable; see
[`python_setup`](https://genpack.github.io/rml/reference/python_setup.md)
and
[`vignette("rml-troubleshooting")`](https://genpack.github.io/rml/articles/rml-troubleshooting.md)
if the module is not found.

Inherits from
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md).

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = MAP.SKLEARN.QT(n_quantiles = 100L)
m$fit(X, y)
head(m$predict(X))
} # }
```
