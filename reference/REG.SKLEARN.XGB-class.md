# XGBoost regressor (Python xgboost)

Wraps `xgboost.XGBRegressor` through reticulate. Requires Python with
the module named below, reachable through reticulate. Set
`python_address` to choose the Python executable; see
[`python_setup`](https://genpack.github.io/rml/reference/python_setup.md)
and
[`vignette("rml-troubleshooting")`](https://genpack.github.io/rml/articles/rml-troubleshooting.md)
if the module is not found.

Inherits from
[`REGRESSOR-class`](https://genpack.github.io/rml/reference/REGRESSOR-class.md).

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(300), b = runif(300))
y = 2*X$a + sin(4*X$b) + rnorm(300, sd = 0.1)
m = REG.SKLEARN.XGB(n_estimators = 50L)
m$fit(X, y)
head(m$predict(X))
} # }
```
