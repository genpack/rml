# XGBoost classifier (Python xgboost)

Wraps `xgboost.XGBClassifier` through reticulate (arguments
`n_estimators`, `max_depth`, `learning_rate`, ...). For the R xgboost
package use
[`CLS.XGBOOST-class`](https://genpack.github.io/rml/reference/CLS.XGBOOST-class.md).
Requires Python with the module named below, reachable through
reticulate. Set `python_address` to choose the Python executable; see
[`python_setup`](https://genpack.github.io/rml/reference/python_setup.md)
and
[`vignette("rml-troubleshooting")`](https://genpack.github.io/rml/articles/rml-troubleshooting.md)
if the module is not found.

Inherits from
[`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `n_jobs`:

  Number of threads (converted to integer).

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = CLS.SKLEARN.XGB(n_estimators = 50L, max_depth = 3L)
m$fit(X, y)
head(m$predict(X))
} # }
```
