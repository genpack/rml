# Decision tree classifier (scikit-learn)

Wraps `sklearn.tree.DecisionTreeClassifier` (arguments `max_depth`,
`min_samples_leaf`, ...). Requires Python with the module named below,
reachable through reticulate. Set `python_address` to choose the Python
executable; see
[`python_setup`](https://genpack.github.io/rml/reference/python_setup.md)
and
[`vignette("rml-troubleshooting")`](https://genpack.github.io/rml/articles/rml-troubleshooting.md)
if the module is not found.

Inherits from
[`CLS.SKLEARN-class`](https://genpack.github.io/rml/reference/CLS.SKLEARN-class.md).

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = CLS.SKLEARN.DT(max_depth = 3L)
m$fit(X, y)
head(m$predict(X))
} # }
```
