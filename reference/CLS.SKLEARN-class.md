# Wrapper for scikit-learn binary classifiers

Superclass of scikit-learn classifiers: fits
`sklearn.<model.module>.<model.class>` and returns
`predict_proba()[, 2]`. Requires Python with the module named below,
reachable through reticulate. Set `python_address` to choose the Python
executable; see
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

- `model.module`:

  sklearn sub-module.

- `model.class`:

  sklearn classifier class.

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = CLS.SKLEARN(model.module = 'naive_bayes', model.class = 'GaussianNB')
m$fit(X, y)
head(m$predict(X))
} # }
```
