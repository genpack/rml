# Logistic regression (scikit-learn)

Wraps `sklearn.linear_model.LogisticRegression` (arguments `C`,
`penalty`, `solver`, ...). Uses numeric features only. Feature
importance is the absolute coefficient scaled by the feature's standard
deviation. Requires Python with the module named below, reachable
through reticulate. Set `python_address` to choose the Python
executable; see
[`python_setup`](https://genpack.github.io/rml/reference/python_setup.md)
and
[`vignette("rml-troubleshooting")`](https://genpack.github.io/rml/articles/rml-troubleshooting.md)
if the module is not found.

`max_iter` defaults to 1000 (scikit-learn's default is 100). If
scikit-learn still warns that `lbfgs failed to converge`, scale the
features, for example with `transformers = list(MAP.RML.ZFS())`, or
raise `max_iter`.

Inherits from
[`CLS.SKLEARN-class`](https://genpack.github.io/rml/reference/CLS.SKLEARN-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `max_iter`:

  Maximum solver iterations. Default 1000.

- other:

  Any argument of `LogisticRegression`. Whole numbers are passed to
  Python as integers, so `max_iter = 500` works.

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = CLS.SKLEARN.LR(config = list(C = 0.5))  # C goes in config: C = would match new()'s Class argument
m$fit(X, y)
head(m$predict(X))
} # }
```
