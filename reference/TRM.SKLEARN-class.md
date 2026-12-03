# Wrapper for scikit-learn transformers and models

Superclass of all scikit-learn based classes. It creates
`sklearn.<model.module>.<model.class>` with the non-reserved config
arguments, fits it on the numeric matrix of the input and calls its
[`transform()`](https://rdrr.io/r/base/transform.html) method at
prediction. Python models are saved with joblib by
[`model_save()`](https://genpack.github.io/rml/reference/model_save.md).
Requires Python with the module named below, reachable through
reticulate. Set `python_address` to choose the Python executable; see
[`python_setup`](https://genpack.github.io/rml/reference/python_setup.md)
and
[`vignette("rml-troubleshooting")`](https://genpack.github.io/rml/articles/rml-troubleshooting.md)
if the module is not found.

Inherits from
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `model.module`:

  sklearn sub-module, e.g. `'preprocessing'`.

- `model.class`:

  sklearn class, e.g. `'StandardScaler'`.

- `python_address`:

  Path of the Python executable.

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = TRM.SKLEARN(model.module = 'preprocessing', model.class = 'StandardScaler')
m$fit(X, y)
head(m$predict(X))
} # }
```
