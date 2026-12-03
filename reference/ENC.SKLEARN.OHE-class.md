# One-hot encoder (scikit-learn)

Wraps `sklearn.preprocessing.OneHotEncoder` for categorical columns with
at most `max_domain` distinct values. Values are encoded as text, values
not seen in training give all-zero rows (`handle_unknown = 'ignore'`),
and output columns are named `<column>_<value>`. Requires Python with
the module named below, reachable through reticulate. Set
`python_address` to choose the Python executable; see
[`python_setup`](https://genpack.github.io/rml/reference/python_setup.md)
and
[`vignette("rml-troubleshooting")`](https://genpack.github.io/rml/articles/rml-troubleshooting.md)
if the module is not found.

Inherits from
[`TRM.SKLEARN-class`](https://genpack.github.io/rml/reference/TRM.SKLEARN-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `max_domain`:

  Maximum number of distinct values of an encoded column. Default 25.

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(300), city = sample(c('A', 'B', 'C'), 300, replace = TRUE))
y = as.numeric(X$a + (X$city == 'A') + rnorm(300) > 0)
m = ENC.SKLEARN.OHE()
m$fit(X, y)
head(m$predict(X))
} # }
```
