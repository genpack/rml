# K-means cluster binner (scikit-learn)

Wraps `sklearn.cluster.KMeans` on the numeric columns and returns the
cluster label of each row. Requires Python with the module named below,
reachable through reticulate. Set `python_address` to choose the Python
executable; see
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

- `n_clusters`:

  Number of clusters. Default 3.

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = BIN.SKLEARN.KMC(n_clusters = 4)
m$fit(X, y)
head(m$predict(X))
} # }
```
