# Large margin nearest neighbour projection (pylmnn)

Learns a linear projection with the Python package pylmnn. Requires
Python with the module named below, reachable through reticulate. Set
`python_address` to choose the Python executable; see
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

- `num_components`:

  Output dimension. Default 5.

- `num_neighbors`:

  Neighbours. Default 10.

- `epochs`:

  Maximum iterations. Default 100.

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = MAP.PYLMNN.LMNN(num_components = 2)
m$fit(X, y)
head(m$predict(X))
} # }
```
