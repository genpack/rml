# James-Stein encoder (category_encoders)

Wraps `category_encoders.james_stein.JamesSteinEncoder`. Its arguments
can be passed. Requires Python with the module named below, reachable
through reticulate. Set `python_address` to choose the Python
executable; see
[`python_setup`](https://genpack.github.io/rml/reference/python_setup.md)
and
[`vignette("rml-troubleshooting")`](https://genpack.github.io/rml/articles/rml-troubleshooting.md)
if the module is not found.

Inherits from
[`ENC.CATEGORY_ENCODERS-class`](https://genpack.github.io/rml/reference/ENC.CATEGORY_ENCODERS-class.md).

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(300), city = sample(c('A', 'B', 'C'), 300, replace = TRUE))
y = as.numeric(X$a + (X$city == 'A') + rnorm(300) > 0)
m = ENC.CATEGORY_ENCODERS.JSTN()
m$fit(X, y)
head(m$predict(X))
} # }
```
