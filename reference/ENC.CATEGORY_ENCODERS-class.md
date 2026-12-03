# Wrapper for encoders of the Python package category_encoders

Superclass of the category_encoders based classes. Encodes categorical
(character, factor, integer) columns. Requires Python with the module
named below, reachable through reticulate. Set `python_address` to
choose the Python executable; see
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

  category_encoders sub-module.

- `model.class`:

  Encoder class.

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(300), city = sample(c('A', 'B', 'C'), 300, replace = TRUE))
y = as.numeric(X$a + (X$city == 'A') + rnorm(300) > 0)
m = ENC.CATEGORY_ENCODERS(model.module = 'target_encoder', model.class = 'TargetEncoder')
m$fit(X, y)
head(m$predict(X))
} # }
```
