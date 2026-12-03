# One-hot encoder (fastDummies)

Creates one 0/1 column per value of each categorical column with between
3 and `max_domain` distinct values.

Inherits from
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md).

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
m = ENC.FASTDUMMIES.OHE()
m$fit(X, y)
head(m$predict(X))
} # }
```
