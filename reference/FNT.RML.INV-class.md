# Inverse transformer

Outputs `1/x` for each numeric column, with values beyond `trim`
replaced by the largest value within it.

Inherits from
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `trim`:

  Absolute limit of the output. Default 10000.

## Examples

``` r
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = FNT.RML.INV()
m$fit(X, y)
head(m$predict(X))
#>    INV80465_a INV80465_b
#> 1   1.8494075  4.6212633
#> 2 -11.2026607 -0.7929349
#> 3  -1.4041606  0.5030260
#> 4   1.9832961  1.0180140
#> 5  -9.3770748 -3.2592369
#> 6  -0.3870429 -0.7615198
```
