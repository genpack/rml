# Optimal binary binner

Splits each numeric column at the cut point that maximises the
chi-square association with the binary target and returns 0/1 per
column. Importance is the strength of that association.

Inherits from
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md).

## Examples

``` r
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = BIN.RML.OBB()
m$fit(X, y)
head(m$predict(X))
#>   OBB57077_a OBB57077_b
#> 1          1          1
#> 2          1          0
#> 3          0          1
#> 4          1          1
#> 5          1          0
#> 6          0          1
```
