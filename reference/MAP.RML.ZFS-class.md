# Z-factor (standard) scaler

Maps each numeric column to `(x - mean)/sd` with the training mean and
standard deviation. Missing and undefined values become 0.

Inherits from
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md).

## Examples

``` r
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = MAP.RML.ZFS()
m$fit(X, y)
head(m$predict(X))
#>   ZFS38416_a ZFS38416_b
#> 1 -0.9562414 -1.2358250
#> 2  1.0015724  1.4700748
#> 3  0.1861338 -0.8995164
#> 4  1.1189997 -1.3783405
#> 5  1.5386696 -0.6213658
#> 6 -0.1168460  0.1724363
```
