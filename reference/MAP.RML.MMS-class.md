# Min-max scaler

Maps each numeric column to `(x - min)/(max - min)` with the training
minimum and maximum. Missing and undefined values become 0.

Inherits from
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md).

## Examples

``` r
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = MAP.RML.MMS()
m$fit(X, y)
head(m$predict(X))
#>   MMS22810_a MMS22810_b
#> 1  0.2687539  0.4881935
#> 2  0.6925981  0.8177148
#> 3  0.6214230  0.3966704
#> 4  0.1134566  0.6269646
#> 5  0.3482963  0.6829370
#> 6  0.7319017  0.0000000
```
