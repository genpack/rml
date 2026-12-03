# Identity mapper

Returns its input columns unchanged. Use it as a transformer to give the
parent model the raw columns alongside the outputs of other
transformers; combine with `features.include` to pass only some columns.

Inherits from
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md).

## Examples

``` r
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = MAP.RML.IDT(features.include = 'a')
m$fit(X, y)
head(m$predict(X))
#>   IDT87468_a
#> 1  1.4589627
#> 2  0.6345931
#> 3  1.8166802
#> 4 -0.3202819
#> 5  1.4378645
#> 6 -1.9012515
```
