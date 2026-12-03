# Logarithm transformer

Outputs `log(x + intercept)` for each numeric column.

Inherits from
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `intercept`:

  Added before taking the log. Default 1.

- `apply_abs`:

  Take the absolute value first. Default TRUE.

## Examples

``` r
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = FNT.RML.LOG()
m$fit(X, y)
head(m$predict(X))
#>   LOG19303_a LOG19303_b
#> 1  0.6774997 0.75402820
#> 2  0.6964004 0.07923916
#> 3  0.1967199 0.13427419
#> 4  0.6237721 0.49904527
#> 5  0.9046806 0.60368250
#> 6  1.1481102 0.03399047
```
