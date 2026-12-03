# Logit transformer

Outputs the logit of each numeric column, after min-max scaling to \[0,
1\] by default.

Inherits from
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `apply_mms`:

  Min-max scale columns first. Default TRUE.

## Examples

``` r
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = FNT.RML.LOGIT()
m$fit(X, y)
head(m$predict(X))
#>     LGT19713_a  LGT19713_b
#> 1  0.539252547 -0.05234193
#> 2  0.368829746 -0.68879291
#> 3 -0.481307339 -0.62053100
#> 4 -0.697705484  0.29834379
#> 5 -0.197823782 -0.57691833
#> 6 -0.009869686 -0.10460912
```
