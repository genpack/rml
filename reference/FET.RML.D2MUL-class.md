# Degree-2 multiplier

Outputs the product of every pair of numeric columns, named `<a>_X_<b>`.

Inherits from
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md).

## Examples

``` r
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = FET.RML.D2MUL()
m$fit(X, y)
head(m$predict(X))
#>   D2MUL31944_a_X_a D2MUL31944_a_X_b D2MUL31944_b_X_b
#> 1        1.0555859      -1.62405467     2.498663e+00
#> 2        0.3568719      -0.42249994     5.001968e-01
#> 3        1.3452506      -1.21318815     1.094090e+00
#> 4        1.7774939      -0.34549419     6.715423e-02
#> 5        0.8570235       0.00155973     2.838612e-06
#> 6        1.1545398       1.26312605     1.381925e+00
```
