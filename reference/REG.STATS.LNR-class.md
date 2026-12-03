# Linear regression (stats::lm)

Ordinary least squares with `lm` on numeric features. Collinear features
are removed until no coefficient is undefined. Feature importance is
derived from coefficient p-values.

Inherits from
[`REGRESSOR-class`](https://genpack.github.io/rml/reference/REGRESSOR-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `sfs.enabled`:

  Run stepwise feature selection before fitting. Default FALSE.

## Examples

``` r
X = data.frame(a = rnorm(300), b = runif(300))
y = 2*X$a + sin(4*X$b) + rnorm(300, sd = 0.1)
m = REG.STATS.LNR()
m$fit(X, y)
head(m$predict(X))
#>       LNR1723
#> 1 -1.96991184
#> 2  1.04903647
#> 3  0.74508509
#> 4 -0.56569025
#> 5 -0.21074630
#> 6  0.05254518
```
