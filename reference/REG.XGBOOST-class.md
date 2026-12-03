# XGBoost regressor (R xgboost)

Gradient boosted regression trees with
[`xgboost::xgb.train`](https://rdrr.io/pkg/xgboost/man/xgb.train.html).
Booster parameters (`max_depth`, `eta`, `objective`, ...) can be passed.
Missing values are replaced by 0.

Inherits from
[`REGRESSOR-class`](https://genpack.github.io/rml/reference/REGRESSOR-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `nrounds`:

  Number of boosting rounds. Default 100.

## Examples

``` r
X = data.frame(a = rnorm(300), b = runif(300))
y = 2*X$a + sin(4*X$b) + rnorm(300, sd = 0.1)
if(requireNamespace('xgboost', quietly = TRUE)){
  m = REG.XGBOOST(nrounds = 30, max_depth = 3)
  m$fit(X, y)
  head(m$predict(X))
}
#>   XGBREG8718
#> 1  2.2276320
#> 2  0.6870020
#> 3  0.6622460
#> 4 -4.2691975
#> 5  0.5786816
#> 6  0.3347882
```
