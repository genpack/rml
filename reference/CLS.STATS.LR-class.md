# Logistic regression (stats::glm)

Binomial `glm` on all input columns. Feature importance is derived from
coefficient p-values (1 for p = 0, 0 for p \>= 0.1). Supports gradient
transformers: their log-odds enter the model as an offset, so the
regression learns the correction on top of them. Other `glm` arguments
(`weights`, `control`, ...) can be passed.

Inherits from
[`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md).

## Examples

``` r
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = CLS.STATS.LR(name = 'lr')
m$fit(X, y)
head(m$predict(X))
#>     lr_probs
#> 1 0.01887007
#> 2 0.99861206
#> 3 0.27836274
#> 4 0.97532276
#> 5 0.49878029
#> 6 0.18180254
# a logistic regression boosting an xgboost model, i.e. xgboost boosted by LR (requires the xgboost package):
if(requireNamespace('xgboost', quietly = TRUE)){
  m2 = CLS.STATS.LR(gradient_transformers = list(CLS.XGBOOST(nrounds = 10, verbose = 0)))
  m2$fit(X, y)
}
```
