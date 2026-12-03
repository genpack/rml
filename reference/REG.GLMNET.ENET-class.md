# Elastic net regression (glmnet)

Penalised linear regression with
[`glmnet::cv.glmnet`](https://glmnet.stanford.edu/reference/cv.glmnet.html):
lasso (`alpha = 1`, default), ridge (`alpha = 0`) or a mix. The penalty
is chosen by cross-validation. Numeric features only. Feature importance
is the absolute coefficient of the standardised feature.

Inherits from
[`REGRESSOR-class`](https://genpack.github.io/rml/reference/REGRESSOR-class.md).

## Configuration

- `alpha`:

  Mix of lasso (1) and ridge (0). Default 1.

- `lambda_rule`:

  `'lambda.min'` (default, the best cross-validated penalty) or
  `'lambda.1se'` (the largest penalty within one standard error of it).

- `nfolds`:

  Number of cross-validation folds. Default 5.

Other arguments of
[`glmnet::glmnet`](https://glmnet.stanford.edu/reference/glmnet.html)
can be given by name.

## Examples

``` r
X = data.frame(a = rnorm(300), b = runif(300), c = rnorm(300))
y = 2*X$a + sin(4*X$b) + rnorm(300, sd = 0.1)
if(requireNamespace('glmnet', quietly = TRUE)){
  m = REG.GLMNET.ENET(alpha = 0.5)
  m$fit(X, y)
  head(m$predict(X))
}
#>   ENETREG11944
#> 1    2.5323406
#> 2    1.5699897
#> 3    2.8899307
#> 4   -2.0209111
#> 5    0.3870325
#> 6    4.1100063
```
