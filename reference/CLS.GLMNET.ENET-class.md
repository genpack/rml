# Elastic net logistic regression (glmnet)

Penalised logistic regression from
[`glmnet::cv.glmnet`](https://glmnet.stanford.edu/reference/cv.glmnet.html):
binomial for binary targets, multinomial for multi-class targets. The
penalty `lambda` is chosen by cross-validation. Numeric features only.

Supports gradient transformers for binary and multi-class targets: their
output (log-odds, or one softmax margin per class) enters as an offset,
so the regression learns a correction on top of it.

Inherits from
[`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models). Other arguments of
[`glmnet::glmnet`](https://glmnet.stanford.edu/reference/glmnet.html)
and
[`glmnet::cv.glmnet`](https://glmnet.stanford.edu/reference/cv.glmnet.html)
(`nlambda`, `type.measure`, `type.multinomial`, ...) can be passed.

- `alpha`:

  Elastic net mixing: 1 (default) lasso, 0 ridge.

- `lambda_rule`:

  `'lambda.min'` (default) or `'lambda.1se'`.

- `nfolds`:

  Folds of the cross-validation choosing lambda. Default 5.

## Examples

``` r
if (FALSE) { # \dontrun{
m = CLS.GLMNET.ENET(name = 'enet', alpha = 0.5)
m$fit(iris[1:4], iris$Species)
head(m$predict(iris[1:4]))
} # }
```
