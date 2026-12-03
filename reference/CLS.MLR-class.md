# Any mlr classification learner

Wraps an mlr learner
(`mlr::makeLearner(model_type, predict.type = 'prob')`).

Inherits from
[`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `model_type`:

  mlr learner name, e.g. `'classif.randomForest'`. Default
  `'classif.gbm'`.

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = CLS.MLR(model_type = 'classif.logreg')
m$fit(X, y)
head(m$predict(X))
} # }
```
