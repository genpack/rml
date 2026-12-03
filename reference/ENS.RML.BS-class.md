# Binary supervisor ensembler

Combines two binary classifiers (the `pupils`) by learning, row by row,
which one to trust. For each training row the pupil to follow is the one
with the higher probability if `y = 1` and the one with the lower
probability if `y = 0`. A supervisor classifier learns this choice from
the other input columns, and at prediction the output of the chosen
pupil is returned.

The pupils are normally given as transformers, together with a
[`MAP.RML.IDT-class`](https://genpack.github.io/rml/reference/MAP.RML.IDT-class.md)
transformer that passes the raw features the supervisor learns from.

Inherits from
[`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `pupils`:

  Names of the two input columns holding the pupils' probabilities.
  Default: the output columns of the classifier transformers.

- `model_class`:

  Class of the supervisor classifier. Default `'CLS.XGBOOST'`.

- `model_config`:

  `list` of arguments of the supervisor classifier.

## Examples

``` r
set.seed(1)
X = data.frame(a = rnorm(1000), b = rnorm(1000))
y = as.numeric(runif(1000) < plogis(ifelse(X$b > 0, 2*X$a, -X$a)))
m = ENS.RML.BS(transformers = list(CLS.STATS.LR(name = 'p1', features.include = 'a'),
                                   CLS.XGBOOST(name = 'p2', nrounds = 20),
                                   MAP.RML.IDT(name = 'raw')),
               model_config = list(nrounds = 20, max_depth = 2))
m$fit(X, y)
#> 
#>  Fitting model p1 of type Binary Classifier: Logistic Regression ... Done!
#>  Fitting model p2 of type Binary Classifier: Extreme Gradient Boosting ... Done!
#>  Fitting model raw of type Mapper: Identity ... Done!
#>  Generate output column(s) from model p1 ... Done! 
#> 
#>  Generate output column(s) from model p2 ... Done! 
#> 
#>  Generate output column(s) from model raw ... Done! 
head(m$predict(X))
#> 
#>  Generate output column(s) from model p1 ... Done! 
#> 
#>  Generate output column(s) from model p2 ... Done! 
#> 
#>  Generate output column(s) from model raw ... Done! 
#>   BSUP33311_probs
#> 1       0.3146224
#> 2       0.7205412
#> 3       0.7566425
#> 4       0.9645649
#> 5       0.4204254
#> 6       0.8957799
```
