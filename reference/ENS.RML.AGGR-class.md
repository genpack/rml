# Aggregating ensembler

Outputs a row-wise aggregate (default the mean) of its numeric inputs.
Give it classifiers as transformers to average their probabilities. It
is a classifier, so `return`, thresholds and `performance()` apply.

Inherits from
[`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `aggregator`:

  Name of the aggregate function. Default `'mean'`.

## Examples

``` r
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = ENS.RML.AGGR(verbose = 0, transformers = list(CLS.STATS.LR(name = 'a', features.include = 'a'), CLS.STATS.LR(name = 'b')))
m$fit(X, y)
head(m$predict(X))
#>   AGGR61010_probs
#> 1       0.8200776
#> 2       0.5964078
#> 3       0.4222087
#> 4       0.6840799
#> 5       0.1417011
#> 6       0.6530588
```
