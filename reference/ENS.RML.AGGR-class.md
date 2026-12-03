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
#>   AGGR29357_probs
#> 1       0.8181133
#> 2       0.3274278
#> 3       0.1310155
#> 4       0.4641630
#> 5       0.3680559
#> 6       0.6653340
```
