# Feature encoder: numeric aggregates per category

For each categorical column and each numeric column, outputs the
aggregate (e.g. mean) of the numeric column within the row's category,
as learned in training. Output columns are named
`<categorical>_<numeric>`.

Inherits from
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `aggregator`:

  Name of the aggregate function. Default `'mean'`.

- `categoricals`:

  Categorical columns to use. Default all.

- `action_by_original`:

  Optional function of (aggregate, original value), e.g. a difference,
  applied to each output.

## Examples

``` r
X = data.frame(a = rnorm(300), city = sample(c('A', 'B', 'C'), 300, replace = TRUE))
y = as.numeric(X$a + (X$city == 'A') + rnorm(300) > 0)
m = ENC.RML.FE(aggregator = 'mean')
m$fit(X, y)
head(m$predict(X))
#>   FE69767_city_a
#> 1     0.07828547
#> 2     0.06062752
#> 3     0.03288526
#> 4     0.03288526
#> 5     0.06062752
#> 6     0.03288526
```
