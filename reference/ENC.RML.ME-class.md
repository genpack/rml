# Model encoder: one model per category

For each categorical column, fits a separate model (of class
`model.class`) on the rows of each category value with more than
`min_rows` rows, plus a global model. Each row is scored by the model of
its category (or the global one). Outputs one column per categorical
column.

Inherits from
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `model.class`:

  Class name of the segment models, e.g. `'CLS.STATS.LR'`.

- `model.config`:

  List of arguments for the segment models.

- `min_rows`:

  Minimum rows for a category to get its own model. Default 100.

- `segmentation_features`:

  Categorical columns to segment by. Default all.

## Examples

``` r
X = data.frame(a = rnorm(300), city = sample(c('A', 'B', 'C'), 300, replace = TRUE))
y = as.numeric(X$a + (X$city == 'A') + rnorm(300) > 0)
m = ENC.RML.ME(model.class = 'CLS.STATS.LR', model.config = list(features.include = 'a', verbose = 0), min_rows = 50)
m$fit(X, y)
head(m$predict(X))
#>   ME37460_city
#> 1   0.65718904
#> 2   0.98315335
#> 3   0.85152827
#> 4   0.04891655
#> 5   0.57733137
#> 6   0.11821662
```
