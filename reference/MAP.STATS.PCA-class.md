# Principal component analysis (stats::prcomp)

Projects the numeric columns on their first principal components.

Inherits from
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `num_components`:

  Number of components returned. Default 5.

- `center`:

  Center columns. Default TRUE.

- `scale`:

  Scale columns to unit variance. Default TRUE.

## Examples

``` r
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = MAP.STATS.PCA(num_components = 2)
m$fit(X, y)
head(m$predict(X))
#>   PRC71422_CMP1 PRC71422_CMP2
#> 1    -1.5983166    -0.3151186
#> 2    -0.9261586     0.4595732
#> 3     0.5025114    -0.6728650
#> 4    -0.8358388     0.5978313
#> 5     0.3982223    -0.5988034
#> 6    -1.1919547    -0.1651372
```
