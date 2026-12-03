# K-means cluster binner (stats::kmeans)

Clusters the rows on the numeric columns with `kmeans` and returns the
number of the nearest cluster centre.

Inherits from
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `num_clusters`:

  Number of clusters. Default 5.

## Examples

``` r
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = BIN.KMEANS.KMC(num_clusters = 3)
m$fit(X, y)
head(m$predict(X))
#>   KMC65192_cluster
#> 1                2
#> 2                1
#> 3                2
#> 4                3
#> 5                3
#> 6                1
```
