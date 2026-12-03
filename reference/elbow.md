# Use this function to find the best number of clusters

Use this function to find the best number of clusters

## Usage

``` r
elbow(
  M,
  max.num.clusters = 25,
  metric = "euclidean",
  doPlot = T,
  num.clusters = NULL,
  bnc_method = "jump_threshold",
  ...
)
```

## Arguments

- M:

  A matrix containing vectors for clustering. Each row defines a vector.

- max.num.clusters:

  maximum number of clusters

- metric:

  Either 'euclidean' or 'spherical' determining the metric used for
  clustering

- doPlot:

  logical: Would you like to see the elbow plot to determine the number
  of clusters?

- num.clusters:

  set of values for number of clusters to test.

- bnc_method:

  Method of
  [`best_num_clusters`](https://genpack.github.io/rml/reference/best_num_clusters.md)
  choosing the best number of clusters.

- ...:

  Passed to
  [`best_num_clusters`](https://genpack.github.io/rml/reference/best_num_clusters.md),
  e.g. `jump_threshold`.

## Value

list: containing three elements: wgss (Within group sum of squares),
clst (list of clustering objects), bnc(best number of clusters)

## Examples

``` r
a = elbow(iris[,1:4], num.clusters = c(2, 5, 10, 15, 20, 25), doPlot = TRUE)


a$wgss  # within group sum of squares for each number of clusters
#>       NC2       NC5      NC10      NC15      NC20      NC25 
#> 152.34795  49.82228  30.04786  19.73141  16.10730  12.78867 
table(a$clst[[paste0('NC', a$bnc)]]$cluster)
#> 
#>  1  2  3  4  5  6  7  8  9 10 11 12 13 14 15 16 17 18 19 20 
#>  3  9 12  6  8 14  9  8  5  9  8  9  6  3 16 11  3  5  1  5 
```
