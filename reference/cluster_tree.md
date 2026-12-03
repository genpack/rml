# Hierarchical clustering tree

Builds a tree of nested clusterings from a distance matrix.

## Usage

``` r
cluster_tree(
  distmat,
  max_num_clusters = as.integer(nrow(distmat)/2),
  show_progress = T
)
```

## Arguments

- distmat:

  Distance matrix.

- max_num_clusters:

  Largest number of clusters.

- show_progress:

  `logical`.

## Value

Clustering tree.
