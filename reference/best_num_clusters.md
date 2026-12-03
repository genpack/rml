# Best number of clusters

Chooses the number of clusters from the within-cluster sum of squares
curve.

## Usage

``` r
best_num_clusters(
  wss,
  method = c("jump_threshold", "gain_and_cost", "min_slope", "best_break",
    "angle_threshold"),
  jump_threshold = 0.2,
  angle_threshold = 70
)
```

## Arguments

- wss:

  `numeric` within-cluster sum of squares for 1, 2, ... clusters.

- method:

  Selection rule.

- jump_threshold:

  Threshold of the jump method.

- angle_threshold:

  Threshold of the angle method.

## Value

`integer`.
