# Random forest regressor (ranger)

Wraps
[`ranger::ranger`](http://imbs-hl.github.io/ranger/reference/ranger.md),
a fast random forest. Numeric features only. Feature importance is the
impurity (variance) decrease.

Inherits from
[`REGRESSOR-class`](https://genpack.github.io/rml/reference/REGRESSOR-class.md).

## Configuration

Any argument of
[`ranger::ranger`](http://imbs-hl.github.io/ranger/reference/ranger.md),
for example:

- `num.trees`:

  Number of trees. Default 300.

- `mtry`:

  Number of features tried at each split. Default: square root of the
  number of features.

- `min.node.size`:

  Minimum number of rows in a leaf. Default 5.

- `max.depth`:

  Maximum depth. Default unlimited.

- `num.threads`:

  Threads used for training and prediction. Default 1, so results repeat
  with `set.seed`.

## Examples

``` r
X = data.frame(a = rnorm(300), b = runif(300))
y = 2*X$a + sin(4*X$b) + rnorm(300, sd = 0.1)
if(requireNamespace('ranger', quietly = TRUE)){
  m = REG.RANGER.RF(num.trees = 100)
  m$fit(X, y)
  head(m$predict(X))
}
#>   RFREG79028
#> 1 -0.4793199
#> 2 -0.5998376
#> 3  1.5255705
#> 4 -0.2631503
#> 5 -1.7130199
#> 6 -1.3092558
```
