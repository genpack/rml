# Random forest classifier (ranger)

Probability forest from `ranger::ranger(probability = TRUE)`, for binary
and multi-class targets. Numeric features only. Other arguments of
[`ranger::ranger`](http://imbs-hl.github.io/ranger/reference/ranger.md)
(`mtry`, `min.node.size`, `max.depth`, ...) can be passed.

Inherits from
[`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `num.trees`:

  Number of trees. Default 300.

- `num.threads`:

  Threads. Default 1.

## Examples

``` r
if (FALSE) { # \dontrun{
m = CLS.RANGER.RF(name = 'rf', num.trees = 200)
m$fit(iris[1:4], iris$Species)
head(m$predict(iris[1:4]))
} # }
```
