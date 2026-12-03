# Decision tree classifier (rpart)

Wraps [`rpart::rpart`](https://rdrr.io/pkg/rpart/man/rpart.html) (CART)
and predicts the share of class 1 in each leaf.

Inherits from
[`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md).

## Configuration

- `max_depth`:

  Maximum depth of the tree. Default 6.

- `min_leaf`:

  Minimum number of rows in a leaf. Default 30.

- `cp`:

  Complexity parameter: a split must improve the fit by this share.
  Default 0.001.

Other parameters of
[`rpart::rpart.control`](https://rdrr.io/pkg/rpart/man/rpart.control.html)
can be given by name.

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(500), b = rnorm(500))
y = as.numeric(X$a * X$b + rnorm(500, sd = 0.3) > 0)
m = CLS.RPART.DT(max_depth = 4)
m$fit(X, y)
head(m$predict(X))
} # }
```
