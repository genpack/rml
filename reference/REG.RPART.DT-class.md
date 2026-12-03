# Decision tree regressor (rpart)

Wraps [`rpart::rpart`](https://rdrr.io/pkg/rpart/man/rpart.html) with
`method = 'anova'` (a CART regression tree): every row gets the mean
target of its leaf. Numeric features only. Feature importance is
`variable.importance` of the tree.

Inherits from
[`REGRESSOR-class`](https://genpack.github.io/rml/reference/REGRESSOR-class.md).

## Configuration

- `max_depth`:

  Maximum depth of the tree. Default 6.

- `min_leaf`:

  Minimum number of rows in a leaf. Default 20.

- `cp`:

  Complexity parameter: a split must improve the R-squared by this much.
  Default 0.001.

Other parameters of
[`rpart::rpart.control`](https://rdrr.io/pkg/rpart/man/rpart.control.html)
can be given by name.

## Examples

``` r
X = data.frame(a = rnorm(300), b = runif(300))
y = 2*X$a + sin(4*X$b) + rnorm(300, sd = 0.1)
if(requireNamespace('rpart', quietly = TRUE)){
  m = REG.RPART.DT(max_depth = 4)
  m$fit(X, y)
  head(m$predict(X))
}
#>   RPRTREG58953
#> 1    -2.933544
#> 2     2.600412
#> 3     4.242764
#> 4     1.131075
#> 5     4.242764
#> 6    -0.507439
```
