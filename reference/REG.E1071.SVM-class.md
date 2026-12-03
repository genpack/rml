# Support vector regression (e1071)

Wraps [`e1071::svm`](https://rdrr.io/pkg/e1071/man/svm.html) with
`type = 'eps-regression'`. Numeric features only. Features are scaled by
`svm` itself (argument `scale`, default TRUE).

Inherits from
[`REGRESSOR-class`](https://genpack.github.io/rml/reference/REGRESSOR-class.md).

## Configuration

Any argument of [`e1071::svm`](https://rdrr.io/pkg/e1071/man/svm.html),
for example:

- `kernel`:

  `'radial'` (default), `'linear'`, `'polynomial'` or `'sigmoid'`.

- `cost`:

  Cost of constraint violation. Default 1.

- `epsilon`:

  Width of the insensitive tube. Default 0.1.

- `gamma`:

  Kernel coefficient. Default 1/(number of features).

Training time grows faster than linearly with the number of rows.

## Examples

``` r
X = data.frame(a = rnorm(300), b = runif(300))
y = 2*X$a + sin(4*X$b) + rnorm(300, sd = 0.1)
if(requireNamespace('e1071', quietly = TRUE)){
  m = REG.E1071.SVM(cost = 4)
  m$fit(X, y)
  head(m$predict(X))
}
#>   SVMREG98242
#> 1    2.354747
#> 2    4.627079
#> 3   -1.573541
#> 4   -3.307177
#> 5    2.394164
#> 6    2.621604
```
