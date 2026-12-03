# Fused lasso logistic regression (HDPenReg)

Logistic regression with fused lasso penalty from
`HDPenReg::EMfusedlasso`. Numeric features only.

Inherits from
[`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `lambda1`:

  Lasso penalty. Default 1.

- `lambda2`:

  Fusion penalty. Default 1.

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = CLS.HDPENREG.FLASSO(lambda1 = 0.1, lambda2 = 0.1)
m$fit(X, y)
head(m$predict(X))
} # }
```
