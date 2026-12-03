# Polynomial function transformer

For each numeric column x outputs the powers `v^1, ..., v^n_terms` of
`v = gain*x + intercept`, named `<column>_T<k>`.

Inherits from
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `n_terms`:

  Highest power. Default 3.

- `gain`:

  Default 1.

- `intercept`:

  Default 0.

- `apply_abs`:

  Use the absolute value of v. Default FALSE.

## Examples

``` r
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = FNT.RML.POLY(n_terms = 2)
m$fit(X, y)
head(m$predict(X))
#>   PLY49622_a_T1 PLY49622_a_T2 PLY49622_b_T1 PLY49622_b_T2
#> 1    -0.7770973     0.6038801    -1.0057610    1.01155526
#> 2    -2.5307269     6.4045785    -0.7415721    0.54992918
#> 3    -1.2081540     1.4596362     1.1657816    1.35904668
#> 4    -0.6214159     0.3861577     0.3038149    0.09230347
#> 5     1.4094169     1.9864561     1.2604438    1.58871852
#> 6     0.5801724     0.3366000    -0.9140631    0.83551128
```
