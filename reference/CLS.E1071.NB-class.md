# Naive Bayes classifier (e1071)

Wraps
[`e1071::naiveBayes`](https://rdrr.io/pkg/e1071/man/naiveBayes.html).

Inherits from
[`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md).

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = CLS.E1071.NB()
m$fit(X, y)
head(m$predict(X))
} # }
```
