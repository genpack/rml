# Target encoder

Replaces each categorical (character, factor or integer) column by the
rate of class 1 within its category in the training data. Categories not
seen in training get the median rate.

Inherits from
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md).

## Configuration

- `smoothing`:

  Pulls the rate of small categories towards the overall rate: the
  encoded value is
  `(sum of y + smoothing * overall rate) / (count + smoothing)`. Default
  0 (the plain rate). Values around 10 to 50 reduce overfitting when
  many categories have few rows.

## Examples

``` r
X = data.frame(a = rnorm(300), city = sample(c('A', 'B', 'C'), 300, replace = TRUE))
y = as.numeric(X$a + (X$city == 'A') + rnorm(300) > 0)
m = ENC.RML.TE()
m$fit(X, y)
head(m$predict(X))
#>   TE34322_city
#> 1    0.4883721
#> 2    0.4396552
#> 3    0.4396552
#> 4    0.4883721
#> 5    0.7653061
#> 6    0.7653061
```
