# Logit and inverse logit

`logit_fwd` converts probabilities to log-odds (values are clipped away
from 0 and 1); `logit_inv` converts log-odds to probabilities.

## Usage

``` r
logit_fwd(x)

logit_inv(x)
```

## Arguments

- x:

  `numeric` vector.

## Value

`numeric` vector of the same length.

## Examples

``` r
logit_fwd(c(0.1, 0.5, 0.9))
#> [1] -2.197225  0.000000  2.197225
logit_inv(c(-2, 0, 2))
#> [1] 0.1192029 0.5000000 0.8807971
```
