# Logistic loss

Mean logistic (log) loss between predictions and binary labels.
Predictions are taken as probabilities when all lie in \[0, 1\],
otherwise as logits.

## Usage

``` r
log_loss(x, y, eps = 1e-15)
```

## Arguments

- x:

  `numeric` predictions.

- y:

  `numeric` binary labels (0/1).

- eps:

  Probabilities are clipped to `[eps, 1 - eps]`.

## Value

`numeric` scalar.

## Examples

``` r
log_loss(c(0.9, 0.2, 0.6), c(1, 0, 1))
#> [1] 0.2797766
```
