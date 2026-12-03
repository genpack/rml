# Try values of one hyper-parameter

Makes one copy of `base` for each value of `parameter` and compares them
with
[`service_models`](https://genpack.github.io/rml/reference/service_models.md).

## Usage

``` r
hp_booster(base, parameter, values, ...)
```

## Arguments

- base:

  Model object.

- parameter:

  `character` name of a config argument of `base`.

- values:

  Vector of values to try.

- ...:

  Arguments of
  [`service_models`](https://genpack.github.io/rml/reference/service_models.md):
  `X_train`, `y_train`, `X_test`, `y_test`, `metrics`, ...

## Value

Output of
[`service_models`](https://genpack.github.io/rml/reference/service_models.md):
`list(best_model, best_performance, results)`.
