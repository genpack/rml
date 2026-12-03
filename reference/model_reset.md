# Reset a model

Marks the model (and optionally its transformers and gradient
transformers) as unfitted.

## Usage

``` r
model_reset(model, reset_transformers = T, reset_gradient_transformers = T)
```

## Arguments

- model:

  Model object.

- reset_transformers:

  `logical`.

- reset_gradient_transformers:

  `logical`.

## Value

Nothing; the model is changed in place.
