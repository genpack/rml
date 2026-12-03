# Rebuild a model with current class definitions

Creates a new object of the same class with the config and fitted state
of `model`, recursively for its transformers. Useful after loading a
model saved with an older version of rml.

## Usage

``` r
model_update(model)
```

## Arguments

- model:

  Model object.

## Value

Model object.
