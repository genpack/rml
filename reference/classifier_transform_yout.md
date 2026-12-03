# Output transformation of binary classifiers

Adds gradient transformer output (log-odds) to the predicted
probabilities, applies the output function and converts to the
configured `return` type. Used by all classifiers.

## Usage

``` r
classifier_transform_yout(model, X, Y)
```

## Arguments

- model:

  A
  [`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md)
  object.

- X:

  Input data.

- Y:

  `data.frame` of predicted probabilities.

## Value

`data.frame`.
