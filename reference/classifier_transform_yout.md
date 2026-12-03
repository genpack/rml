# Output transformation of classifiers

Adds gradient transformer output (log-odds, or softmax margins for
multi-class models) to the predicted probabilities, applies the output
function and converts to the configured `return` type. Used by all
classifiers.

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

  `data.frame` of predicted probabilities (one column for binary models,
  one per class for multi-class models).

## Value

`data.frame`.
