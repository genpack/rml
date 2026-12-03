# Codes of class labels

Codes a classifier's target as `0, 1, ..., K-1`: the position of each
label in `model$objects$classes`, minus one. Attributes of `y` (such as
the output of gradient transformers) are kept.

## Usage

``` r
classifier_encode(model, y)
```

## Arguments

- model:

  A fitted
  [`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md)
  object (or one whose classes are set).

- y:

  Target vector.

## Value

`numeric` vector.
