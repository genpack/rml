# Keras layer helpers

Used by
[`CLS.KERAS.DNN-class`](https://genpack.github.io/rml/reference/CLS.KERAS.DNN-class.md)
and
[`REG.KERAS.DNN-class`](https://genpack.github.io/rml/reference/REG.KERAS.DNN-class.md)
to build their layers.

## Usage

``` r
add_keras_layer_dense(input_layer, layer, ...)

create_keras_layers(config)
```

## Arguments

- input_layer:

  Keras tensor.

- layer:

  `list` layer specification.

- ...:

  Passed to `layer_dense`.

- config:

  Model config.

## Value

Keras tensor or list of layer specifications.
