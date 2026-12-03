# Deep neural network classifier (keras)

Dense feed-forward network built with keras/tensorflow. Supports
gradient transformers: their log-odds are fed as a second input and
added to the network's linear output inside a custom logistic loss.

Inherits from
[`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `num_layers`:

  Number of hidden layers (1 to 25). Default 1.

- `first_layer_nodes`:

  Units in the first hidden layer. Default 128.

- `layer_nodes_ratio`:

  Each layer has this share of the previous layer's units. Default 0.4.

- `layers_activation`:

  Activation of hidden layers. Default `'relu'`.

- `layers_dropout`:

  Dropout rate after each hidden layer. Default 0.25.

- `layers`:

  Custom list of layer specifications; overrides the five settings
  above.

- `kernel_regularization_penalty_l1, kernel_regularization_penalty_l2`:

  Weight penalties. Default 0.

- `activity_regularization_penalty_l1, activity_regularization_penalty_l2`:

  Activity penalties. Default 0.

- `kernel_initializer`:

  Initializer; by default uniform between `initializer_minval` (-0.1)
  and `initializer_maxval` (0.1) with `initializer_seed` (42).

- `epochs`:

  Training epochs. Default 5.

- `batch_size`:

  Default 32.

- `optimizer`:

  One of `'adam'` (default), `'adadelta'`, `'adagrad'`, `'adamax'`,
  `'nadam'`, `'rmsprop'`, `'sgd'`.

- `learning_rate`:

  Default 1e-4.

- `loss`:

  Keras loss. Default `'categorical_crossentropy'`.

- `callback`:

  Function called at the end of each epoch.

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = CLS.KERAS.DNN(num_layers = 2, epochs = 10)
m$fit(X, y)
head(m$predict(X))
} # }
```
