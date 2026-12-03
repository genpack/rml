# Deep neural network regressor (keras)

Dense feed-forward network built with keras/tensorflow, the regression
counterpart of
[`CLS.KERAS.DNN-class`](https://genpack.github.io/rml/reference/CLS.KERAS.DNN-class.md):
same hidden layer settings, one linear output unit and a regression loss
(mean squared error by default).

Numeric features and the target are standardized by default (means and
standard deviations of the training rows), which neural networks need to
train well; predictions are returned on the original scale.

Gradient transformers are supported like in every regressor. With a loss
that depends only on the difference between target and prediction
(`mean_squared_error`, `mean_absolute_error`, `huber_loss`, `logcosh`),
the network is trained on the residual `y - g`. With any other loss (for
example `mean_absolute_percentage_error`,
`mean_squared_logarithmic_error`, `poisson` or a custom function), the
residual would change the loss, so the gradient transformer output g is
fed to the network as a second input and added to its output instead:
the network learns f so that `g + f` minimizes the loss on `y`.

The weights after each epoch are kept (`keep_epoch_weights`), so
`plot.learning_curve(X, y)` scores the network after every epoch with
any rml metric, on any data. `plot.history()` draws the keras training
and validation loss recorded while fitting.

Inherits from
[`REGRESSOR-class`](https://genpack.github.io/rml/reference/REGRESSOR-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `num_layers`:

  Number of hidden layers (1 to 25). Default 2.

- `first_layer_nodes`:

  Units in the first hidden layer. Default 64.

- `layer_nodes_ratio`:

  Each layer has this share of the previous layer's units. Default 0.5.

- `layers_activation`:

  Activation of hidden layers. Default `'relu'`.

- `layers_dropout`:

  Dropout rate after each hidden layer. Default 0.

- `layers`:

  Custom list of layer specifications; overrides the five settings
  above.

- `kernel_regularization_penalty_l1, kernel_regularization_penalty_l2`:

  Weight penalties. Default 0.

- `activity_regularization_penalty_l1, activity_regularization_penalty_l2`:

  Activity penalties. Default 0.

- `output_activation`:

  Activation of the output unit. Default `'linear'`.

- `loss`:

  Keras loss name or a function `(y_true, y_pred)`. Default
  `'mean_squared_error'`. Also `'mean_absolute_error'`, `'huber_loss'`,
  `'logcosh'`, `'mean_absolute_percentage_error'`,
  `'mean_squared_logarithmic_error'`, `'poisson'`.

- `keras_metrics`:

  Keras metrics recorded in the training history. Default
  `'mean_absolute_error'`.

- `scale_features`:

  Standardize numeric features. Default TRUE.

- `scale_target`:

  Standardize the target. Default TRUE for the four difference losses
  above, FALSE otherwise (other losses need the original scale).

- `epochs`:

  Training epochs. Default 50.

- `batch_size`:

  Default 32.

- `optimizer`:

  One of `'adam'` (default), `'adadelta'`, `'adagrad'`, `'adamax'`,
  `'nadam'`, `'rmsprop'`, `'sgd'`.

- `learning_rate`:

  Default 0.001.

- `validation_split`:

  Share of the training rows keras holds out to report the validation
  loss. Default 0.2 (0 for none).

- `early_stopping_patience`:

  If set, training stops when the validation loss has not improved for
  this many epochs, and the best weights are restored. Default NULL
  (off).

- `keep_epoch_weights`:

  Keep the weights after each epoch for `plot.learning_curve()`. Default
  TRUE; set FALSE for very large networks.

- `callback`:

  Function `(epoch, logs)` called at the end of each epoch. By default
  prints the losses when `verbose > 0`.

## Plotters

On top of the plotters of
[`REGRESSOR-class`](https://genpack.github.io/rml/reference/REGRESSOR-class.md):

- `plot.learning_curve(X, y, metric, X_train, y_train)`:

  Score of the network after each epoch, on the rows of `X` (and on the
  training rows if given).

- `plot.history(metric = 'loss')`:

  Training and validation loss (or another keras metric of the history)
  per epoch, as recorded by keras.

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(1000), b = runif(1000))
y = 2*X$a + sin(4*X$b) + rnorm(1000, sd = 0.1)
m = REG.KERAS.DNN(num_layers = 2, epochs = 30)
m$fit(X, y)
m$performance(X, y, metrics = c('mae', 'rmse'))
m$plot.learning_curve(X, y, metric = 'rmse')

# Boost a linear regression with the network:
lm  = REG.STATS.LNR(name = 'lm')
dnn = REG.KERAS.DNN(name = 'lm_dnn', epochs = 30, gradient_transformers = list(lm))
dnn$fit(X, y)
dnn$plot.stages(X, y, metric = 'rmse')
} # }
```
