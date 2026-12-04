# 13. Neural network regression with keras

> This copy of the vignette was built without keras/tensorflow or
> ranger, so its code was not run. Install them (see
> [`vignette('rml-troubleshooting')`](https://genpack.github.io/rml/articles/rml-troubleshooting.md))
> and rebuild it to see the results.

`REG.KERAS.DNN` is rml’s deep neural network regressor: a dense
feed-forward network built with keras and tensorflow, with one linear
output unit and a regression loss. It is the regression counterpart of
`CLS.KERAS.DNN` (see
[`vignette("rml-deep-learning")`](https://genpack.github.io/rml/articles/rml-deep-learning.md))
and has the same hidden layer settings. Like every rml regressor it has
`fit(X, y)`, `predict(X)` and `performance(X, y)`, it can have
transformers, it can be a transformer of another model, and it can
boost, or be boosted by, any other regressor through
`gradient_transformers`.

This vignette trains it on the problem of
[`vignette("rml-regression")`](https://genpack.github.io/rml/articles/rml-regression.md),
follows its training epoch by epoch, shows the settings that matter,
compares it with a linear model, a random forest and xgboost, and ends
with networks that boost other models and are boosted by them.

## Setting up

keras runs in Python through reticulate. The R packages `keras` and
`tensorflow` must be installed, and the Python that reticulate uses must
have tensorflow; `keras::is_keras_available()` returns `TRUE` when it is
ready. See
[`vignette("rml-troubleshooting")`](https://genpack.github.io/rml/articles/rml-troubleshooting.md)
if it is not.

``` r

library(rml)
options(rml.verbose = 0)
pkgs = c('keras', 'tensorflow', 'ranger', if(has_xgboost) 'xgboost', 'rml')
vapply(pkgs, function(p) as.character(packageVersion(p)), character(1))
tensorflow::tf_version()
```

## The data

The same data as
[`vignette("rml-regression")`](https://genpack.github.io/rml/articles/rml-regression.md):
a linear part in `x1` and `x2`, a smooth curve in `x3`, an interaction
between `x1` and `x4`, two thresholds (`age` above 60 and `x5` above
0.7), three columns `z1`, `z2`, `z3` unrelated to the target, and noise
with a standard deviation of 0.5.

``` r

set.seed(2026)
n = 6000
X = data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), x4 = rnorm(n), x5 = runif(n),
               age = round(runif(n, 18, 80)), z1 = rnorm(n), z2 = rnorm(n), z3 = runif(n))
signal = 2*X$x1 - 1.5*X$x2 + 3*sin(2*X$x3) + 1.5*X$x1*X$x4 + 2.5*(X$age > 60) + 1.5*(X$x5 > 0.7)
y = signal + rnorm(n, sd = 0.5)
train = sample(n, 4000)
Xtr = X[train, ];  ytr = y[train]
Xte = X[-train, ]; yte = y[-train]
```

The noise sets a floor: no model can have a root mean squared error
(`rmse`) below about 0.5 on the test rows. The true signal reaches it:

``` r

unlist(correlation(signal[-train], yte, metrics = c('mae', 'rmse', 'r_squared')))
```

## A first network

With the default settings the network has two hidden layers of 64 and 32
`relu` units, is trained for 50 epochs with the `adam` optimizer
(learning rate 0.001) on the mean squared error, and keeps 20% of the
training rows aside to report a validation loss.

``` r

dnn = REG.KERAS.DNN(name = 'dnn')
dnn$fit(Xtr, ytr)
dnn$objects$model
unlist(dnn$performance(Xte, yte, metrics = c('mae', 'rmse', 'r_squared')))
```

### Training history

keras records the loss of every epoch on the rows it trains on and on
the rows it held out. `plot.history()` draws them. The target is
standardized before training (see below), so the loss is the mean
squared error of the standardized target: 1 is the error of predicting
the mean.

``` r

dnn$plot.history()
```

`plot.history(metric = 'mean_absolute_error')` draws the other metric
keras records (set with `keras_metrics`).

### Learning curve

The network keeps its weights after every epoch, so
`plot.learning_curve()` can score the network as it was after each
epoch, with any rml metric and on any rows: here the `rmse` on the
original scale of `y`, on the training and the test rows. This is the
same method that draws the learning curves of `REG.XGBOOST` and
`REG.RANGER.RF` against their number of trees.

``` r

dnn$plot.learning_curve(Xte, yte, metric = 'rmse', X_train = Xtr, y_train = ytr)
```

The test error falls quickly for the first epochs and then slowly. The
gap between the two curves is the overfitting: the network keeps getting
better on the rows it learns from, while the test error levels off.

### What the network found

``` r

dnn$plot.actual_vs_predicted(Xte, yte)
```

The residuals against `x3` are flat: the network has learned the sine
curve that a linear model cannot represent.

``` r

dnn$plot.residuals(Xte, yte, against = 'x3')
```

``` r

dnn$plot.residual_distribution(Xte, yte)
```

## Settings that matter

| Argument | Default | Effect |
|----|----|----|
| `num_layers`, `first_layer_nodes`, `layer_nodes_ratio` | 2, 64, 0.5 | Depth and width: each layer has `layer_nodes_ratio` of the units of the previous one |
| `layers` |  | A list of layer specifications (`units`, `activation`, `dropout`, …) that replaces the four settings above and below |
| `layers_activation`, `layers_dropout` | `'relu'`, 0 | Activation and dropout rate of the hidden layers |
| `kernel_regularization_penalty_l1`, `_l2` | 0 | Weight penalties |
| `loss` | `'mean_squared_error'` | Also `'mean_absolute_error'`, `'huber_loss'`, `'logcosh'`, `'mean_absolute_percentage_error'`, `'mean_squared_logarithmic_error'`, `'poisson'` or a function `(y_true, y_pred)` |
| `epochs`, `batch_size` | 50, 32 | Length of training and rows per gradient step |
| `optimizer`, `learning_rate` | `'adam'`, 0.001 |  |
| `validation_split` | 0.2 | Share of the training rows held out for the validation loss (0 for none) |
| `early_stopping_patience` | off | Stop when the validation loss has not improved for this many epochs, and restore the best weights |
| `scale_features`, `scale_target` | TRUE, TRUE | Standardize the numeric features and the target with the means and standard deviations of the training rows |
| `keep_epoch_weights` | TRUE | Keep the weights of every epoch for `plot.learning_curve()` |

### Scaling

Neural networks train badly when the features have very different
scales: here `age` runs from 18 to 80 while the other columns are around
0 to 1. Without standardization the network needs much longer to learn
the threshold in `age`, and the target, with a mean far from 0, is
harder to reach from small initial weights. Predictions are always
returned on the original scale of `y`.

``` r

dnn_raw = REG.KERAS.DNN(name = 'no_scaling', scale_features = FALSE, scale_target = FALSE)
dnn_raw$fit(Xtr, ytr)
plot_metrics(list(scaled = dnn, not_scaled = dnn_raw), Xte, yte, metrics = c('mae', 'rmse'),
             title = 'Standardizing features and target')
```

### Depth and width

``` r

archs = list(
  '1 x 16'        = list(num_layers = 1, first_layer_nodes = 16),
  '2 x (64, 32)'  = list(num_layers = 2, first_layer_nodes = 64),
  '3 x (128, ...)' = list(num_layers = 3, first_layer_nodes = 128),
  '3 x (128, ...), dropout 0.2' = list(num_layers = 3, first_layer_nodes = 128, layers_dropout = 0.2))
arch_models = lapply(names(archs), function(a) {
  m = do.call(REG.KERAS.DNN, c(list(name = a), archs[[a]]))
  m$fit(Xtr, ytr)
  m
})
names(arch_models) <- names(archs)
plot_metrics(arch_models, Xte, yte, metrics = c('mae', 'rmse'), title = 'Network size')
```

One layer of 16 units is far behind the others: it is too small for the
interaction and the thresholds. Between the larger networks the
differences are small, about the size of the variation between two
trainings of the same network (the order of the rows in each epoch is
random).

### Learning rate

The validation loss per epoch for three learning rates, read from each
model’s training history:

``` r

lrs = c(0.0001, 0.001, 0.01)
curves = NULL
for(lr in lrs){
  m = REG.KERAS.DNN(name = paste('lr', lr), learning_rate = lr)
  m$fit(Xtr, ytr)
  curves = rbind(curves, data.frame(x = seq_along(m$objects$history$val_loss), y = m$objects$history$val_loss,
                                    group = sprintf('learning rate %s (test rmse %.3f)', lr, m$performance(Xte, yte, 'rmse')[[1]])))
}
chart_lines(curves, title = 'Validation loss per epoch, by learning rate', xlab = 'epoch',
            ylab = 'validation loss (standardized mse)')
```

With 0.0001 the network is still far from done after 50 epochs. The
larger rates get there much faster; with 0.01 the loss also jumps more
from one epoch to the next, so combine a large rate with early stopping
(below) or more patience.

### Early stopping

Instead of guessing the number of epochs, allow many and stop when the
validation loss has not improved for `early_stopping_patience` epochs.
The weights of the best epoch are restored.

``` r

dnn_es = REG.KERAS.DNN(name = 'early_stopping', num_layers = 3, first_layer_nodes = 128, epochs = 500,
                       early_stopping_patience = 10)
dnn_es$fit(Xtr, ytr)
c(epochs_run = length(dnn_es$objects$history$loss),
  best_epoch = which.min(dnn_es$objects$history$val_loss),
  test_rmse  = dnn_es$performance(Xte, yte, metrics = 'rmse')[[1]])
dnn_es$plot.history()
```

### Loss functions and outliers

The mean squared error lets a few extreme values pull the fit. The mean
absolute error and the Huber loss are more robust. To see it, 3% of the
training targets are replaced by values 20 to 40 too high:

``` r

set.seed(7)
ytr_out = ytr
w = sample(length(ytr), round(0.03*length(ytr)))
ytr_out[w] = ytr_out[w] + runif(length(w), 20, 40)
loss_models = list()
for(loss in c('mean_squared_error', 'huber_loss', 'mean_absolute_error')){
  m = REG.KERAS.DNN(name = loss, loss = loss)
  m$fit(Xtr, ytr_out)
  loss_models[[loss]] = m
}
plot_metrics(loss_models, Xte, yte, metrics = c('mae', 'rmse'),
             title = 'Trained on targets with 3% outliers, scored on clean test rows')
```

``` r

plot_residual_distributions(loss_models, Xte, yte)
```

The squared error is pulled towards the outliers: its predictions are
too high on the clean test rows, so its residuals are shifted to the
left. The Huber loss (squared for small errors, absolute for large ones)
is affected much less, and the absolute error hardly at all.

## Compared with other regressors

A linear model, a random forest and xgboost on the same rows:

``` r

lm = REG.STATS.LNR(name = 'lm')
rf = REG.RANGER.RF(name = 'rf', num.trees = 300, min.node.size = 5)
others = list(lm = lm, rf = rf)
if(has_xgboost){
  others$xgb = REG.XGBOOST(name = 'xgb', nrounds = 400, max_depth = 3, eta = 0.05)
}
for(m in others){m$fit(Xtr, ytr)}
models = c(others, list(dnn = dnn, dnn_early_stopping = dnn_es))
plot_metrics(models, Xte, yte, metrics = c('mae', 'rmse'), predictions = list(true_signal = signal[-train]))
```

``` r

plot_variance_explained(models, Xte, yte, predictions = list(true_signal = signal[-train]))
```

``` r

plot_metric_vs_time(models, Xte, yte, metric = 'rmse')
```

The network is far ahead of the linear model and the random forest. On
this data xgboost is ahead of it: about 12% of the variance of `y` comes
from two sharp thresholds, which trees represent exactly with one split
each. The network approximates a step with a steep but smooth curve, and
its residuals against `age` show what is left: too high just below 60,
too low just above.

``` r

dnn$plot.residuals(Xte, yte, against = 'age')
```

[`plot_residual_distributions()`](https://genpack.github.io/rml/reference/plot_metrics.md)
puts the residuals of all the models side by side:

``` r

plot_residual_distributions(models[intersect(c('lm', 'rf', 'xgb', 'dnn'), names(models))], Xte, yte)
```

## Boosting

Every regressor supports gradient transformers: the model is trained on
the residual `y - g`, where g is the output of its gradient transformers
(its base models), and g is added back to its predictions. The network
can therefore correct any model, and any model can correct the network.

### A linear model boosted by a network

The linear model explains the linear part; the network learns what is
left.

``` r

lm_dnn = REG.KERAS.DNN(name = 'lm_dnn', gradient_transformers = list(REG.STATS.LNR(name = 'lm_base')))
lm_dnn$fit(Xtr, ytr)
lm_dnn$plot.stages(Xte, yte, metric = 'rmse')
```

``` r

lm_dnn$plot.variance_explained(Xte, yte)
```

The learning curve of a boosting network scores the whole model, base
model included, after each epoch, so it starts from the error of the
linear model and goes down from there:

``` r

lm_dnn$plot.learning_curve(Xte, yte, metric = 'rmse', X_train = Xtr, y_train = ytr)
```

### Trees and a network correcting each other

A network boosted by a random forest (or xgboost), and the reverse: a
forest (or xgboost) that corrects the network.

``` r

tree_class = function(name, ...){
  if(has_xgboost) REG.XGBOOST(name = name, nrounds = 200, max_depth = 3, eta = 0.05, ...)
  else REG.RANGER.RF(name = name, num.trees = 300, min.node.size = 5, ...)
}
best_tree = if(has_xgboost) others$xgb else rf
tree_dnn = REG.KERAS.DNN(name = 'trees_then_dnn', gradient_transformers = list(tree_class('trees_base')))
dnn_tree = tree_class('dnn_then_trees', gradient_transformers = list(REG.KERAS.DNN(name = 'dnn_base')))
for(m in list(tree_dnn, dnn_tree)){m$fit(Xtr, ytr)}
boosted = list(trees = best_tree, dnn = dnn, trees_then_dnn = tree_dnn, dnn_then_trees = dnn_tree,
               lm_then_dnn = lm_dnn)
plot_metrics(boosted, Xte, yte, metrics = c('mae', 'rmse'), predictions = list(true_signal = signal[-train]))
```

``` r

plot_variance_explained(boosted, Xte, yte)
```

The two orders are not the same. A network after the trees adds little:
the trees leave little that the network can find. Trees after the
network gain a lot: they add the sharp steps that the network smooths.
Its residuals against `age` are much flatter than those of the network
alone:

``` r

dnn_tree$plot.residuals(Xte, yte, against = 'age')
```

### Losses that are not a difference

For the mean squared error, the absolute error, the Huber loss and
`logcosh`, the loss of `y` against `g + f` is the loss of the residual
`y - g` against `f`, so training on the residual is exact. For other
losses, such as the mean absolute percentage error, it is not: a
percentage of a residual near 0 means nothing. With those losses
`REG.KERAS.DNN` feeds g to the network as a second input and adds it to
the network’s output inside the model, so the network learns f to
minimize the loss of `g + f` against `y` itself. Nothing changes for the
user:

``` r

yp_tr = ytr + 20; yp_te = yte + 20   # a positive target, for a percentage error
lm_dnn_mape = REG.KERAS.DNN(name = 'lm_dnn_mape', loss = 'mean_absolute_percentage_error',
                            gradient_transformers = list(REG.STATS.LNR(name = 'lm_base_mape')))
lm_dnn_mape$fit(Xtr, yp_tr)
lm_dnn_mape$uses_gradient_input()
lm_dnn_mape$objects$model
lm_dnn_mape$plot.stages(Xte, yp_te, metric = 'mape')
```

## Saving and loading

[`model_save()`](https://genpack.github.io/rml/reference/model_save.md)
writes the network in keras’ HDF5 format next to the rds file of the rml
model, and
[`model_load()`](https://genpack.github.io/rml/reference/model_save.md)
reads both back:

``` r

path = tempfile()
model_save(dnn, path)
dnn2 = model_load('dnn', path)
all.equal(dnn2$predict(Xte)[[1]], dnn$predict(Xte)[[1]], tolerance = 1e-6)
```

## Summary

- `REG.KERAS.DNN` is a dense network for regression with the same layer
  settings as `CLS.KERAS.DNN`, a linear output and a regression loss.
- Features and target are standardized by default; predictions are on
  the original scale.
- `plot.history()` draws the keras losses per epoch;
  `plot.learning_curve()` scores the network after each epoch with any
  metric, on training and test rows.
- `early_stopping_patience` chooses the number of epochs; the Huber or
  absolute loss resists outliers.
- As a gradient transformer or a booster, the network combines with
  linear models and trees: it is good at smooth effects and
  interactions, trees at thresholds.
