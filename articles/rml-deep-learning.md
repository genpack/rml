# 10. Deep neural networks with keras, compared with XGBoost

> This copy of the vignette was built without keras/tensorflow or
> xgboost, so its code was not run. Install them (see
> [`vignette('rml-troubleshooting')`](https://genpack.github.io/rml/articles/rml-troubleshooting.md))
> and rebuild it to see the results.

`CLS.KERAS.DNN` is rml’s deep neural network classifier: a dense
feed-forward network built with keras and tensorflow. Like every rml
model it can have transformers that prepare its inputs, it can be a
transformer of another model, and it can boost, or be boosted by, any
other classifier through `gradient_transformers`.

This vignette trains it on one binary classification problem, shows the
settings that matter, and compares it with `CLS.XGBOOST` on the same
rows. It ends with models that combine the two: a network boosted by
xgboost, xgboost boosted by a network, and an ensemble.

## Setting up

keras runs in Python through reticulate. The R packages `keras` and
`tensorflow` must be installed, and the Python that reticulate uses must
have tensorflow. `keras::is_keras_available()` returns `TRUE` once
Python is set up with tensorflow. Check with keras rather than with
`reticulate::py_module_available()`: keras looks for its own Python
environment (`r-tensorflow`), while a bare reticulate call can bind the
session to a different Python that has no tensorflow. Recent versions of
the R package keras use the legacy Keras 2 API, which needs the Python
package `tf_keras` next to tensorflow: either call
`keras::py_require_legacy_keras()` at the start of the session, or
install it into your own Python (`pip install tf_keras` with the same
version as tensorflow). TensorFlow publishes no build for Windows on
ARM: on such a machine use the x64 build of R with an x64 Python, or run
R under WSL.
[`vignette("rml-troubleshooting")`](https://genpack.github.io/rml/articles/rml-troubleshooting.md)
lists the usual problems. This vignette was built with:

``` r

library(rml)
options(rml.verbose = 0)            # no progress messages and no keras progress bars
tensorflow::set_random_seed(2026)   # seeds R, Python, numpy and tensorflow, for repeatable networks
c(R = paste(R.version$major, R.version$minor, sep = '.'), keras = as.character(packageVersion('keras')),
  tensorflow = as.character(tensorflow::tf_version()), xgboost = as.character(packageVersion('xgboost')))
```

With `rml.verbose` left at 1, a network prints its training and
validation loss after every epoch.

## The data

The synthetic problem mixes two kinds of signal. Part of the log-odds is
smooth (a sine, a product of two columns, a square), which a network
fits with a few units and trees can only approximate with many steps.
The other part is made of thresholds and a categorical-like count, which
trees find with one split each. `income` is on a scale thousands of
times larger than the other columns.

``` r

set.seed(2026)
n = 12000
X = data.frame(
  x1     = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), x4 = rnorm(n),
  age    = round(runif(n, 18, 80)),
  income = round(rlnorm(n, 10.8, 0.5)),
  visits = rpois(n, 2))
logit = 1.6*sin(2*X$x1) + 1.2*X$x2*X$x3 - 0.7*X$x4^2 +       # smooth part
        1.5*(X$age > 60) + 0.9*(X$visits >= 4) +              # thresholds
        0.8*(log(X$income) - 10.8)
y = as.numeric(runif(n) < plogis(logit))
train = sample(n, 8000)
Xtr = X[train, ];  ytr = y[train]
Xte = X[-train, ]; yte = y[-train]
c(rows_train = length(ytr), rows_test = length(yte), event_rate = round(mean(y), 3))
```

Every model is scored on the 4000 test rows with the Gini coefficient
(`2*AUC - 1`, higher is better) and the log loss (lower is better). The
best any model can do is the score of the true probabilities:

``` r

score = function(m) unlist(m$performance(Xte, yte, metrics = c('gini', 'log_loss')))
oracle = c(gini     = 2*rml:::auc_binary(plogis(logit[-train]), yte) - 1,
           log_loss = rml:::log_loss(plogis(logit[-train]), yte))
round(oracle, 4)
```

## A first network

With its defaults, `CLS.KERAS.DNN` has one hidden layer of 128 relu
units with 25% dropout, and trains for 5 epochs with Adam at a learning
rate of 1e-4. Keras holds back the last 20% of the training rows to
report the validation loss, so the network learns from the other 80%.

``` r

dnn_default = CLS.KERAS.DNN(name = 'dnn_default')
dnn_default$fit(Xtr, ytr)
round(score(dnn_default), 4)
summary(dnn_default$predict(Xte)[[1]])
```

That is no better than a coin. `income` is in the tens of thousands
while the other columns are around 1, so it swamps the first layer and
the output saturates: every test prediction is exactly 1. A model that
gives every row the same score cannot rank them, so its Gini is exactly
0, and the confident wrong answers on the rows with `y = 0` make the log
loss huge. On top of that, 5 epochs at a small learning rate are far too
few to train even a small network.

## Scaling the inputs

Neural networks need their inputs on comparable scales. In rml the
scaler is a transformer of the network: `MAP.RML.ZFS` maps every numeric
column to `(x - mean)/sd` with the training mean and standard deviation,
and the network is trained on its output. At prediction the same scaling
is applied to new rows automatically.

``` r

dnn_scaled = CLS.KERAS.DNN(name = 'dnn_scaled', transformers = list(MAP.RML.ZFS(name = 'z')))
dnn_scaled$fit(Xtr, ytr)
round(score(dnn_scaled), 4)
```

Scaling alone helps a lot. Training longer, with a higher learning rate
and a deeper network, does the rest.

## Architecture and training settings

The hidden layers are set by five arguments: `num_layers`,
`first_layer_nodes`, `layer_nodes_ratio` (each layer has this share of
the units of the layer before it), `layers_activation` and
`layers_dropout`. Training is set by `epochs`, `batch_size`, `optimizer`
and `learning_rate`.

``` r

dnn = CLS.KERAS.DNN(name = 'dnn', num_layers = 3, first_layer_nodes = 64, layer_nodes_ratio = 0.5,
                    layers_dropout = 0.1, epochs = 25, batch_size = 64, learning_rate = 0.002,
                    transformers = list(MAP.RML.ZFS(name = 'z')))
dnn$fit(Xtr, ytr)
round(score(dnn), 4)
```

`config$layers` holds the layers that were built from these settings:
here 64, 32 and 16 units.

``` r

sapply(dnn$config$layers, function(l) c(name = l$name, units = l$units, activation = l$activation, dropout = l$dropout))
```

The keras model itself is in `objects$model`, so anything keras offers
is available, for example the summary of the network:

``` r

dnn$objects$model
```

### The training history

`objects$history` is the keras training history. Plotting the training
and validation loss per epoch shows whether the network is still
learning or has started to overfit:

``` r

h = dnn$objects$history$history
plot(unlist(h$loss), type = 'l', col = '#2a6fdb', lwd = 2, ylim = range(unlist(h$loss), unlist(h$val_loss)),
     xlab = 'epoch', ylab = 'cross-entropy loss', main = 'Training history of dnn')
lines(unlist(h$val_loss), col = '#e07b00', lwd = 2)
legend('topright', c('training rows', 'validation rows (last 20%)'), col = c('#2a6fdb', '#e07b00'), lwd = 2, bty = 'n')
```

The lowest validation loss is reached at epoch (not run) of (not run).
When the validation loss stops falling while the training loss keeps
falling, the network has started to learn the noise of the training
rows: train for fewer epochs, or add dropout or a weight penalty. A
`callback` (a function of `epoch` and `logs` called after every epoch)
can watch the validation loss while the network trains.

### Custom layers

For full control, pass `layers`: a list with one element per hidden
layer. Each element is a list with `units`, and optionally `activation`,
`dropout`, `name`, `use_bias`, `kernel_regularizer` and
`activity_regularizer`. It replaces the five architecture arguments. A
wide-then-narrow network with `tanh` units and no dropout on the last
layer:

``` r

dnn_custom = CLS.KERAS.DNN(name = 'dnn_custom', epochs = 25, batch_size = 64, learning_rate = 0.002,
  layers = list(list(name = 'wide',   units = 96, activation = 'tanh', dropout = 0.1),
                list(name = 'middle', units = 48, activation = 'tanh', dropout = 0.1),
                list(name = 'narrow', units = 12, activation = 'relu')),
  transformers = list(MAP.RML.ZFS(name = 'z')))
dnn_custom$fit(Xtr, ytr)
round(score(dnn_custom), 4)
```

L1 and L2 penalties on the weights and on the layer outputs are set with
`kernel_regularization_penalty_l1`, `kernel_regularization_penalty_l2`,
`activity_regularization_penalty_l1` and
`activity_regularization_penalty_l2`.

## XGBoost on the same data

The xgboost classifier is trained on the same rows. Trees do not need
scaled inputs.

``` r

xgb = CLS.XGBOOST(name = 'xgb', nrounds = 300, max_depth = 4, eta = 0.05, subsample = 0.8, colsample_bytree = 0.8)
xgb$fit(Xtr, ytr)
round(score(xgb), 4)
```

## Comparing the two

``` r

models = list(dnn_default = dnn_default, dnn_scaled = dnn_scaled, dnn = dnn, dnn_custom = dnn_custom, xgb = xgb)
comparison = data.frame(
  gini         = sapply(models, function(m) m$performance(Xte, yte, metrics = 'gini')[[1]]),
  log_loss     = sapply(models, function(m) m$performance(Xte, yte, metrics = 'log_loss')[[1]]),
  seconds      = sapply(models, function(m) m$objects$fitting_duration))
comparison = rbind(comparison, oracle = c(oracle, NA))
round(comparison, 4)
```

Scaling and tuning took the network from a Gini of (not run) to (not
run). On these 8000 noisy rows xgboost is still a little ahead ((not
run)), and it trains in a fraction of the time. (The first network’s
time also includes starting tensorflow.) The two models make different
errors, though. Splitting the test rows by the size of the smooth part
of the true log-odds shows where:

``` r

p_dnn = dnn$predict(Xte)[[1]]
p_xgb = xgb$predict(Xte)[[1]]
true_logit = logit[-train]
smooth = (1.6*sin(2*X$x1) + 1.2*X$x2*X$x3 - 0.7*X$x4^2)[-train]
group  = cut(smooth, quantile(smooth, c(0, 0.1, 0.9, 1)), labels = c('smooth part low', 'middle', 'smooth part high'), include.lowest = TRUE)
mae_logit = function(p) tapply(abs(qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6)) - true_logit), group, mean)
round(rbind(dnn = mae_logit(p_dnn), xgb = mae_logit(p_xgb)), 3)
```

The table shows the mean absolute error of each model’s log-odds against
the true log-odds, in each group of rows. In the 10% of rows where the
smooth part is lowest and the 10% where it is highest, the network
follows it more closely than the piecewise-constant trees, which flatten
out at the extremes. In the middle 80%, where the thresholds matter
most, xgboost is closer. Models that make different errors are good
candidates to combine.

## Boosting a network with xgboost, and xgboost with a network

Because both classes support gradient transformers, either one can learn
a correction on top of the other (see
[`vignette("rml-gradient-boosting")`](https://genpack.github.io/rml/articles/rml-gradient-boosting.md)).
The gradient transformer is the base model; the model that owns it
starts from the base model’s log-odds and learns what is left:
`P(y = 1) = sigmoid(g + f(x))`.

For `CLS.KERAS.DNN`, `g` is fed to the network as a second input and
added to its linear output inside a custom logistic loss. For
`CLS.XGBOOST`, `g` is the base margin of the training data.

**xgboost boosted by a network.** A shallow, short xgboost model finds
the thresholds; the network learns the smooth part on top of it:

``` r

xgb_base = CLS.XGBOOST(name = 'xgb_base', nrounds = 60, max_depth = 2, eta = 0.1)
xgb_boosted_by_dnn = CLS.KERAS.DNN(name = 'xgb_dnn', num_layers = 3, first_layer_nodes = 64,
  layer_nodes_ratio = 0.5, layers_dropout = 0.1, epochs = 25, batch_size = 64, learning_rate = 0.002,
  transformers = list(MAP.RML.ZFS(name = 'z')), gradient_transformers = list(xgb_base))
xgb_boosted_by_dnn$fit(Xtr, ytr)
rbind(xgb_base = score(xgb_base), xgb_boosted_by_dnn = score(xgb_boosted_by_dnn)) %>% round(4)
```

**A network boosted by xgboost.** Here the trees learn the correction on
top of a small network:

``` r

dnn_base = CLS.KERAS.DNN(name = 'dnn_base', num_layers = 2, first_layer_nodes = 32, epochs = 20,
  batch_size = 64, learning_rate = 0.002, transformers = list(MAP.RML.ZFS(name = 'z')))
dnn_boosted_by_xgb = CLS.XGBOOST(name = 'dnn_xgb', nrounds = 150, max_depth = 3, eta = 0.05,
                                 gradient_transformers = list(dnn_base))
dnn_boosted_by_xgb$fit(Xtr, ytr)
rbind(dnn_base = score(dnn_base), dnn_boosted_by_xgb = score(dnn_boosted_by_xgb)) %>% round(4)
```

**A chain.** A logistic regression boosted by xgboost, boosted by a
network. Fitting the network fits the whole chain, from the bottom up:

``` r

lr        = CLS.STATS.LR(name = 'lr')
lr_xgb    = CLS.XGBOOST(name = 'lr_xgb', nrounds = 60, max_depth = 2, eta = 0.1, gradient_transformers = list(lr))
lr_xgb_dnn = CLS.KERAS.DNN(name = 'lr_xgb_dnn', num_layers = 3, first_layer_nodes = 64, layer_nodes_ratio = 0.5,
  layers_dropout = 0.1, epochs = 25, batch_size = 64, learning_rate = 0.002,
  transformers = list(MAP.RML.ZFS(name = 'z')), gradient_transformers = list(lr_xgb))
lr_xgb_dnn$fit(Xtr, ytr)
rbind(lr = score(lr), lr_boosted_by_xgb = score(lr_xgb), lr_boosted_by_xgb_boosted_by_dnn = score(lr_xgb_dnn)) %>% round(4)
```

## Averaging the two

The simplest combination is an ensemble. `ENS.RML.AGGR` averages the
outputs of its transformers. The two models below are already fitted, so
the ensemble uses them as they are:

``` r

ens = ENS.RML.AGGR(name = 'dnn_and_xgb', transformers = list(dnn, xgb))
ens$fit(Xtr, ytr)
round(score(ens), 4)
```

## All the models

``` r

final = list(dnn = dnn, xgb = xgb, xgb_boosted_by_dnn = xgb_boosted_by_dnn,
             dnn_boosted_by_xgb = dnn_boosted_by_xgb, lr_xgb_dnn = lr_xgb_dnn, ensemble = ens)
results = data.frame(
  gini     = sapply(final, function(m) m$performance(Xte, yte, metrics = 'gini')[[1]]),
  log_loss = sapply(final, function(m) m$performance(Xte, yte, metrics = 'log_loss')[[1]]),
  seconds  = sapply(final, function(m) m$objects$fitting_duration))
results = results[order(-results$gini), ]
round(results, 4)
par(mar = c(4, 11, 2, 1))
xr = c(min(results$gini) - 0.01, oracle[['gini']] + 0.005)
plot(rev(results$gini), seq_len(nrow(results)), pch = 19, cex = 1.6, col = '#2a6fdb', xlim = xr, ylim = c(0.6, nrow(results) + 0.6), yaxt = 'n',
     xlab = 'Gini on test rows', ylab = '', main = 'Test Gini of each model')
axis(2, at = seq_len(nrow(results)), labels = rev(rownames(results)), las = 1)
abline(v = oracle[['gini']], lty = 2, col = 'grey40')
text(oracle[['gini']], nrow(results) + 0.5, 'true probabilities', pos = 2, cex = 0.8, col = 'grey40')
```

Every model that combines the network with xgboost beats the network
alone, and the best of them beat xgboost alone. `seconds` is the time
spent fitting each model, including its transformers and the gradient
transformers it had to fit first. The ensemble’s time is small because
its two members were already fitted. The numbers depend on the data and
on the random seeds; they show what the tools do, not that one algorithm
is always better. `performance.cv()` gives a cross-validated comparison
when the choice matters.

## Saving and loading

[`model_save()`](https://genpack.github.io/rml/reference/model_save.md)
writes the R object and, for a network, its keras model as an HDF5 file.
[`model_load()`](https://genpack.github.io/rml/reference/model_save.md)
reads both back:

``` r

path = tempfile()
model_save(dnn, path)
dnn_loaded = model_load('dnn', path)
all.equal(dnn$predict(Xte[1:5, ])[[1]], dnn_loaded$predict(Xte[1:5, ])[[1]], tolerance = 1e-6)
```

## Things to know

- Scale the inputs. `MAP.RML.ZFS` (z-scores) or `MAP.RML.MMS` (min-max)
  as a transformer does it, and the same scaling is applied at
  prediction. Only numeric columns are used: encode categorical columns
  with a transformer first, for example `ENC.FASTDUMMIES.OHE` or the
  target encoder `ENC.RML.TE`.
- The defaults (one layer, 5 epochs, learning rate 1e-4) train fast but
  underfit most problems. Raise `epochs` and `learning_rate` first, then
  look at the training history.
- Keras holds back the last 20% of the training rows as validation data,
  so the network is trained on 80% of what `fit()` receives. Shuffle the
  rows before fitting if they are ordered.
- `tensorflow::set_random_seed()` makes the networks repeatable. Without
  it two fits of the same network give slightly different results.
- `CLS.KERAS.DNN` also trains on multi-class targets, with a softmax
  output (see
  [`vignette("rml-multiclass")`](https://genpack.github.io/rml/articles/rml-multiclass.md)).
  For regression, use `REG.KERAS.DNN` (see
  [`vignette("rml-neural-regression")`](https://genpack.github.io/rml/articles/rml-neural-regression.md)).
