# 11. Regression: comparing regressors from R and Python packages

A regressor predicts a number. rml wraps regression algorithms from
several packages in classes with the same interface as its classifiers:
`fit(X, y)`, `predict(X)` and `performance(X, y)`. They can have
transformers that build their features, they can be transformers of
other models, and they can boost each other through
`gradient_transformers` (see
[`vignette("rml-regression-boosting")`](https://genpack.github.io/rml/articles/rml-regression-boosting.md)).

This vignette trains every regressor on one problem, compares them, and
shows the settings that matter for each one. It then improves a linear
model with feature transformers, models a skewed target on the log
scale, and writes a new regressor class in a few lines. Every result is
also shown in a chart, drawn by plotter methods that all regressors
inherit.

## The regressors

| Class | Package | Algorithm | Key arguments |
|----|----|----|----|
| `REG.STATS.LNR` | stats | Linear regression (`lm`) | `sfs.enabled` |
| `REG.GLMNET.ENET` | glmnet | Lasso, ridge or elastic net, penalty chosen by cross-validation | `alpha`, `lambda_rule`, `nfolds` |
| `REG.RPART.DT` | rpart | Regression tree (CART) | `max_depth`, `min_leaf`, `cp` |
| `REG.RANGER.RF` | ranger | Random forest | `num.trees`, `mtry`, `min.node.size` |
| `REG.E1071.SVM` | e1071 | Support vector regression | `kernel`, `cost`, `epsilon`, `gamma` |
| `REG.XGBOOST` | xgboost | Gradient boosted trees | `nrounds`, `max_depth`, `eta`, booster parameters |
| `REG.SKLEARN.XGB` | xgboost (Python) | `XGBRegressor` through reticulate | `XGBRegressor` arguments |
| `REG.KERAS.DNN` | keras (Python) | Dense neural network, see [`vignette("rml-neural-regression")`](https://genpack.github.io/rml/articles/rml-neural-regression.md) | `num_layers`, `first_layer_nodes`, `loss`, `epochs`, `learning_rate` |

All of them work on numeric columns. Categorical columns need an encoder
as a transformer (see
[`vignette("rml-transformers")`](https://genpack.github.io/rml/articles/rml-transformers.md)).
Missing values are replaced by 0, so impute them first if 0 is not a
sensible value.

``` r

library(rml)
options(rml.verbose = 0)
vapply(c(pkgs, 'rml'), function(p) as.character(packageVersion(p)), character(1))
#>   xgboost     rpart     e1071    glmnet    ranger       rml 
#> "3.2.1.1"  "4.1.27"  "1.7.17"     "5.2"  "0.18.0"   "2.5.1"
```

## The data

The target is a sum of five kinds of signal, plus noise with a standard
deviation of 0.5:

- a linear part in `x1` and `x2`,
- a smooth curve in `x3`,
- an interaction: the effect of `x1` depends on `x4`,
- two thresholds: `age` above 60 and `x5` above 0.7,
- three columns `z1`, `z2`, `z3` that have nothing to do with the
  target.

``` r

set.seed(2026)
n = 6000
X = data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), x4 = rnorm(n), x5 = runif(n),
               age = round(runif(n, 18, 80)), z1 = rnorm(n), z2 = rnorm(n), z3 = runif(n))
signal = 2*X$x1 - 1.5*X$x2 +              # linear
         3*sin(2*X$x3) +                  # smooth curve
         1.5*X$x1*X$x4 +                  # interaction
         2.5*(X$age > 60) + 1.5*(X$x5 > 0.7)  # thresholds
y = signal + rnorm(n, sd = 0.5)
train = sample(n, 4000)
Xtr = X[train, ];  ytr = y[train]
Xte = X[-train, ]; yte = y[-train]
c(rows_train = length(ytr), rows_test = length(yte), sd_y = round(sd(y), 2))
#> rows_train  rows_test       sd_y 
#>    4000.00    2000.00       3.91
```

The share of the variance of `y` that each part of the signal is
responsible for (the parts are nearly independent, so their variances
add up):

``` r

parts = c(linear = var(2*X$x1 - 1.5*X$x2), curve = var(3*sin(2*X$x3)), interaction = var(1.5*X$x1*X$x4),
          thresholds = var(2.5*(X$age > 60) + 1.5*(X$x5 > 0.7)), noise = 0.5^2)
chart_pie(parts/sum(parts), title = 'Where the variance of y comes from')
```

A model that only finds the linear part can explain about half of the
variance. Explaining more needs the curve, the interaction and the
thresholds.

## Charts

rml draws its charts with plotly when it is installed: they are
interactive (hover a point or a bar to read its values, drag to zoom,
double-click to reset). Without plotly the same charts are drawn with
base graphics; `options(rml.plotter = 'base')` asks for them explicitly.
Every regressor has these plotter methods:

| Method | Chart |
|----|----|
| `plot.actual_vs_predicted(X, y)` | Actual against predicted values, with the diagonal |
| `plot.residuals(X, y, against)` | Residuals against the prediction or against a column, with a trend line |
| `plot.residual_distribution(X, y, kind)` | Histogram or density of the residuals, with the normal curve |
| `plot.variance_explained(X, y, kind)` | Share of the variance explained, split by boosting stage |
| `plot.stages(X, y, metric)` | Score after each boosting stage |
| `plot.learning_curve(X, y, metric, X_train, y_train)` | Score against the number of trees (`REG.XGBOOST`, `REG.RANGER.RF`) or epochs (`REG.KERAS.DNN`) |
| `plot.importance()` | Feature importance (every rml model) |

and these functions compare several models on the same rows:
[`plot_metrics()`](https://genpack.github.io/rml/reference/plot_metrics.md),
[`plot_variance_explained()`](https://genpack.github.io/rml/reference/plot_metrics.md),
[`plot_residual_distributions()`](https://genpack.github.io/rml/reference/plot_metrics.md),
[`plot_metric_vs_time()`](https://genpack.github.io/rml/reference/plot_metrics.md)
and
[`plot_importance()`](https://genpack.github.io/rml/reference/plot_metrics.md).
The building blocks
([`chart_bar()`](https://genpack.github.io/rml/reference/rml_charts.md),
[`chart_scatter()`](https://genpack.github.io/rml/reference/rml_charts.md),
[`chart_pie()`](https://genpack.github.io/rml/reference/rml_charts.md),
…) are exported too, for charts of your own like the one above.

## Scoring a regressor

`performance(X, y, metrics)` predicts `X` and compares the prediction
with `y` using
[`correlation()`](https://genpack.github.io/rml/reference/correlation.md).
The default metric of a regressor is `mae`. These metrics are available
for regression:

| Metric | Meaning | Best |
|----|----|----|
| `mae` | Mean absolute error | 0 |
| `rmse` | Root mean squared error | 0 |
| `medae` | Median absolute error | 0 |
| `r_squared` | Share of the variance of `y` explained, `1 - SSE/SST` (negative when worse than the mean) | 1 |
| `mape` | Mean absolute error relative to `y` (rows with `y = 0` are skipped) | 0 |
| `pearson` | Correlation between prediction and `y` | 1 |

Every model below is scored on the 2000 test rows. Two references frame
the numbers: predicting the training mean for every row, and predicting
the true signal, whose only error is the noise.

``` r

metrics = c('mae', 'rmse', 'r_squared')
score = function(m) unlist(m$performance(Xte, yte, metrics = metrics))
reference = rbind(
  training_mean = unlist(correlation(rep(mean(ytr), length(yte)), yte, metrics = metrics)),
  true_signal   = unlist(correlation(signal[-train], yte, metrics = metrics)))
round(reference, 3)
#>                 mae  rmse r_squared
#> training_mean 3.119 3.958     0.000
#> true_signal   0.402 0.506     0.984
```

## Linear regression

`REG.STATS.LNR` fits `lm` on all numeric columns. It removes columns
that are linear combinations of others, and its feature importance comes
from the p-values of the coefficients.

``` r

lm_model = REG.STATS.LNR(name = 'lm')
lm_model$fit(Xtr, ytr)
round(score(lm_model), 3)
#>       mae      rmse r_squared 
#>     2.138     2.643     0.554
summary(lm_model$objects$model)$coefficients %>% round(3)
#>             Estimate Std. Error t value Pr(>|t|)
#> (Intercept)   -2.547      0.161 -15.782    0.000
#> x1             1.938      0.043  45.540    0.000
#> x2            -1.520      0.042 -36.017    0.000
#> x3             0.730      0.042  17.560    0.000
#> x4            -0.085      0.042  -2.022    0.043
#> x5             1.998      0.147  13.602    0.000
#> age            0.058      0.002  24.451    0.000
#> z1            -0.020      0.042  -0.479    0.632
#> z2             0.003      0.042   0.080    0.936
#> z3            -0.063      0.146  -0.428    0.669
```

The linear model finds the linear part and the average effect of the
thresholds, but it cannot bend for the sine in `x3` or for the
interaction. Its predictions spread widely around the diagonal:

``` r

lm_model$plot.actual_vs_predicted(Xte, yte)
```

The residuals against `x3` show what is missing: the sine is left in
them, and the trend line traces it.

``` r

lm_model$plot.residuals(Xte, yte, against = 'x3')
```

## Elastic net

`REG.GLMNET.ENET` adds a penalty on the size of the coefficients.
`alpha = 1` (the default) is the lasso, which can set coefficients to
exactly zero; `alpha = 0` is ridge. The penalty is chosen by
`nfolds`-fold cross-validation on the training rows:
`lambda_rule = 'lambda.min'` (default) takes the penalty with the lowest
error, `'lambda.1se'` the largest penalty within one standard error of
it, which gives a sparser model.

``` r

lasso = REG.GLMNET.ENET(name = 'lasso', lambda_rule = 'lambda.1se')
lasso$fit(Xtr, ytr)
round(score(lasso), 3)
#>       mae      rmse r_squared 
#>     2.198     2.697     0.536
round(lasso$objects$coefficients, 3)
#>     x1     x2     x3     x4     x5    age     z1     z2     z3 
#>  1.727 -1.309  0.525  0.000  1.264  0.047  0.000  0.000  0.000
lasso$plot.importance()
```

The lasso drops the noise columns `z1`, `z2`, `z3`, and `x4`, which only
matters through the interaction. On a problem with many useless columns
this makes it a good first model. Here it scores slightly worse than
`lm`: `lm` has enough rows to estimate the noise coefficients as near
zero, and the penalty of `'lambda.1se'` shrinks the useful coefficients
a little.

## Regression tree

`REG.RPART.DT` is a single CART tree: it splits the rows into boxes and
predicts the mean of each box. `max_depth`, `min_leaf` (the fewest rows
in a leaf) and `cp` (the least improvement in R-squared a split must
make) control its size. A tree is easy to read and finds thresholds
immediately, but its prediction is a step function.

``` r

tree = REG.RPART.DT(name = 'tree', max_depth = 6, min_leaf = 20)
tree$fit(Xtr, ytr)
round(score(tree), 3)
#>       mae      rmse r_squared 
#>     1.840     2.392     0.635
tree$plot.actual_vs_predicted(Xte, yte)
```

The predictions fall on a few vertical stripes: one per leaf of the
tree.

## Random forest

`REG.RANGER.RF` averages many trees grown on bootstrap samples, each
split choosing from a random subset of `mtry` columns. Any argument of
[`ranger::ranger`](http://imbs-hl.github.io/ranger/reference/ranger.md)
can be passed. `num.threads` is 1 by default so a run repeats exactly
after [`set.seed()`](https://rdrr.io/r/base/Random.html); raise it to
train faster.

``` r

rf = REG.RANGER.RF(name = 'rf', num.trees = 300, mtry = 4, min.node.size = 5)
rf$fit(Xtr, ytr)
round(score(rf), 3)
#>       mae      rmse r_squared 
#>     0.884     1.223     0.904
```

Adding trees to a forest never hurts, it only stops helping. The
learning curve shows the test error of the forest made of its first k
trees, for every k, and the same on the training rows:

``` r

rf$plot.learning_curve(Xte, yte, X_train = Xtr, y_train = ytr)
```

The error flattens out after about 50 trees. The training error is far
below the test error, because deep trees memorise their rows; that is
normal for a forest, and only the test curve says how good it is.

## Support vector regression

`REG.E1071.SVM` fits
[`e1071::svm`](https://rdrr.io/pkg/e1071/man/svm.html) with
`type = 'eps-regression'`: errors smaller than `epsilon` cost nothing,
and `cost` sets how hard larger errors are pushed down. The radial
kernel (default) makes it a smooth non-linear model. `svm` scales the
columns itself, so no scaler is needed. Its training time grows faster
than the number of rows, so it suits data sets of up to some tens of
thousands of rows.

``` r

svm = REG.E1071.SVM(name = 'svm', cost = 4, epsilon = 0.2)
svm$fit(Xtr, ytr)
round(score(svm), 3)
#>       mae      rmse r_squared 
#>     0.959     1.310     0.890
svm$plot.residual_distribution(Xte, yte)
```

The residuals of the SVM are centred on 0 and close to normal, with
somewhat heavier tails than the normal curve.

## XGBoost

`REG.XGBOOST` trains gradient boosted trees with
[`xgboost::xgb.train`](https://rdrr.io/pkg/xgboost/man/xgb.train.html).
`nrounds` is the number of trees, and any booster parameter
(`max_depth`, `eta`, `subsample`, `min_child_weight`, `lambda`, …) can
be passed. The objective defaults to squared error.

``` r

xgb = REG.XGBOOST(name = 'xgb', nrounds = 400, max_depth = 4, eta = 0.05, subsample = 0.8)
xgb$fit(Xtr, ytr)
round(score(xgb), 3)
#>       mae      rmse r_squared 
#>     0.556     0.719     0.967
```

Unlike a forest, boosting can overfit: each tree corrects the errors of
the ones before it, including the noise of the training rows. The
learning curve shows where the test error stops falling:

``` r

xgb$plot.learning_curve(Xte, yte, X_train = Xtr, y_train = ytr)
```

The test error is still falling slowly at 400 rounds, while the training
error keeps going down faster. With a smaller learning rate (`eta`) the
curves fall more slowly and the test curve stays low for longer.

The same algorithm runs from Python with `REG.SKLEARN.XGB`, which wraps
`xgboost.XGBRegressor`. It needs Python with the `xgboost` module,
reachable through reticulate (see
[`vignette("rml-troubleshooting")`](https://genpack.github.io/rml/articles/rml-troubleshooting.md)):

``` r

pyxgb = REG.SKLEARN.XGB(name = 'pyxgb', n_estimators = 400L, max_depth = 4L, learning_rate = 0.05, subsample = 0.8)
pyxgb$fit(Xtr, ytr)
round(score(pyxgb), 3)
```

## Comparison

``` r

models = list(lm = lm_model, lasso = lasso, tree = tree, rf = rf, svm = svm, xgb = xgb)
if(has_pyxgb){models$pyxgb = pyxgb}
results = t(sapply(models, function(m) c(score(m), fit_seconds = m$objects$fitting_duration)))
results = rbind(results, cbind(reference, fit_seconds = NA))
round(results[order(results[, 'mae'], decreasing = TRUE), ], 3)
#>                 mae  rmse r_squared fit_seconds
#> training_mean 3.119 3.958     0.000          NA
#> lasso         2.198 2.697     0.536       0.057
#> lm            2.138 2.643     0.554       0.009
#> tree          1.840 2.392     0.635       0.055
#> svm           0.959 1.310     0.890       0.794
#> rf            0.884 1.223     0.904       2.342
#> xgb           0.556 0.719     0.967       0.176
#> true_signal   0.402 0.506     0.984          NA
```

``` r

references = list(training_mean = rep(mean(ytr), length(yte)), true_signal = signal[-train])
plot_metrics(models, Xte, yte, metrics = c('mae', 'rmse'), predictions = references,
             title = 'Test error of each model (lower is better)')
```

R-squared is the share of the variance of `y` a model explains. As 100%
bars, the grey part is what is left unexplained; the noise alone leaves
about 2%:

``` r

plot_variance_explained(models, Xte, yte, predictions = list(true_signal = signal[-train]))
```

The ensembles of trees and the SVM beat the linear models by a wide
margin, and xgboost comes closest to the noise floor set by the true
signal. The single tree is the weakest of the non-linear models: its
steps are too coarse for the smooth parts of the signal.

Accuracy is not the only cost. Each model as a point, test error against
the seconds it took to fit:

``` r

plot_metric_vs_time(models, Xte, yte, metric = 'mae')
```

### Where each model makes its errors

The distributions of the residuals show the same ranking in more detail:
the better the model, the narrower and taller its curve.

``` r

plot_residual_distributions(models[c('lm', 'tree', 'svm', 'xgb')], Xte, yte)
```

Against `x3`, the residuals of xgboost have lost the sine that the
linear model left behind (compare with the chart of `lm` above):

``` r

xgb$plot.residuals(Xte, yte, against = 'x3')
```

### Feature importance

After fitting, `objects$features` holds the columns a model used and
their importance. Each package measures importance differently (p-values
for `lm`, absolute standardised coefficients for the lasso, variance
reduction for the trees and the forest, gain for xgboost; the SVM has
none), so compare the ranking rather than the values. Scaled to a
maximum of 1:

``` r

plot_importance(list(lm = lm_model, lasso = lasso, tree = tree, rf = rf, xgb = xgb), features = colnames(X))
```

All models agree that `x1` is the most important column and that `z1`,
`z2` and `z3` do not matter. The importance of `lm` only says whether a
coefficient is significant, so every useful column gets 1. The trees
rank `x3` near the top, while the lasso gives it little weight: its
effect is mostly not linear. Only the trees use `x4`, whose effect comes
through the interaction with `x1`.

## Better features for a linear model

A linear model can only use the features it is given. Its transformers
can give it more: here `FET.RML.D2MUL` multiplies pairs of columns,
which gives the model the `x1*x4` interaction, and `FNT.RML.POLY` adds
powers of `x3` (only the first terms of the sine can be caught this
way). `MAP.RML.IDT` passes columns through unchanged: the original
columns, and two indicator columns for the thresholds, which are added
to the data first.

``` r

add_cuts = function(X) cbind(X, age_60 = as.numeric(X$age > 60), x5_07 = as.numeric(X$x5 > 0.7))
Xtr_c = add_cuts(Xtr); Xte_c = add_cuts(Xte)
lm_rich = REG.STATS.LNR(name = 'lm_rich', transformers = list(
  MAP.RML.IDT(name = 'raw', features.include = c('x1', 'x2', 'x3', 'x4', 'x5', 'age', 'age_60', 'x5_07')),
  FET.RML.D2MUL(name = 'products', features.include = c('x1', 'x4')),
  FNT.RML.POLY(name = 'x3_powers', features.include = 'x3', n_terms = 5)))
lm_rich$fit(Xtr_c, ytr)
round(unlist(lm_rich$performance(Xte_c, yte, metrics = metrics)), 3)
#>       mae      rmse r_squared 
#>     0.691     0.876     0.951
lm_rich$plot.actual_vs_predicted(Xte_c, yte)
```

With the right features, the linear model is far better than with the
raw columns. It is also easy to read: every coefficient belongs to a
named feature. Finding such features by hand is not always possible;
[`vignette("rml-regression-boosting")`](https://genpack.github.io/rml/articles/rml-regression-boosting.md)
shows another way to combine a linear model with trees.

## A skewed, positive target

Prices, amounts and durations are positive and skewed: a few rows are
much larger than the rest. A model that minimises squared error is
pulled towards those rows. Fitting on the log scale and converting back
works better. `yin_transformer_function` is applied to `y` before
training and `yout_transformer_function` to the prediction:

``` r

amount = exp(0.5 + 0.6*X$x1 - 0.4*X$x2 + 0.5*sin(2*X$x3) + rnorm(n, sd = 0.3))
summary(amount)
#>     Min.  1st Qu.   Median     Mean  3rd Qu.     Max. 
#>  0.04548  0.93063  1.63407  2.36260  2.92977 33.85909
lm_amount     = REG.STATS.LNR(name = 'lm_amount')
lm_log_amount = REG.STATS.LNR(name = 'lm_log_amount', yin_transformer_function = 'log', yout_transformer_function = 'exp')
lm_amount$fit(Xtr, amount[train])
lm_log_amount$fit(Xtr, amount[train])
rbind(raw_scale = unlist(lm_amount$performance(Xte, amount[-train], metrics = c('mae', 'medae', 'mape'))),
      log_scale = unlist(lm_log_amount$performance(Xte, amount[-train], metrics = c('mae', 'medae', 'mape')))) %>% round(3)
#>             mae medae  mape
#> raw_scale 1.071 0.754 0.765
#> log_scale 0.866 0.459 0.383
plot_residual_distributions(list(raw_scale = lm_amount, log_scale = lm_log_amount), Xte, amount[-train],
                            title = 'Residuals of the amount, fitted on the raw and on the log scale')
```

On the raw scale the residuals are skewed: the model overestimates most
small amounts to get closer to the few large ones. On the log scale most
residuals are close to 0.

Both functions can be given as a function or its name. Extra arguments
go in `yin_transformer_arguments` and `yout_transformer_arguments`, as a
single value (passed as the second argument) or a list, for example
`yin_transformer_function = 'log', yin_transformer_arguments = list(base = 10)`.
When only `yin_transformer_function` is given, the model predicts on the
transformed scale, and `performance()` applies the same function to `y`
before comparing.

## Cross-validation

`performance.cv(X, y)` refits a copy of the model on random splits of
the rows and returns the score of each split on its held-out part. The
number and size of the splits are set by `cv.ntest` (5) and
`cv.test_ratio` (0.2):

``` r

cv = REG.XGBOOST(name = 'xgb_cv', nrounds = 400, max_depth = 4, eta = 0.05, subsample = 0.8)
cv_mae = unlist(cv$performance.cv(Xtr, ytr))
round(cv_mae, 3)
#> [1] 0.617 0.619 0.621 0.609 0.593
chart_bar(data.frame(category = paste('split', seq_along(cv_mae)), value = cv_mae),
          title = sprintf('MAE on each held-out split (mean %.3f, sd %.3f)', mean(cv_mae), sd(cv_mae)), xlab = 'mae')
```

The spread across the splits tells how much a single test score can be
trusted.

## Writing your own regressor

Any algorithm can become an rml regressor. Inherit from `REGRESSOR` and
write two methods: `model.fit(X, y)` stores what the model learns in
`objects`, and `model.predict(X)` returns a `data.frame` with one
column. rml does the rest: transformers, feature selection, gradient
transformers, target transformations and scoring. Here is a
k-nearest-neighbour regressor in base R:

``` r

REG.MY.KNN = setRefClass('REG.MY.KNN', contains = 'REGRESSOR', methods = list(
  initialize = function(...){
    callSuper(...)
    description <<- 'k-nearest neighbours'
    package     <<- 'base'
    if(is.null(config$k)){config$k <<- 15}
  },
  model.fit = function(X, y){
    X = as.matrix(X[objects$features$fname])
    objects$center <<- colMeans(X); objects$scale <<- apply(X, 2, sd)
    objects$X <<- scale(X, objects$center, objects$scale); objects$y <<- y
  },
  model.predict = function(X){
    X = scale(as.matrix(X[objects$features$fname]), objects$center, objects$scale)
    # squared distances to every training row, then the mean target of the k closest
    d = outer(rowSums(X^2), rowSums(objects$X^2), '+') - 2*X %*% t(objects$X)
    data.frame(knn = apply(d, 1, function(v) mean(objects$y[order(v)[sequence(config$k)]])))
  }
))
knn = REG.MY.KNN(name = 'knn', k = 15, features.include = c('x1', 'x2', 'x3', 'x4', 'x5', 'age'))
knn$fit(Xtr, ytr)
round(score(knn), 3)
#>       mae      rmse r_squared 
#>     1.180     1.587     0.839
knn$plot.residuals(Xte, yte)
```

The trend line rises: an average of neighbours pulls every prediction
towards the mean of its neighbourhood, so k-NN underestimates large
values and overestimates small ones. The new class has all the plotters
of a regressor without any extra code, and it can be a transformer or a
gradient transformer of any other rml model; other models can boost it.

## Things to know

- Every regressor works with gradient transformers: it learns the
  residual of its base models. See
  [`vignette("rml-regression-boosting")`](https://genpack.github.io/rml/articles/rml-regression-boosting.md).
- Missing values are replaced by 0 in all the regressors above. Impute
  them first, or use `pp.mask_missing_values`.
- The regressors use numeric and integer columns only. Encode
  categorical columns with a transformer such as `ENC.RML.TE` or
  `ENC.FASTDUMMIES.OHE`.
- `REG.STATS.LNR` and the lasso are fast and readable but miss
  non-linear signal unless their transformers provide it. Tree ensembles
  and SVMs find it themselves.
- `REG.E1071.SVM` gets slow above some tens of thousands of rows;
  `REG.RANGER.RF` and `REG.XGBOOST` scale to much larger data, and both
  can use several threads (`num.threads`, `nthread`).
