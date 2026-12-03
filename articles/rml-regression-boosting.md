# 12. Boosting regressors with gradient transformers

Gradient boosting builds a model in stages: each stage learns what the
stages before it got wrong. xgboost and similar libraries boost decision
trees with decision trees. In rml, any regressor can be boosted by any
other: a linear model by xgboost, xgboost by a support vector machine,
an average of three models by a random forest.

A model’s `gradient_transformers` are its **base models**. The model
starts from their prediction and learns to correct it, so it **boosts**
them. In this vignette “A is boosted by B” means
`B = <class>(gradient_transformers = list(A))`: A is the base model and
B learns the correction.
[`vignette("rml-regression")`](https://genpack.github.io/rml/articles/rml-regression.md)
introduces the regressors used here, and
[`vignette("rml-gradient-boosting")`](https://genpack.github.io/rml/articles/rml-gradient-boosting.md)
covers boosting classifiers.

## The data

The same problem as in
[`vignette("rml-regression")`](https://genpack.github.io/rml/articles/rml-regression.md):
a linear part, a sine, an interaction, two thresholds, three useless
columns and noise with a standard deviation of 0.5.

``` r

library(rml)
options(rml.verbose = 0)
set.seed(2026)
n = 6000
X = data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), x4 = rnorm(n), x5 = runif(n),
               age = round(runif(n, 18, 80)), z1 = rnorm(n), z2 = rnorm(n), z3 = runif(n))
signal = 2*X$x1 - 1.5*X$x2 + 3*sin(2*X$x3) + 1.5*X$x1*X$x4 + 2.5*(X$age > 60) + 1.5*(X$x5 > 0.7)
y = signal + rnorm(n, sd = 0.5)
train = sample(n, 4000)
Xtr = X[train, ];  ytr = y[train]
Xte = X[-train, ]; yte = y[-train]

metrics = c('mae', 'rmse', 'r_squared')
score   = function(m) unlist(m$performance(Xte, yte, metrics = metrics))
round(unlist(correlation(signal[-train], yte, metrics = metrics)), 3)   # the best possible score
#>       mae      rmse r_squared 
#>     0.402     0.506     0.984
```

## How a regressor boosts its base model

When a regressor has a gradient transformer g, it is trained on the
residual `y - g(X)` instead of `y`. At prediction it adds g back:
`prediction = g(X) + f(X)`, where f is what the regressor learned. Every
regressor does this, because the `REGRESSOR` base class takes care of
it; the algorithm itself sees an ordinary regression problem.

``` r

lm_base = REG.STATS.LNR(name = 'lm_base')
lm_xgb  = REG.XGBOOST(name = 'lm_xgb', nrounds = 150, max_depth = 3, eta = 0.1,
                      gradient_transformers = list(lm_base))
lm_xgb$fit(Xtr, ytr)        # fits lm_base on y, then xgboost on y - lm_base

g = lm_base$predict(Xte)[[1]]                    # the base model's prediction
f = lm_xgb$model.predict(Xte)[[1]]               # the correction learned by xgboost alone
all.equal(lm_xgb$predict(Xte)[[1]], g + f, check.attributes = FALSE)
#> [1] TRUE
```

`lm_base` was fitted because it was not fitted yet. A gradient
transformer that is already fitted is used as it is; that matters later
in this vignette.

Because the prediction is a sum of stages, the variance of `y` that the
model explains can be split between them: the R-squared of the base
model alone, then the R-squared that each booster adds. Every regressor
draws this split with `plot.variance_explained()`:

``` r

lm_xgb$plot.variance_explained(Xte, yte)
```

The linear model explains a little over half of the variance, xgboost
adds about a third, and the rest is left unexplained. Other charts used
in this vignette: `plot.stages()` (score after each stage),
`plot.learning_curve()` (score against the number of trees, base model
included) and, for several models,
[`plot_metrics()`](https://genpack.github.io/rml/reference/plot_metrics.md)
and
[`plot_variance_explained()`](https://genpack.github.io/rml/reference/plot_metrics.md)
(see
[`vignette("rml-regression")`](https://genpack.github.io/rml/articles/rml-regression.md)
for the full list).

## A linear model boosted by xgboost

The idea is to let each algorithm do what it does best: the linear model
takes the linear part, and xgboost the curves and thresholds that the
linear model cannot fit. Compare xgboost on its own with xgboost
boosting the linear model, with the same settings, for several numbers
of trees:

``` r

rounds = c(25, 50, 100, 200, 400)
lm_with_interaction = function() REG.STATS.LNR(name = 'lm_int', transformers = list(
  MAP.RML.IDT(name = 'raw'), FET.RML.D2MUL(name = 'x1_x4', features.include = c('x1', 'x4'))))
compare_rounds = sapply(rounds, function(r){
  xgb = function(name, base = list()) REG.XGBOOST(name = name, nrounds = r, max_depth = 3, eta = 0.1, gradient_transformers = base)
  models = list(xgb_alone = xgb('xgb'),
                lm_boosted_by_xgb = xgb('lm_xgb', list(REG.STATS.LNR(name = 'lm'))),
                lm_int_boosted_by_xgb = xgb('lm_int_xgb', list(lm_with_interaction())))
  sapply(models, function(m){m$fit(Xtr, ytr); score(m)[['mae']]})
})
colnames(compare_rounds) = paste(rounds, 'trees')
round(compare_rounds, 3)
#>                       25 trees 50 trees 100 trees 200 trees 400 trees
#> xgb_alone                1.519    0.986     0.688     0.603     0.558
#> lm_boosted_by_xgb        1.283    1.182     1.053     0.822     0.619
#> lm_int_boosted_by_xgb    0.675    0.494     0.437     0.426     0.431
```

``` r

curves = data.frame(x = rep(rounds, each = 3), y = as.numeric(compare_rounds),
                    group = rep(c('xgboost alone', 'lm boosted by xgboost', 'lm with x1*x4 boosted by xgboost'), length(rounds)))
chart_lines(curves, title = 'Test MAE against the number of trees', xlab = 'number of trees (log scale)',
            ylab = 'test MAE', log_x = TRUE, markers = TRUE,
            hline = c(`true signal` = mean(abs(yte - signal[-train]))))
```

The plain linear model (orange) helps only when xgboost has very few
trees; with 50 to 200 trees it makes things worse. The reason is the
interaction `1.5*x1*x4`. Trees find an interaction by splitting on one
column and then on the other, and the greedy search takes the first
split only if it helps on its own. On the raw target, a split on `x1`
helps because of the main effect `2*x1`. The linear model removes that
main effect, so the residual holds a pure interaction: no single split
on `x1` or `x4` reduces the error, and xgboost needs many more trees to
find it.

Give the linear model the interaction, as a feature from its
`FET.RML.D2MUL` transformer, and the picture changes (green): the linear
model now takes everything that is linear in its features, xgboost only
has the sine and the thresholds left, and with 100 trees the pair is
close to the true signal, well ahead of xgboost with 400 trees. A base
model should explain its part of the signal completely; a part explained
halfway can leave a residual that is harder to learn than the original
target.

``` r

lm_int = lm_with_interaction()
lm_int_xgb = REG.XGBOOST(name = 'lm_int_xgb', nrounds = 150, max_depth = 3, eta = 0.1,
                         gradient_transformers = list(lm_int))
lm_int_xgb$fit(Xtr, ytr)
round(rbind(lm_int = score(lm_int), lm_int_boosted_by_xgb = score(lm_int_xgb)), 3)
#>                         mae  rmse r_squared
#> lm_int                1.810 2.154     0.704
#> lm_int_boosted_by_xgb 0.428 0.544     0.981
lm_int_xgb$plot.variance_explained(Xte, yte)
```

With the interaction, the linear model explains about 70% of the
variance on its own, and xgboost almost all of the rest. The learning
curve of the pair starts close to the error of the linear model (after
one tree) and reaches its best test error after about 100 trees:

``` r

lm_int_xgb$plot.learning_curve(Xte, yte, X_train = Xtr, y_train = ytr)
```

## The order matters

Boosting is not symmetric. Here xgboost is the base model and the linear
model (with the interaction) learns its correction:

``` r

xgb_base   = REG.XGBOOST(name = 'xgb_base', nrounds = 150, max_depth = 3, eta = 0.1)
xgb_lm_int = REG.STATS.LNR(name = 'xgb_lm_int', gradient_transformers = list(xgb_base), transformers = list(
  MAP.RML.IDT(name = 'raw'), FET.RML.D2MUL(name = 'x1_x4', features.include = c('x1', 'x4'))))
xgb_lm_int$fit(Xtr, ytr)
order_table = rbind(lm_int = score(lm_int), xgb = score(xgb_base),
                    lm_int_boosted_by_xgb = score(lm_int_xgb), xgb_boosted_by_lm_int = score(xgb_lm_int))
round(order_table, 3)
#>                         mae  rmse r_squared
#> lm_int                1.810 2.154     0.704
#> xgb                   0.621 0.825     0.957
#> lm_int_boosted_by_xgb 0.428 0.544     0.981
#> xgb_boosted_by_lm_int 0.575 0.751     0.964
plot_variance_explained(list(lm_int_boosted_by_xgb = lm_int_xgb, xgb_boosted_by_lm_int = xgb_lm_int,
                             xgb = xgb_base, lm_int = lm_int), Xte, yte)
```

A linear correction can only fix errors that are linear in its features.
xgboost leaves some of those (the part of the interaction it has not
found yet), so the linear model improves it, but it cannot touch the
sine and the thresholds that xgboost fits only roughly, and it ends well
behind the reverse order. The bars show it: as a booster, the linear
model adds only a few percent on top of xgboost. The rigid model makes
the better base, and the flexible model the better booster.

## A chain of three algorithms

A base model can have its own base model. Here the linear model is
boosted by xgboost, and that pair is boosted by a support vector
machine, which looks for smooth patterns that the trees left behind. The
plain linear model is used, so that each stage has something to add:

``` r

lm_1  = REG.STATS.LNR(name = 'lm_1')
xgb_2 = REG.XGBOOST(name = 'xgb_2', nrounds = 150, max_depth = 3, eta = 0.1, gradient_transformers = list(lm_1))
svm_3 = REG.E1071.SVM(name = 'svm_3', cost = 1, epsilon = 0.3, gradient_transformers = list(xgb_2))
svm_3$fit(Xtr, ytr)    # fits lm_1, then xgb_2 on its residual, then svm_3 on the residual of both
chain = rbind(`1. lm` = score(lm_1), `2. lm > xgb` = score(xgb_2), `3. lm > xgb > svm` = score(svm_3))
round(chain, 3)
#>                     mae  rmse r_squared
#> 1. lm             2.138 2.643     0.554
#> 2. lm > xgb       0.899 1.275     0.896
#> 3. lm > xgb > svm 0.562 0.781     0.961
```

Each stage is a complete model, so the score after every stage comes for
free:

``` r

svm_3$plot.stages(Xte, yte, metric = 'mae')
```

The SVM removes much of what the trees left. A radial kernel sees all
columns at once, so unlike a tree it does not need a helpful first split
to pick up the interaction. The share of the variance each stage
explains:

``` r

svm_3$plot.variance_explained(Xte, yte)
```

and the residuals of the test rows narrow at every stage:

``` r

plot_residual_distributions(list(`1. lm` = lm_1, `2. lm > xgb` = xgb_2, `3. lm > xgb > svm` = svm_3), Xte, yte,
                            title = 'Residuals after each stage of the chain')
```

## When the base model fits the training rows too well

An unfitted gradient transformer is trained on the same rows as the
model that boosts it, and the booster learns from the base model’s
residuals on those rows. If the base model memorises the training rows,
those residuals are much smaller than its errors on new rows, and the
booster learns from almost nothing. A random forest of deep trees is
such a model:

``` r

rf_base = REG.RANGER.RF(name = 'rf_base', num.trees = 300, min.node.size = 2)
rf_xgb  = REG.XGBOOST(name = 'rf_xgb', nrounds = 150, max_depth = 3, eta = 0.1, gradient_transformers = list(rf_base))
rf_xgb$fit(Xtr, ytr)
c(rf_residual_sd_train = sd(ytr - rf_base$predict(Xtr)[[1]]),
  rf_residual_sd_test  = sd(yte - rf_base$predict(Xte)[[1]])) %>% round(3)
#> rf_residual_sd_train  rf_residual_sd_test 
#>                0.512                1.337
round(rbind(rf = score(rf_base), rf_boosted_by_xgb = score(rf_xgb)), 3)
#>                     mae  rmse r_squared
#> rf                0.958 1.337     0.886
#> rf_boosted_by_xgb 0.766 1.056     0.929
```

The learning curve of the forest shows the gap between the two:

``` r

rf_base$plot.learning_curve(Xte, yte, X_train = Xtr, y_train = ytr)
```

The forest’s residuals on the training rows are about a third of its
residuals on the test rows. xgboost still improves the forest, but it
learns from residuals that understate the forest’s errors, and the pair
ends behind xgboost on its own. There are two remedies:

- Use a base model that does not memorise its training rows: a linear
  model, a shallow tree, a regularised model (for the forest, a larger
  `min.node.size`).
- Fit the base model on other rows first. A fitted gradient transformer
  is used as it is, so the booster then learns from residuals that look
  like the base model’s errors on new data.

``` r

half = sample(length(ytr), length(ytr)/2)
rf_first  = REG.RANGER.RF(name = 'rf_first', num.trees = 300, min.node.size = 2)
rf_first$fit(Xtr[half, ], ytr[half])                  # base model fitted on half of the rows
rf_xgb_2  = REG.XGBOOST(name = 'rf_xgb_2', nrounds = 150, max_depth = 3, eta = 0.1, gradient_transformers = list(rf_first))
rf_xgb_2$fit(Xtr[-half, ], ytr[-half])                # booster fitted on the other half
round(rbind(rf_on_half = score(rf_first), rf_on_half_boosted_by_xgb = score(rf_xgb_2)), 3)
#>                             mae  rmse r_squared
#> rf_on_half                1.103 1.519     0.853
#> rf_on_half_boosted_by_xgb 0.623 0.831     0.956
plot_metrics(list(rf = rf_base, `rf boosted by xgb (same rows)` = rf_xgb, `rf on half` = rf_first,
                  `rf on half boosted by xgb (other half)` = rf_xgb_2, `xgb alone` = xgb_base),
             Xte, yte, metrics = c('mae', 'rmse'))
```

The forest trained on half the rows is weaker on its own, but the pair
is much better than before, because xgboost now learns from honest
residuals. The same mechanism lets a model boost one trained elsewhere,
for example a production model trained last year, or a model loaded with
[`model_load()`](https://genpack.github.io/rml/reference/model_save.md).

## Several base models: ensembling gradient transformers

A model can have several gradient transformers. Their predictions are
combined row by row into one base prediction, and the model learns the
correction to that combination. The combining function is
`gradient_transformers_aggregator`, `mean` by default. It receives the
base predictions of one row, in the order of the list, and returns one
number.

Three different algorithms as base models, combined, then boosted by
xgboost:

``` r

bases = function() list(REG.STATS.LNR(name = 'lm'),
                        REG.E1071.SVM(name = 'svm', cost = 4, epsilon = 0.2),
                        REG.RANGER.RF(name = 'rf', num.trees = 300, min.node.size = 25))
mean_xgb = REG.XGBOOST(name = 'mean_xgb', nrounds = 100, max_depth = 3, eta = 0.05, gradient_transformers = bases())
mean_xgb$fit(Xtr, ytr)
base_scores = t(sapply(mean_xgb$gradient_transformers, score))
rownames(base_scores) = sapply(mean_xgb$gradient_transformers, function(m) m$name)
average = unlist(correlation(rowMeans(sapply(mean_xgb$gradient_transformers, function(m) m$predict(Xte)[[1]])), yte, metrics = metrics))
round(rbind(base_scores, average_of_the_three = average, average_boosted_by_xgb = score(mean_xgb)), 3)
#>                          mae  rmse r_squared
#> lm                     2.138 2.643     0.554
#> svm                    0.959 1.310     0.890
#> rf                     1.042 1.454     0.865
#> average_of_the_three   1.202 1.550     0.847
#> average_boosted_by_xgb 0.784 1.095     0.923
mean_xgb$plot.variance_explained(Xte, yte)
```

The combination of the three counts as one stage, and xgboost is the
second.

The weak linear model pulls the plain average of the three below the SVM
on its own, and xgboost, boosting the average, takes it well past the
SVM. The aggregator decides how much each base model counts:

``` r

aggregators = list(
  median   = median,
  weighted = function(v) sum(c(0.1, 0.5, 0.4)*v),   # weights of lm, svm and rf
  best     = function(v) v[2])                       # the svm only
agg_models = lapply(names(aggregators), function(a){
  m = REG.XGBOOST(name = paste0(a, '_xgb'), nrounds = 100, max_depth = 3, eta = 0.05,
                  gradient_transformers = bases(), gradient_transformers_aggregator = aggregators[[a]])
  m$fit(Xtr, ytr)
  m
})
names(agg_models) = names(aggregators)
agg_models = c(list(mean = mean_xgb), agg_models)
plot_metrics(agg_models, Xte, yte, metrics = c('mae', 'rmse'), title = 'Aggregators of the three base models, each boosted by xgboost')
```

``` r

plot_variance_explained(agg_models, Xte, yte)
```

The weighted sum, which gives the weak linear model little weight, is
the best base here. The 100% bars show where the difference comes from:
with the right weights, the base models explain more of the variance
before xgboost starts.

A weighted sum can also be fitted rather than chosen: a linear
regression with the base models as its **transformers** (not gradient
transformers) learns the weights from the data. That is stacking, shown
in
[`vignette("rml-ensembles-and-tools")`](https://genpack.github.io/rml/articles/rml-ensembles-and-tools.md).
A gradient transformer list can mix models and offset columns (next
section).

## A known baseline as an offset column

A gradient transformer can also be the name of a column of `X`. Its
values are used as the base prediction, so the model learns the
correction to a number you already have: a formula from domain
knowledge, last year’s estimate, or the prediction of a model outside
rml. Exclude the column from the features if it should only be the base:

``` r

X_off = X
X_off$baseline = 2*X$x1 - 1.5*X$x2 + 1   # a partial formula known in advance
off_xgb = REG.XGBOOST(name = 'baseline_xgb', nrounds = 150, max_depth = 3, eta = 0.1,
                      gradient_transformers = list('baseline'), features.exclude = 'baseline')
off_xgb$fit(X_off[train, ], ytr)
c(baseline_alone = unlist(correlation(X_off$baseline[-train], yte, metrics = 'mae')),
  baseline_boosted_by_xgb = unlist(off_xgb$performance(X_off[-train, ], yte, metrics = 'mae'))) %>% round(3)
#>          baseline_alone baseline_boosted_by_xgb 
#>                   2.441                   0.731
off_xgb$plot.variance_explained(X_off[-train, ], yte)
```

## Base and booster on different features

Every model in a network has its own features. Giving the base model and
the booster different columns makes the result an additive model: the
linear model handles the columns with a linear effect and the
interaction, and the booster only sees the columns it should explain. It
cannot then pick up signal in the base model’s columns, which keeps the
model easy to explain: the effect of `x1` is read from the linear
model’s coefficients alone.

``` r

linear_part = REG.STATS.LNR(name = 'linear_part', transformers = list(
  MAP.RML.IDT(name = 'linear_columns', features.include = c('x1', 'x2')),
  FET.RML.D2MUL(name = 'x1_x4', features.include = c('x1', 'x4'))))
tree_part = REG.XGBOOST(name = 'tree_part', nrounds = 150, max_depth = 3, eta = 0.1,
                        features.include = c('x3', 'x5', 'age'),
                        gradient_transformers = list(linear_part))
tree_part$fit(Xtr, ytr)
round(rbind(linear_part = score(linear_part), linear_part_boosted_by_tree_part = score(tree_part)), 3)
#>                                    mae  rmse r_squared
#> linear_part                      2.156 2.581     0.575
#> linear_part_boosted_by_tree_part 0.427 0.546     0.981
round(coef(linear_part$objects$model), 2)
#>       (Intercept) linear_columns_x1 linear_columns_x2     x1_x4_x1_X_x1 
#>              1.25              1.95             -1.46             -0.02 
#>     x1_x4_x1_X_x4     x1_x4_x4_X_x4 
#>              1.50              0.05
tree_part$plot.variance_explained(Xte, yte)
```

The coefficient of the `x1_X_x4` feature is the 1.5 of the true signal,
and those of `x1` and `x2` are close to 2 and -1.5. The linear part is
fitted first, on the target itself, and its estimates are right because
the other parts of the signal do not depend on its columns; its
intercept absorbs their average, and the booster fits the rest.
(`FET.RML.D2MUL` also makes the squares `x1_X_x1` and `x4_X_x4`, whose
coefficients are near 0.)

## The same networks from a config

[`model_from_config()`](https://genpack.github.io/rml/reference/model_from_config.md)
builds a network from yaml or json, with `gradient_transformers` nested
under the model that boosts them (see
[`vignette("rml-config-gallery")`](https://genpack.github.io/rml/articles/rml-config-gallery.md)).
The chain and the ensemble above:

``` r

chain_cfg = "
model:
  class: REG.E1071.SVM
  name: svm_3
  cost: 1
  epsilon: 0.3
  gradient_transformers:
  - class: REG.XGBOOST
    name: xgb_2
    nrounds: 150
    max_depth: 3
    eta: 0.1
    gradient_transformers:
    - class: REG.STATS.LNR
      name: lm_1
"
ensemble_cfg = "
model:
  class: REG.XGBOOST
  name: median_xgb
  nrounds: 100
  max_depth: 3
  eta: 0.05
  gradient_transformers_aggregator: median
  gradient_transformers:
  - {class: REG.STATS.LNR, name: lm}
  - {class: REG.E1071.SVM, name: svm, cost: 4, epsilon: 0.2}
  - {class: REG.RANGER.RF, name: rf, num.trees: 300, min.node.size: 25}
"
from_cfg = lapply(list(chain = chain_cfg, ensemble = ensemble_cfg), model_from_config)
for(m in from_cfg){m$fit(Xtr, ytr)}
round(t(sapply(from_cfg, score)), 3)
#>            mae  rmse r_squared
#> chain    0.562 0.781     0.961
#> ensemble 0.800 1.090     0.924
```

The aggregator is given by name in a config (`median`, `mean`, `max`, or
any function R can find).

## Summary

``` r

summary_table = rbind(
  `lm` = score(lm_1), `xgb (150 trees)` = score(xgb_base),
  `lm boosted by xgb` = score(xgb_2), `lm > xgb > svm` = score(svm_3),
  `mean(lm, svm, rf) boosted by xgb` = score(mean_xgb),
  `lm with x1*x4 boosted by xgb` = score(lm_int_xgb),
  `linear part + tree part` = score(tree_part),
  `true signal` = unlist(correlation(signal[-train], yte, metrics = metrics)))
round(summary_table[order(summary_table[, 'mae'], decreasing = TRUE), ], 3)
#>                                    mae  rmse r_squared
#> lm                               2.138 2.643     0.554
#> lm boosted by xgb                0.899 1.275     0.896
#> mean(lm, svm, rf) boosted by xgb 0.784 1.095     0.923
#> xgb (150 trees)                  0.621 0.825     0.957
#> lm > xgb > svm                   0.562 0.781     0.961
#> lm with x1*x4 boosted by xgb     0.428 0.544     0.981
#> linear part + tree part          0.427 0.546     0.981
#> true signal                      0.402 0.506     0.984
final = list(`lm` = lm_1, `xgb` = xgb_base, `lm > xgb` = xgb_2, `lm > xgb > svm` = svm_3,
             `mean(lm, svm, rf) > xgb` = mean_xgb, `lm with x1*x4 > xgb` = lm_int_xgb, `linear part > tree part` = tree_part)
plot_metrics(final, Xte, yte, metrics = c('mae', 'rmse'), predictions = list(`true signal` = signal[-train]))
```

``` r

plot_variance_explained(final, Xte, yte, predictions = list(`true signal` = signal[-train]))
```

In the last chart, each colour is a boosting stage, labelled with the
model that adds it. The best networks are those whose first stage takes
a clean part of the signal, such as the linear part with its
interaction, and leave the rest to a flexible booster.

## Things to know

- Every regressor supports gradient transformers. It is trained on
  `y - g` and predicts `g + f`. With several gradient transformers, g is
  their combination by `gradient_transformers_aggregator`.
- Fitting a model fits its unfitted gradient transformers on the same
  rows first. Fitted ones are used as they are, so a base model can be
  trained on other rows, or earlier.
- A base model that memorises its training rows leaves the booster
  little to learn. Prefer rigid or regularised base models, or fit the
  base model on other rows.
- `yin_transformer_function` (for example `log`) is applied before the
  residual is taken, so a model with a log target boosts its base models
  on the log scale. Unfitted base models are trained on the transformed
  target, so give them no target functions of their own.
  `yout_transformer_function` (for example `exp`) is applied after g is
  added back.
- Each stage is a full rml model: it can have its own transformers,
  features and settings, and its score can be read on its own.
- Classifiers boost on the log-odds scale and only some classifiers
  support it; see
  [`vignette("rml-gradient-boosting")`](https://genpack.github.io/rml/articles/rml-gradient-boosting.md).
