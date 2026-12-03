# 6. Ensembles, boosters, model search and tools

This vignette covers combining models (ensemblers), improving a model
automatically (boosters and random search with templates), comparing
many models, and the helper functions for evaluating features, choosing
cut points, handling outliers and clustering.

``` r

library(rml)
set.seed(3)
n = 3000
X = data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = runif(n), x4 = rnorm(n), x5 = rnorm(n),
               noise1 = rnorm(n), noise2 = runif(n))
logit = 1.5*X$x1 - X$x2 + 2*(X$x3 > 0.7) + ifelse(X$x4 > 0, X$x5, -X$x5)
y = as.numeric(runif(n) < plogis(logit))
train = sample(n, 2000)
Xtr = X[train, ];  ytr = y[train]
Xte = X[-train, ]; yte = y[-train]
gini = function(model) model$performance(Xte, yte, metrics = 'gini')
```

## Ensemblers

### ENS.RML.AGGR: averaging models

`ENS.RML.AGGR` outputs a row-wise aggregate of its inputs. With
classifiers as transformers it averages their probabilities. It is
itself a classifier, so `return`, thresholds and `performance()` work as
usual.

| Argument | Meaning | Default |
|----|----|----|
| `aggregator` | Name of the function applied to each row (`'mean'`, `'median'`, `'max'`, …) | `'mean'` |

``` r

lr  = CLS.STATS.LR(name = 'lr')
xgb = CLS.XGBOOST(name = 'xgb', nrounds = 80, max_depth = 3, eta = 0.1)
avg = ENS.RML.AGGR(name = 'avg', verbose = 0, transformers = list(lr, xgb))
avg$fit(Xtr, ytr)
c(lr = gini(lr), xgb = gini(xgb), average = gini(avg))
#>        lr       xgb   average 
#> 0.6670459 0.6907347 0.6906729
```

Fitting the ensemble fitted `lr` and `xgb` too, since transformers are
fitted with their parent.

### ENS.RML.BS: a supervisor that picks a model per row

`ENS.RML.BS` combines two classifiers (its pupils). For each training
row, the pupil to follow is the one with the higher probability when
`y = 1` and the lower one when `y = 0`. A supervisor classifier learns
that choice from the other inputs; at prediction, the chosen pupil’s
probability is returned. Give it the two pupils and a `MAP.RML.IDT` that
passes the raw columns to the supervisor.

| Argument | Meaning | Default |
|----|----|----|
| `pupils` | Names of the two input columns holding the pupils’ probabilities | outputs of the classifier transformers |
| `model_class` | Class of the supervisor | `'CLS.XGBOOST'` |
| `model_config` | `list` of arguments of the supervisor | [`list()`](https://rdrr.io/r/base/list.html) |

Here one pupil sees only `x1` to `x3` and the other only `x4`, `x5`; the
supervisor sees everything:

``` r

bs = ENS.RML.BS(name = 'bs', verbose = 0, model_config = list(nrounds = 50, max_depth = 3),
  transformers = list(
    CLS.STATS.LR(name = 'p1', features.include = c('x1', 'x2', 'x3')),
    CLS.XGBOOST(name = 'p2', nrounds = 50, max_depth = 2, features.include = c('x4', 'x5')),
    MAP.RML.IDT(name = 'raw')))
bs$fit(Xtr, ytr)
c(pupil1 = gini(bs$transformers[[1]]), pupil2 = gini(bs$transformers[[2]]), supervised = gini(bs))
#>     pupil1     pupil2 supervised 
#>  0.6661308  0.2834867  0.6738883
```

### Stacking

Any model can combine others: a logistic regression on the outputs of
other models is a stacked ensemble. Its coefficients are the weights it
gives each model.

``` r

stack = CLS.STATS.LR(name = 'stack', verbose = 0, transformers = list(
  CLS.STATS.LR(name = 'm1'),
  CLS.XGBOOST(name = 'm2', nrounds = 80, max_depth = 3, eta = 0.1)))
stack$fit(Xtr, ytr)
gini(stack)
#> [1] 0.6449688
stack$objects$model$coefficients
#> (Intercept)    m1_probs    m2_probs 
#>   -3.169217   -5.394462   11.774822
```

The stacking model here is trained on the same rows its transformers
were trained on, which favours the more overfitted model. Fit the
transformers on other data first (a fitted transformer is not refitted)
when this matters.

### Boosting

Gradient transformers, where one model learns to correct another, have
their own vignette:
[`vignette('rml-gradient-boosting')`](https://genpack.github.io/rml/articles/rml-gradient-boosting.md).

## Cross-validation

`performance.cv(X, y)` trains a copy of the model on random subsets and
scores it on held-out rows. It returns a list of scores, one per test
set. The settings are model arguments:

| Argument | Meaning | Default |
|----|----|----|
| `cv.ntrain` | Number of training subsets | 1 |
| `cv.ntest` | Test sets per training subset | 5 |
| `cv.train_ratio` | Share of rows used for training | 0.5 |
| `cv.test_ratio` | Share of the remaining rows in each test set | 0.2 |
| `cv.set` | List of fixed validation sets, `list(list(X = , y = ), ...)`, used instead of random test sets | none |
| `metrics` | Metrics reported (see [`correlation()`](https://genpack.github.io/rml/reference/correlation.md) below) | `'pearson'` for classifiers, `'mae'` for regressors |

``` r

m = CLS.XGBOOST(name = 'cvm', nrounds = 60, max_depth = 3, cv.ntrain = 2, cv.ntest = 3,
                cv.train_ratio = 0.7, metrics = c('gini', 'log_loss'))
scores = m$performance.cv(X, y)
do.call(rbind, lapply(scores, unlist))
#>           gini  log_loss
#> [1,] 0.7357220 0.4479857
#> [2,] 0.6126088 0.5426772
#> [3,] 0.6825397 0.5048772
#> [4,] 0.6927264 0.4850268
#> [5,] 0.7258044 0.4492159
#> [6,] 0.6402597 0.5202941
```

`evaluate_models(models, X, y)` runs `performance.cv` for each model of
a named list and stores the scores in `model$objects$performance.cv`.

## Comparing models: service_models

[`service_models()`](https://genpack.github.io/rml/reference/service_models.md)
fits a list of models, predicts a test set, scores every model and
returns the best one with a results table (one row per model feature,
with the model’s scores).

``` r

candidates = list(
  CLS.STATS.LR(name = 'logistic'),
  CLS.XGBOOST(name = 'xgb_shallow', nrounds = 100, max_depth = 2, eta = 0.1),
  CLS.XGBOOST(name = 'xgb_deep', nrounds = 100, max_depth = 5, eta = 0.05))
res = service_models(candidates, Xtr, ytr, Xte, yte, metrics = c('gini', 'log_loss'),
                     reported_parameters = c('max_depth'))
#> 
#>  Fitting model logistic of type Binary Classifier: Logistic Regression ... Done!
#>  Fitting model xgb_shallow of type Binary Classifier: Extreme Gradient Boosting ... Done!
#>  Fitting model xgb_deep of type Binary Classifier: Extreme Gradient Boosting ... Done!
#>  Generate output column(s) from model logistic ... Done! 
#> 
#>  Generate output column(s) from model xgb_shallow ... Done! 
#> 
#>  Generate output column(s) from model xgb_deep ... Done!
res$best_model$name
#> [1] "xgb_deep"
res$best_performance
#> [1] 0.6935912
unique(res$results[c('model', 'gini', 'log_loss', 'max_depth')])
#>          model      gini  log_loss max_depth
#> 1     logistic 0.6670459 0.4952281        NA
#> 8  xgb_shallow 0.6894157 0.4804031         2
#> 15    xgb_deep 0.6935912 0.4768819         5
```

## Boosters

### hp_booster: try values of one hyper-parameter

`hp_booster(base, parameter, values, ...)` makes one copy of `base` per
value of `parameter`, then calls
[`service_models()`](https://genpack.github.io/rml/reference/service_models.md)
with the remaining arguments.

``` r

base = CLS.XGBOOST(name = 'xgb', nrounds = 100, eta = 0.1)
hp = hp_booster(base, 'max_depth', c(1, 3, 6), X_train = Xtr, y_train = ytr,
                X_test = Xte, y_test = yte, metrics = 'gini', reported_parameters = 'max_depth')
#> 
#>  Fitting model xgb_HPB1 of type Binary Classifier: Extreme Gradient Boosting ... Done!
#>  Fitting model xgb_HPB2 of type Binary Classifier: Extreme Gradient Boosting ... Done!
#>  Fitting model xgb_HPB3 of type Binary Classifier: Extreme Gradient Boosting ... Done!
#>  Generate output column(s) from model xgb_HPB1 ... Done! 
#> 
#>  Generate output column(s) from model xgb_HPB2 ... Done! 
#> 
#>  Generate output column(s) from model xgb_HPB3 ... Done!
unique(hp$results[c('model', 'max_depth', 'gini')])
#>       model max_depth      gini
#> 1  xgb_HPB1         1 0.6874371
#> 8  xgb_HPB2         3 0.6983768
#> 15 xgb_HPB3         6 0.7006068
```

### feature_booster: try adding features

`feature_booster(base_model, X, y, n_experiment, subset_size)` builds
`n_experiment` copies of the model, each with `subset_size` extra
columns drawn at random from those it does not use yet. It
cross-validates them and returns the best copy if its mean score beats
the base model, otherwise `NULL`. The score is the model’s first
`metrics` entry.

``` r

small = CLS.STATS.LR(name = 'small', features.include = c('x1', 'noise1'), metrics = 'gini',
                     cv.ntest = 3, verbose = 0)
boosted = feature_booster(small, X, y, n_experiment = 4, subset_size = 2)
#> Evaluating model:  small_boost_1  ...Done! 
#> Evaluating model:  small_boost_2  ...Done! 
#> Evaluating model:  small_boost_3  ...Done! 
#> Evaluating model:  small_boost_4  ...Done! 
#> 
#>  Boosting Succeeded. Performance improved from 0.485557032986303 to 0.520772866437169
if(!is.null(boosted)) boosted$config$features.include
#> [1] "x1"     "noise1" "x3"     "x5"
```

## Random model search with templates

`build_model_from_template(template_name, ...)` creates a model with
random settings from a named list of templates. Each template gives the
class, sets or random functions for its arguments, and which other
templates may become its transformers and with what probability. The
package ships `default_templates`; you can pass your own list.

``` r

my_templates = list(
  xgb = list(class = 'CLS.XGBOOST', nrounds = c(50, 100), max_depth = 2:5, eta = c(0.05, 0.1),
             transformers = list(list(templates = 'zscore', probability = 0.5))),
  zscore = list(class = 'MAP.RML.ZFS'))
set.seed(10)
search = lapply(1:4, function(i) build_model_from_template('xgb', model_name = paste0('try', i),
                                                           templates = my_templates))
sapply(search, function(m) c(name = m$name, nrounds = m$config$nrounds, max_depth = m$config$max_depth,
                             transformers = length(m$transformers)))
#>              [,1]   [,2]   [,3]   [,4]  
#> name         "try1" "try2" "try3" "try4"
#> nrounds      "100"  "50"   "100"  "100" 
#> max_depth    "5"    "3"    "4"    "3"   
#> transformers "1"    "1"    "1"    "0"
```

`names(default_templates)` lists the shipped templates;
[`?build_model_from_template`](https://genpack.github.io/rml/reference/build_model_from_template.md)
describes the template fields.

## Feature evaluation

`evaluate_features(X, y, metrics)` scores every column against the
target, with summary statistics when `extra_info = TRUE`:

``` r

ef = evaluate_features(X, y, metrics = c('gini', 'pearson'), extra_info = FALSE)
ef[order(-abs(ef$gini)), ]
#>             pearson         gini
#> x1      0.411092702  0.480832753
#> x2     -0.296463557 -0.348281180
#> x3      0.198069949  0.229946265
#> x4     -0.026890152 -0.038586440
#> noise1 -0.023783415 -0.029989260
#> noise2  0.010414195  0.012301051
#> x5     -0.009119543 -0.006156687
```

`correlation(x, y, metrics)` is the function behind every
`performance()` call. `x` can be a vector or a table (one score per
column). Probability metrics include `gini`, `aurc` (AUC), `log_loss`,
`pearson` and `lift`; with a `threshold` or `quantiles`, classification
metrics such as `precision`, `recall`, `f1`, `accuracy` and `mcc` are
available too (see
[`?correlation`](https://genpack.github.io/rml/reference/correlation.md)
for the full list).

``` r

p = xgb$predict(Xte)[[1]]
unlist(correlation(p, yte, metrics = c('gini', 'log_loss', 'precision', 'recall', 'f1'), threshold = 0.5))
#>      gini  log_loss precision    recall        f1 
#> 0.6907347 0.4777409 0.7915966 0.8037543 0.7976291
```

## Choosing a cut point

[`optSplit.chi()`](https://genpack.github.io/rml/reference/optimal_split.md)
and
[`optSplit.f1()`](https://genpack.github.io/rml/reference/optimal_split.md)
find the cut point of a score that best separates the classes, by
chi-square association or by F1.
[`scorer()`](https://genpack.github.io/rml/reference/scorer.md) gives
the confusion counts and rates of a binary prediction.

``` r

d = data.frame(score = p, label = yte)
unlist(optSplit.chi(d, num_col = 'score', cat_col = 'label'))
#>        split  correlation       pvalue 
#> 6.594516e-01 2.891174e-01 7.742412e-65
unlist(optSplit.f1(d, prob_col = 'score', label_col = 'label'))
#>       split          tp          fp          tn          fn   precision 
#>   0.4425630 503.0000000 145.0000000 270.0000000  83.0000000   0.7762346 
#>      recall          f1 
#>   0.8583618   0.8152350
d$pred = as.numeric(d$score > 0.5)
unlist(scorer(d, prediction_col = 'pred', actual_col = 'label')[c('tp', 'fp', 'fn', 'tn', 'precision', 'recall', 'f1')])
#>          tp          fp          fn          tn   precision      recall 
#> 471.0000000 124.0000000 115.0000000 290.0000000   0.7915966   0.8037543 
#>          f1 
#>   0.7976291
```

Classifiers use these to set their own threshold:
`threshold_determination = 'maximum_f1'` or `'maximum_chi'` (see
[`vignette('rml-reference')`](https://genpack.github.io/rml/articles/rml-reference.md)).

## Outliers and data checks

`outlier(x, sd_threshold)` flags values more than `sd_threshold`
standard deviations from the mean (optionally repeated on the remaining
values with `recursive = TRUE`). `trim_outliers(X)` clips them in every
column; models do this during training with `pp.trim_outliers = TRUE`.

``` r

v = c(rnorm(200), 15, -12)
which(outlier(v, sd_threshold = 4))
#> [1] 201 202
range(trim_outliers(data.frame(v = v))$v)
#> [1] -2.409253  3.562547
```

Other helpers: `remove_invariant_features(X)` drops constant columns,
`group_features(X)` groups columns by their number of distinct values,
`int_ordinals(X)` turns whole-number columns into integers, and
`na2median(X)` fills missing values with column medians.

## Clustering helpers

`elbow(M, num.clusters)` runs k-means for several numbers of clusters,
returns the within-group sum of squares (`wgss`), the clusterings
(`clst`) and a suggested number of clusters (`bnc`, chosen by
[`best_num_clusters()`](https://genpack.github.io/rml/reference/best_num_clusters.md)):

``` r

M = scale(X[c('x1', 'x2', 'x3')])
el = elbow(M, num.clusters = c(2, 3, 4, 6, 8, 12), doPlot = FALSE)
round(el$wgss)
#>  NC2  NC3  NC4  NC6  NC8 NC12 
#> 6757 5507 4460 3405 2850 2186
el$bnc
#> [1] 4
```

`cluster_tree(distmat)` runs a hierarchical clustering on a distance
matrix and reports the clusters for each number of clusters. These
functions underlie the `BIN.*` clustering transformers described in
[`vignette('rml-transformers')`](https://genpack.github.io/rml/articles/rml-transformers.md).

## Saving and loading

`model_save(model, path)` writes the model, with its transformers and
any Python or keras objects, into the folder `path/<model name>`.
`model_load(name, path)` reads it back.

``` r

folder = tempfile()
model_save(avg, folder)
avg2 = model_load('avg', folder)
all.equal(avg$predict(Xte[1:5, ]), avg2$predict(Xte[1:5, ]))
#> [1] TRUE
```
