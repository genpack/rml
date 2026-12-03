# 14. Multi-class classification

Every rml classifier handles binary and multi-class targets. The number
of classes is found from `y` when the model is fitted:

- **Binary** targets (0/1, logical, or any two labels such as
  `'no'`/`'yes'`) give one output column, the probability of class 1
  (the second label), exactly as before.
- **Multi-class** targets (three labels or more, as a factor, character
  or numeric vector) give one column per class, named
  `<model>_probs_<class>`.

Algorithms that support multi-class targets are trained once on all
classes. Any other classifier, including your own, is trained
**one-vs-rest**: one binary model per class, with the probabilities
normalised to sum to 1.

| Multi-class support | Classes |
|----|----|
| Native, with gradient transformers | `CLS.XGBOOST`, `CLS.STATS.LR` (multinomial, `nnet`), `CLS.GLMNET.ENET`, `CLS.KERAS.DNN` |
| Native | `CLS.RANGER.RF`, `CLS.RPART.DT`, `CLS.E1071.NB`, all `CLS.SKLEARN*` classes |
| One-vs-rest | any other classifier (for example `CLS.HDPENREG.FLASSO`, `CLS.SPARKLYR.GBT`, your own classes) |

The vectors `mc_supporting_classifiers` and
`mc_gb_supporting_classifiers` hold the first two groups.

## Data

Three classes drawn from a softmax of linear and nonlinear scores:

``` r

library(rml)
set.seed(7)
n = 3000
X = data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = runif(n), x4 = rnorm(n))
S = cbind(0, 1.2*X$x1 - X$x2, - X$x1 + 2*(X$x3 > 0.5) + 1.5*X$x2*X$x4)
P = exp(S)/rowSums(exp(S))
y = factor(apply(P, 1, function(p) sample(c('low', 'mid', 'high'), 1, prob = p)), levels = c('low', 'mid', 'high'))
table(y)
#> y
#>  low  mid high 
#>  555  892 1553
train = sample(n, 2000)
Xtr = X[train, ]; ytr = y[train]; Xte = X[-train, ]; yte = y[-train]
```

## Fitting and predicting

A multi-class model is used like a binary one:

``` r

xgb = CLS.XGBOOST(name = 'xgb', nrounds = 60, max_depth = 3, eta = 0.1)
xgb$fit(Xtr, ytr)
xgb$type
#> [1] "Multi-class Classifier"
head(xgb$predict(Xte), 3)
#>   xgb_probs_low xgb_probs_mid xgb_probs_high
#> 1     0.2323284    0.65669542      0.1109762
#> 2     0.3072650    0.11489397      0.5778410
#> 3     0.3014539    0.05841893      0.6401272
```

The `return` setting chooses the output:

- `'probs'` (default): one probability column per class;
- `'logit'`: softmax margins, the log-probabilities centred to mean zero
  on each row;
- `'class'`: one column holding the most likely label, with the type of
  the original labels.

``` r

xgb$config$return = 'logit'
head(xgb$predict(Xte), 3)
#>   xgb_logit_low xgb_logit_mid xgb_logit_high
#> 1    -0.1000775      0.938991     -0.8389135
#> 2     0.1173709     -0.866330      0.7489591
#> 3     0.2959758     -1.345001      1.0490256
xgb$config$return = 'class'
table(predicted = xgb$predict(Xte)[[1]], actual = yte)
#>          actual
#> predicted low mid high
#>      high  82  77  463
#>      low   41  18   18
#>      mid   62 195   44
xgb$config$return = 'probs'
```

`predict_probs()` always returns the probabilities, with columns named
by class.

## Scoring

`performance()` scores a multi-class model with
[`multiclass_performance()`](https://genpack.github.io/rml/reference/multiclass_performance.md):
`'accuracy'`, `'log_loss'` (the default), `'brier'`, `'f1'` (macro),
`'auc'` (macro one-vs-rest) and `'gini'` (`2*auc - 1`).

``` r

models = list(
  CLS.STATS.LR(name = 'multinom'),
  CLS.GLMNET.ENET(name = 'enet', alpha = 0.5),
  CLS.RANGER.RF(name = 'rf', num.trees = 300, min.node.size = 10),
  CLS.RPART.DT(name = 'tree', max_depth = 5),
  xgb
)
scores = lapply(models, function(m){
  m$fit(Xtr, ytr)
  unlist(m$performance(Xte, yte, metrics = c('accuracy', 'log_loss', 'auc')))
})
round(do.call(rbind, scores) %>% `rownames<-`(sapply(models, function(m) m$name)), 3)
#>          accuracy log_loss   auc
#> multinom    0.671    0.773 0.787
#> enet        0.671    0.773 0.787
#> rf          0.701    0.712 0.826
#> tree        0.647    0.850 0.736
#> xgb         0.699    0.715 0.826
```

## One-vs-rest for any classifier

A classifier that only handles binary targets gets one binary model per
class. Here is a minimal class of our own, a `glm` logistic regression,
trained on the three classes:

``` r

MY.LOGIT = setRefClass('MY.LOGIT', contains = 'CLASSIFIER', methods = list(
  model.fit = function(X, y){objects$model <<- stats::glm(y ~ ., data = cbind(X, y = y), family = stats::binomial)},
  model.predict = function(X){data.frame(p = stats::predict(objects$model, X, type = 'response'))}
))
ovr = MY.LOGIT(name = 'ovr')
ovr$fit(Xtr, ytr)
length(ovr$objects$model)   # one glm per class
#> [1] 3
ovr$performance(Xte, yte, metrics = c('accuracy', 'log_loss'))
#> $accuracy
#> [1] 0.672
#> 
#> $log_loss
#> [1] 0.7848466
```

If your algorithm handles multi-class targets itself, override
`supports_multiclass()` to return `TRUE`: `model.fit()` then receives
the labels coded `0, 1, ..., K-1` (the order of `objects$classes`) and
`model.predict()` must return a K-column probability matrix.

## Boosting in softmax space

For a multi-class model, gradient transformers work as in multi-class
gradient boosting: the base model’s softmax margins (one per class) are
the starting point, and the boosting model learns a correction for each
class. Its output is `softmax(base margins + correction)`. The base
model must be a multi-class classifier with the same classes, or a set
of K margin columns of `X`.

A multinomial logistic regression boosted by xgboost:

``` r

lr  = CLS.STATS.LR(name = 'lr')
lrx = CLS.XGBOOST(name = 'lr_xgb', nrounds = 60, max_depth = 2, eta = 0.1, gradient_transformers = list(lr))
lrx$fit(Xtr, ytr)
c(lr = lr$performance(Xte, yte), lr_boosted_by_xgb = lrx$performance(Xte, yte))
#>                lr lr_boosted_by_xgb 
#>         0.7734305         0.7310022
```

And the other way round, xgboost boosted by an elastic net that learns a
linear correction (as an offset):

``` r

xg  = CLS.XGBOOST(name = 'xg', nrounds = 40, max_depth = 3, eta = 0.1)
xge = CLS.GLMNET.ENET(name = 'xg_enet', gradient_transformers = list(xg))
xge$fit(Xtr, ytr)
c(xgb = xg$performance(Xte, yte), xgb_boosted_by_enet = xge$performance(Xte, yte))
#>                 xgb xgb_boosted_by_enet 
#>           0.7326023           0.7229988
```

Several gradient transformers are combined cell by cell with
`gradient_transformers_aggregator` (default `mean`) before boosting.
Classifiers outside `mc_gb_supporting_classifiers` refuse gradient
transformers on a multi-class target.

## Multi-class models as transformers

A multi-class classifier used as a transformer gives one feature per
class. Here a small xgboost model feeds its three softmax margins
(`return = 'logit'`), together with the original features, to a
multinomial regression. The transformer is trained on the same rows as
the model using it, so keep it simple: a transformer that memorises the
training data (such as a deep random forest) makes its features look
better than they are.

``` r

stack = CLS.STATS.LR(name = 'stack',
                     transformers = list(CLS.XGBOOST(name = 'xgb_t', nrounds = 30, max_depth = 2, eta = 0.1, return = 'logit'),
                                         MAP.RML.IDT(name = 'raw')))
stack$fit(Xtr, ytr)
stack$objects$features$fname
#> [1] "xgb_t_logit_low"  "xgb_t_logit_mid"  "xgb_t_logit_high" "raw_x1"          
#> [5] "raw_x2"           "raw_x3"           "raw_x4"
stack$performance(Xte, yte, metrics = c('accuracy', 'log_loss'))
#> $accuracy
#> [1] 0.686
#> 
#> $log_loss
#> [1] 0.7415664
```

The same works across labels: a multi-class model can be a transformer
of a binary classifier (or regressor) trained on another target, and
binary models can feed a multi-class one.

``` r

is_high = as.numeric(ytr == 'high')
bin = CLS.XGBOOST(name = 'is_high', nrounds = 30, max_depth = 2,
                  transformers = list(CLS.GLMNET.ENET(name = 'enet_t'), MAP.RML.IDT(name = 'raw2')))
bin$fit(Xtr, is_high)
bin$performance(Xte, as.numeric(yte == 'high'), metrics = 'gini')
#> [1] 0.7007038
```

## Good to know

- Set `classes` (for example `classes = c('low', 'mid', 'high')`) when a
  training sample may miss a class, such as in small cross-validation
  splits; the model then always returns all the columns.
- Row sampling by class ratio (`smp.class_ratio`) needs a binary target;
  `smp.num_rows` and `smp.sample_ratio` work with any target.
- `threshold` and `threshold_determination` apply to binary models only.
