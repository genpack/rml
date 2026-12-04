# rml

**rml builds networks of machine learning models.** Classifiers,
regressors, encoders, scalers and feature generators from R and Python
packages (stats, xgboost, rpart, e1071, glmnet, ranger, keras,
scikit-learn, category_encoders and more) all share one interface, so
you can stack them, nest them and boost one algorithm with another: a
logistic regression boosted by xgboost, then boosted again by a neural
network.

``` r

lr  = CLS.STATS.LR(name = 'lr')
xgb = CLS.XGBOOST(name = 'xgb', nrounds = 100, gradient_transformers = list(lr))
dnn = CLS.KERAS.DNN(name = 'dnn', epochs = 10, gradient_transformers = list(xgb))
dnn$fit(X, y)   # fits lr, then xgb on top of lr, then dnn on top of xgb
```

## Installation

rml and its companion package rutils are installed from GitHub:

``` r

# install.packages("remotes")
remotes::install_github("genpack/rutils")
remotes::install_github("genpack/rml")
```

Each algorithm needs its own package (xgboost, rpart, glmnet, keras, …),
listed under `Suggests`, so install only those you use. The
[installation section of Getting
started](https://genpack.github.io/rml/articles/rml-getting-started.html#installation)
lists the package behind every class, a one-line install for a complete
setup and the Python modules. On Windows on ARM, use the native ARM64
build of R: the x64 build from CRAN can fail to install packages under
emulation. The scikit-learn and other Python-based classes reach Python
through reticulate; see
[`?python_setup`](https://genpack.github.io/rml/reference/python_setup.md)
and the [troubleshooting
article](https://genpack.github.io/rml/articles/rml-troubleshooting.html).

## The idea

### One base class, one class per package and algorithm

Every model inherits from the abstract reference class `MODEL`.
Classifiers inherit from `CLASSIFIER` and regressors from `REGRESSOR`,
which add what all of them share: thresholds, metrics, cross-validation,
charts and boosting. Each package and algorithm then gets its own class,
named `TYPE.PACKAGE.ALGORITHM`:

| Prefix | Type | Examples |
|----|----|----|
| `CLS` | Binary classifiers | `CLS.STATS.LR`, `CLS.XGBOOST`, `CLS.KERAS.DNN`, `CLS.RPART.DT`, `CLS.SKLEARN.KNN` |
| `REG` | Regressors | `REG.STATS.LNR`, `REG.XGBOOST`, `REG.RANGER.RF`, `REG.GLMNET.ENET`, `REG.KERAS.DNN` |
| `ENC` | Categorical encoders | `ENC.RML.TE`, `ENC.SKLEARN.OHE`, `ENC.CATEGORY_ENCODERS.JSTN` |
| `MAP` | One-to-one mappers | `MAP.RML.ZFS`, `MAP.SKLEARN.QT`, `MAP.STATS.PCA`, `MAP.PYLMNN.LMNN` |
| `BIN` | Binners and clustering | `BIN.RML.OBB`, `BIN.KMEANS.KMC`, `BIN.SMBINNING.OB` |
| `FET` | Feature generators | `FET.RML.D2MUL`, `FET.SKLEARN.MFG` |
| `FNT` | Function transformers | `FNT.RML.LOG`, `FNT.RML.LOGIT`, `FNT.RML.POLY` |
| `ENS` | Ensemblers | `ENS.RML.AGGR`, `ENS.RML.BS` |

All of them are used the same way: `model$fit(X, y)`,
`model$predict(X)`, `model$performance(X, y)`,
`model$performance.cv(X, y)`, `model$reset()` and `model$deep_copy()`.
Arguments rml does not reserve for itself are passed on to the
underlying algorithm. You can write your own class by inheriting from
the class that fits your needs and still get everything else for free.

### Transformers: models that feed models

A model’s `transformers` are models too. When the model is fitted it
fits its transformers, binds their outputs and trains on those columns;
[`predict()`](https://rdrr.io/r/stats/predict.html) runs the same chain.
A classifier can therefore be a feature of another classifier
(stacking), an encoder can feed a scaler that feeds a clustering model
that feeds a target encoder, and so on to any depth. Add the identity
mapper `MAP.RML.IDT` to keep the raw columns next to the transformed
ones.

### Gradient transformers: boosting across algorithms

A model’s `gradient_transformers` are its **base models**. The model
starts from their output and learns to correct it, which is the idea
behind gradient boosting, except that every stage can be a different
algorithm.

- **Regressors** are trained on the residual `y - g`, where `g` is the
  gradient transformer’s prediction, and add `g` back when predicting.
  Every regressor gets this from `REGRESSOR`.
- **Binary classifiers** correct the base model on the log-odds scale,
  `P(y = 1) = sigmoid(g + f(x))`. This needs support from the algorithm:
  `CLS.XGBOOST` uses `g` as the base margin, `CLS.STATS.LR` as a `glm`
  offset and `CLS.KERAS.DNN` adds it inside a custom logistic loss.
  [`gb_supporting_classifiers()`](https://genpack.github.io/rml/reference/gb_supporting_classifiers.md)
  lists them.

When a model has several gradient transformers their outputs are
combined into one before it learns the correction
(`gradient_transformers_aggregator`, the mean by default). A gradient
transformer can also be the name of a column holding a known offset,
such as the score of a production model.

### Networks of models

Because transformers and gradient transformers nest freely, a single
model object can be a whole network. `model$plot.network()` draws it;
this one is the `three_level_boost` network from the [config
gallery](https://genpack.github.io/rml/articles/rml-config-gallery.html),
a scikit-learn lasso boosted by xgboost, boosted again by a logistic
regression, each with its own feature transformers:

![A network of rml models: transformers feed each model, and gradient
transformers link a scikit-learn lasso, an xgboost model and a logistic
regression in a three-level boosting
chain.](reference/figures/README-network.png)

## Quick start

``` r

library(rml)

set.seed(42)
n = 2000
X = data.frame(age = runif(n, 18, 80), income = rlnorm(n, 10, 0.5),
               score = rnorm(n), tenure = rpois(n, 5),
               region = sample(c('north', 'south', 'east', 'west'), n, replace = TRUE))
y = as.numeric(runif(n) < plogis(-4 + 0.05*X$age + 0.8*X$score + 0.1*X$tenure))
train = sample(n, 1500)

# A classifier
lr = CLS.STATS.LR(name = 'lr', features.include = c('age', 'income', 'score', 'tenure'))
lr$fit(X[train, ], y[train])
lr$performance(X[-train, ], y[-train], metrics = c('gini', 'log_loss'))

# Transformers: the raw numeric columns plus a target-encoded region, fed to xgboost
numerics = c('age', 'income', 'score', 'tenure')
xgb = CLS.XGBOOST(name = 'xgb', nrounds = 100, max_depth = 3, eta = 0.1,
                  transformers = list(MAP.RML.IDT(name = 'raw', features.include = numerics),
                                      ENC.RML.TE(name = 'te', features.include = 'region')))
xgb$fit(X[train, ], y[train])
xgb$performance(X[-train, ], y[-train], metrics = 'gini')

# Gradient transformers: xgboost learns only what the logistic regression missed
lr_boosted_by_xgb = CLS.XGBOOST(name = 'lr_xgb', nrounds = 60, max_depth = 3, eta = 0.1,
                                gradient_transformers = list(lr$deep_copy()),
                                features.exclude = 'region')
lr_boosted_by_xgb$fit(X[train, ], y[train])
lr_boosted_by_xgb$performance(X[-train, ], y[-train], metrics = 'gini')

# The same for regression: xgboost trained on the residual of a linear model
y_reg = 2*X$score + 0.01*sqrt(X$income) + sin(X$age / 10) + rnorm(n)
lm = REG.STATS.LNR(name = 'lm', features.exclude = 'region')
boosted = REG.XGBOOST(name = 'lm_xgb', nrounds = 100, max_depth = 3, eta = 0.1,
                      features.exclude = 'region', gradient_transformers = list(lm))
boosted$fit(X[train, ], y_reg[train])
boosted$performance(X[-train, ], y_reg[-train], metrics = c('mae', 'rmse'))
# Share of the variance explained by each boosting stage
boosted$plot.variance_explained(X[-train, ], y_reg[-train])

# Save and load the whole network
model_save(boosted, tempdir())
boosted2 = model_load('lm_xgb', tempdir())
```

## Networks from config files

The same networks can be written in yaml or json and built with
[`model_from_config()`](https://genpack.github.io/rml/reference/model_from_config.md),
which keeps model architectures readable, comparable and under version
control:

``` yaml
model:
  class: CLS.XGBOOST
  name: xgb_boosts_scorecard
  hyper_parameters: {nrounds: 120, max_depth: 3, eta: 0.05}
  transformers:
  - {class: MAP.RML.IDT, name: numerics, features: [age, income, tenure]}
  - {class: ENC.RML.TE, name: employment_rate, features: [employment]}
  gradient_transformers:
  - class: CLS.STATS.LR
    name: base_scorecard
    transformers:
    - {class: MAP.RML.ZFS, name: linear, features: [tenure, num_accounts]}
    - {class: FNT.RML.LOG, name: log_income, features: [income]}
```

``` r

model = model_from_config('network.yml')
model$fit(X, y)
model$plot.network()
```

## More features

- **Preprocessing and sampling** in every model’s config: missing value
  masking, outlier trimming, column filters, and up-sampling,
  down-sampling or SMOTE of the training rows (`smp.*` settings).
- **Thresholds and metrics**: probability, logit or class output;
  thresholds chosen for maximum F1 and other criteria;
  [`correlation()`](https://genpack.github.io/rml/reference/correlation.md)
  and `error_metrics` cover Gini, AUC, log loss, lift, F1, MAE, RMSE,
  MAPE and more.
- **Model search**:
  [`evaluate_models()`](https://genpack.github.io/rml/reference/evaluate_models.md),
  [`service_models()`](https://genpack.github.io/rml/reference/service_models.md),
  [`feature_booster()`](https://genpack.github.io/rml/reference/feature_booster.md),
  [`hp_booster()`](https://genpack.github.io/rml/reference/hp_booster.md)
  and templates
  ([`build_model_from_template()`](https://genpack.github.io/rml/reference/build_model_from_template.md))
  to cross-validate and compare many models.
- **Charts**: network diagrams, feature importance, actual against
  predicted, residuals, learning curves, variance explained per boosting
  stage, and model comparison charts
  ([`plot_metrics()`](https://genpack.github.io/rml/reference/plot_metrics.md)
  and friends), interactive with plotly when it is installed.
- **Parallel fitting** of transformers and models.

## Learn more

The [documentation site](https://genpack.github.io/rml/) has a help page
for every class and function and these articles:

- [Getting
  started](https://genpack.github.io/rml/articles/rml-getting-started.html)
- [Pipelines with
  transformers](https://genpack.github.io/rml/articles/rml-pipelines.html)
- [Boosting with gradient
  transformers](https://genpack.github.io/rml/articles/rml-gradient-boosting.html)
- [Multi-class
  classification](https://genpack.github.io/rml/articles/rml-multiclass.html)
- [Model and argument
  reference](https://genpack.github.io/rml/articles/rml-reference.html)
- [Transformers: encoders, mappers, binners, clustering and feature
  generators](https://genpack.github.io/rml/articles/rml-transformers.html)
- [Ensembles, boosters, model search and
  tools](https://genpack.github.io/rml/articles/rml-ensembles-and-tools.html)
- [Deep neural networks with keras, compared with
  XGBoost](https://genpack.github.io/rml/articles/rml-deep-learning.html)
- [Troubleshooting](https://genpack.github.io/rml/articles/rml-troubleshooting.html)
- [Showcase: R and scikit-learn models, interactive charts and model
  networks](https://genpack.github.io/rml/articles/rml-showcase.html)
- [Model networks from config files: a
  gallery](https://genpack.github.io/rml/articles/rml-config-gallery.html)
- [Regression: comparing
  regressors](https://genpack.github.io/rml/articles/rml-regression.html)
- [Boosting regressors with gradient
  transformers](https://genpack.github.io/rml/articles/rml-regression-boosting.html)
- [Neural network regression with
  keras](https://genpack.github.io/rml/articles/rml-neural-regression.html)

Inside R, `browseVignettes('rml')` lists them and
[`?MODEL`](https://genpack.github.io/rml/reference/MODEL-class.md)
describes the settings shared by all models.

## License

MIT © Nima Ramezani
