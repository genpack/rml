# 1. Getting started with rml

rml builds machine learning models as R Reference Class objects. Every
model, whether a classifier, a regressor, an encoder or a scaler,
inherits from the abstract class `MODEL`, so they all share the same
interface:

| Method | What it does |
|----|----|
| `model$fit(X, y)` | Trains the model (and all its transformers) on a data.frame `X` and a target vector `y`. |
| `model$predict(X)` | Returns a data.frame with the model output. |
| `model$performance(X, y, metrics)` | Scores predictions against `y` (classifiers and regressors). |
| `model$performance.cv(X, y)` | Repeated train/test cross-validation. |
| `model$reset()` | Forgets the training so the model can be fitted again. |
| `model$deep_copy()` | Copies the model with all its transformers. |

Class names follow the pattern `TYPE.PACKAGE.ALGORITHM`, for example
`CLS.XGBOOST` (classifier, xgboost package) or `MAP.RML.ZFS` (mapper
written in rml, z-factor scaling). The types are `CLS` (binary
classifiers), `REG` (regressors), `ENC` (encoders), `MAP` (one-to-one
mappers), `BIN` (binners), `FET` (feature generators), `FNT` (function
transformers) and `ENS` (ensemblers).

## Installation

### R

rml needs R 4.0.0 or later. Use the R build that matches your processor:

- **Windows on Intel or AMD (x64)**, **macOS** and **Linux**: install R
  from [CRAN](https://cran.r-project.org/).
- **Windows on ARM (Snapdragon / Copilot+ PCs)**: CRAN only offers the
  x64 build of R for Windows, which runs on ARM under emulation. Under
  emulation, R processes that load some compiled packages (rlang among
  them) can exit with an error code, so package installs fail with
  messages such as `ERROR: lazy loading failed for package 'rml'`.
  Install the native ARM64 build instead. It is built by the R
  community, not by CRAN, and published at
  [github.com/r-devel/windows-arm64/releases](https://github.com/r-devel/windows-arm64/releases):
  download the installer of the current release (for example
  `R-4.6.1-aarch64.exe`) and run it. Its
  [`install.packages()`](https://rdrr.io/r/utils/install.packages.html)
  gets ARM64 binaries from [R-universe](https://cran.r-universe.dev)
  without any setup. Packages that must be built from source also need
  the ARM64 toolchain, [Rtools45
  aarch64](https://cran.r-project.org/bin/windows/Rtools/rtools45/rtools.html).
  Check which build you are running with `R.version$arch`: it should say
  `aarch64`. Python must match R’s architecture (see *Python* below),
  and TensorFlow, which the keras classes need, has no native Windows
  ARM64 build.

### rml and the packages it always needs

rml and its companion package rutils are installed from GitHub. dplyr
and magrittr come from CRAN and are installed with them.

``` r

install.packages("remotes")
remotes::install_github("genpack/rutils")
remotes::install_github("genpack/rml")
```

### Packages for each algorithm

Each algorithm is only loaded when you use its class, so install the
packages of the classes you need:

| R package | Needed for |
|----|----|
| xgboost | `CLS.XGBOOST`, `REG.XGBOOST` |
| rpart | `CLS.RPART.DT`, `REG.RPART.DT` |
| e1071 | `CLS.E1071.NB`, `REG.E1071.SVM` |
| glmnet | `CLS.GLMNET.ENET`, `REG.GLMNET.ENET` |
| ranger | `CLS.RANGER.RF`, `REG.RANGER.RF` |
| nnet | multi-class `CLS.STATS.LR` (multinomial regression) |
| keras, tensorflow | `CLS.KERAS.DNN`, `REG.KERAS.DNN` (also need Python, see below) |
| reticulate | every class with `SKLEARN`, `CATEGORY_ENCODERS` or `PYLMNN` in its name |
| fastDummies | `ENC.FASTDUMMIES.OHE` |
| smbinning | `BIN.SMBINNING.OB` |
| skmeans | spherical k-means in the clustering tools |
| mlr | `CLS.MLR` |
| HDPenReg | `CLS.HDPENREG.FLASSO` |
| sparklyr, dbplyr | `CLS.SPARKLYR.GBT` and the `spark.*` functions |

### Packages for charts, configs and tools

| R package | Used for |
|----|----|
| plotly | interactive charts (base graphics are used without it) |
| DiagrammeR, visNetwork or igraph | `plot.network()` diagrams (the first one installed is used) |
| DT, htmlwidgets, crosstalk, reshape2 | interactive tables and [`binary_class_bar()`](https://genpack.github.io/rml/reference/binary_class_plots.md) / [`binary_class_pie()`](https://genpack.github.io/rml/reference/binary_class_plots.md) |
| yaml, jsonlite | [`model_from_config()`](https://genpack.github.io/rml/reference/model_from_config.md) with yaml or json configs |
| doParallel | fitting models in parallel |
| purrr, stringr | the model search tools |
| knitr, rmarkdown | building these vignettes |

To install all the CRAN packages for a complete setup:

``` r

install.packages(c(
  # algorithms
  "xgboost", "rpart", "e1071", "glmnet", "ranger", "fastDummies", "smbinning", "skmeans",
  # Python bridge and neural networks
  "reticulate", "keras", "tensorflow",
  # charts, configs and tools
  "plotly", "DiagrammeR", "visNetwork", "igraph", "DT", "htmlwidgets", "crosstalk", "reshape2",
  "yaml", "jsonlite", "doParallel", "purrr", "stringr", "knitr", "rmarkdown"))
# Optional: Spark, mlr and fused lasso classifiers
install.packages(c("sparklyr", "dbplyr", "mlr", "HDPenReg"))
```

Some of these packages may not be available for every platform or R
version;
[`install.packages()`](https://rdrr.io/r/utils/install.packages.html)
reports the ones it could not install, and the rest of rml works without
them.

### Python

The Python-based classes run through reticulate and need these Python
modules:

| Python module | Needed for |
|----|----|
| scikit-learn, joblib | `CLS.SKLEARN.*`, `MAP.SKLEARN.*`, `ENC.SKLEARN.OHE`, `BIN.SKLEARN.KMC`, `FET.SKLEARN.MFG` |
| xgboost | `CLS.SKLEARN.XGB`, `REG.SKLEARN.XGB` |
| category_encoders | `ENC.CATEGORY_ENCODERS.*` |
| pylmnn | `MAP.PYLMNN.LMNN` (metric learning) |
| smote-variants | `smp.method = 'smote'` up-sampling |
| tensorflow | `CLS.KERAS.DNN`, `REG.KERAS.DNN` |

The simplest setup lets reticulate manage the Python. Run this in a new
R session before creating any Python-based model (or put it in
`~/.Rprofile`):

``` r

reticulate::py_require(c("scikit-learn", "joblib", "xgboost", "category_encoders",
                         "pylmnn", "smote-variants", "tensorflow"))
```

To use a Python of your own instead, and for common errors, see
[`?python_setup`](https://genpack.github.io/rml/reference/python_setup.md)
and the *Troubleshooting* vignette. Python must have the same
architecture as R.

### Check your setup

``` r

R.version$arch    # x86_64, or aarch64 for ARM64 R
pkgs = c("xgboost", "rpart", "e1071", "glmnet", "ranger", "keras", "reticulate", "plotly", "DiagrammeR", "yaml")
sapply(pkgs, requireNamespace, quietly = TRUE)
if(requireNamespace("reticulate", quietly = TRUE))
  sapply(c("sklearn", "xgboost", "category_encoders", "pylmnn", "tensorflow"), reticulate::py_module_available)
```

## A first model

``` r

library(rml)
```

## A small dataset

All vignettes use simulated data so they run anywhere.

``` r

set.seed(42)
n = 2000
X = data.frame(age = runif(n, 18, 80), income = rlnorm(n, 10, 0.5),
               score = rnorm(n), tenure = rpois(n, 5))
logit = -4 + 0.05*X$age + 0.8*X$score + 0.1*X$tenure
y = as.numeric(runif(n) < 1/(1 + exp(-logit)))

train = sample(n, 1500)
X_train = X[train, ]; y_train = y[train]
X_test  = X[-train, ]; y_test  = y[-train]
```

## Training a classifier

Arguments given to the constructor go into the model’s `config` list.
rml reads the settings it knows (see the *Model and argument reference*
vignette); everything else is passed to the underlying algorithm.

``` r

lr = CLS.STATS.LR(name = 'lr')
lr$fit(X_train, y_train)
head(lr$predict(X_test))
#>     lr_probs
#> 1 0.41718689
#> 2 0.14113618
#> 3 0.64686161
#> 4 0.13015969
#> 5 0.63764212
#> 6 0.01212006
```

The output column is named `<model name>_<return type>`. Set
`name_in_output = FALSE` or `return_type_in_output = FALSE` to drop
either part.

``` r

xgb = CLS.XGBOOST(name = 'xgb', nrounds = 100, max_depth = 3, eta = 0.1)
xgb$fit(X_train, y_train)
head(xgb$predict(X_test))
#>    xgb_probs
#> 1 0.28602357
#> 2 0.16489891
#> 3 0.69794641
#> 4 0.05306296
#> 5 0.67451900
#> 6 0.02461877
```

Any argument that rml does not reserve for itself (here `max_depth` and
`eta`) is passed to
[`xgboost::xgb.train`](https://rdrr.io/pkg/xgboost/man/xgb.train.html)
as a booster parameter.

## Output type and threshold

Binary classifiers return probabilities by default. Use
`return = 'logit'` for log-odds and `return = 'class'` for 0/1 labels.
The class threshold is `threshold` (default 0.5), or can be chosen
during training with `threshold_determination`:

``` r

lr_class = CLS.STATS.LR(name = 'lrc', return = 'class', threshold_determination = 'maximum_f1')
lr_class$fit(X_train, y_train)
lr_class$config$threshold
#> [1] 0.3334121
table(predicted = lr_class$predict(X_test)[[1]], actual = y_test)
#>          actual
#> predicted   0   1
#>         0 257  51
#>         1  78 114
```

## Measuring performance

`performance()` compares the model output with the labels using
[`correlation()`](https://genpack.github.io/rml/reference/correlation.md),
which supports many metrics: `gini`, `aurc`, `log_loss`, `pearson`,
`f1`, `precision`, `recall`, `accuracy`, `lift`, and more (see
[`?correlation`](https://genpack.github.io/rml/reference/correlation.md)).

``` r

lr$performance(X_test, y_test, metrics = c('gini', 'log_loss', 'lift'))
#> $gini
#> [1] 0.5641429
#> 
#> $log_loss
#> [1] 0.5268785
#> 
#> $lift
#> [1] 1.873278
```

Cross-validation draws `cv.ntrain` training samples of `cv.train_ratio`
of the rows, and for each of them `cv.ntest` test samples of
`cv.test_ratio` of the remaining rows. The model itself is not changed:
a deep copy is trained.

``` r

cv_model = CLS.STATS.LR(name = 'lrcv', cv.ntrain = 2, cv.ntest = 3, cv.train_ratio = 0.7, cv.test_ratio = 0.5)
scores = cv_model$performance.cv(X, y, metrics = 'gini')
unlist(scores)
#> [1] 0.5986867 0.6499919 0.6006647 0.6011326 0.5657865 0.5487670
```

## Feature information

After fitting, `objects$features` lists the features the model used,
with their class and importance (when the algorithm provides one).

``` r

lr$objects$features
#>    fname  fclass n_unique importance
#> 1    age numeric     1500   1.000000
#> 2 income numeric     1500   0.000000
#> 3  score numeric     1500   1.000000
#> 4 tenure integer       16   0.989808
```

Use `features.include` or `features.exclude` to choose the input
columns:

``` r

lr2 = CLS.STATS.LR(name = 'lr2', features.include = c('age', 'score'))
lr2$fit(X_train, y_train)
lr2$objects$features$fname
#> [1] "age"   "score"
```

## Regression

Regressors work the same way. Their default metric is the mean absolute
error.

``` r

y_reg = 2*X$score + 0.01*X$income^0.5 + rnorm(n)
reg = REG.STATS.LNR(name = 'lm')
reg$fit(X_train, y_reg[train])
reg$performance(X_test, y_reg[-train])
#> [1] 0.8332195
```

[`vignette("rml-regression")`](https://genpack.github.io/rml/articles/rml-regression.md)
compares the regressors of all supported packages, and
[`vignette("rml-regression-boosting")`](https://genpack.github.io/rml/articles/rml-regression-boosting.md)
shows how regressors boost one another.

## Saving and loading

[`model_save()`](https://genpack.github.io/rml/reference/model_save.md)
writes the model and the native files of Python-based models to a folder
named after the model;
[`model_load()`](https://genpack.github.io/rml/reference/model_save.md)
reads it back.

``` r

folder = tempfile()
model_save(lr, folder)
lr_loaded = model_load('lr', folder)
all.equal(lr$predict(X_test), lr_loaded$predict(X_test))
#> [1] TRUE
```

## Where to go next

- *2. Pipelines with transformers*: feed model outputs into other models
  and build networks.
- *3. Boosting with gradient transformers*: boost one algorithm with
  another.
- *4. Model and argument reference*: every class and every config
  argument.
- *5. Transformers*: encoders, mappers, binners, clustering, feature
  generators and function transformers, with an example of each.
- *6. Ensembles, boosters, model search and tools*: ensemblers,
  cross-validation, comparing models, boosters, templates and helper
  functions.
- *7. Troubleshooting*: setting up Python for the scikit-learn and other
  Python-based classes, and common errors.

Every class and function also has a help page, for example
[`?CLS.XGBOOST`](https://genpack.github.io/rml/reference/CLS.XGBOOST-class.md),
[`?ENC.RML.TE`](https://genpack.github.io/rml/reference/ENC.RML.TE-class.md)
or
[`?correlation`](https://genpack.github.io/rml/reference/correlation.md).
