# Abstract base class of all rml models

`MODEL` is the root of the rml class hierarchy. Every classifier,
regressor and transformer (encoder, mapper, binner, feature generator,
function transformer, ensembler) inherits from it. Subclasses only
implement `model.fit(X, y)` and `model.predict(X)`; `MODEL` provides
everything else: input column selection, transformers, gradient
transformers, row sampling, preprocessing, feature elimination, output
naming, cross-validation, saving and copying.

Arguments passed to the constructor (or inside `config = list(...)`) are
stored in the `config` field. Names listed in the `reserved_words` field
are rml settings; any other name is passed to the underlying algorithm
(for example `max_depth` to xgboost).

## Fields

- `name`:

  `character` model name. Used as prefix of output columns and as file
  name when saving.

- `type`:

  `character` model type, e.g. `'Binary Classifier'`, `'Encoder'`.

- `package`:

  `character` name of the package providing the algorithm.

- `package_language`:

  `character` `'R'` or `'Python'`.

- `packages_required`:

  `character` packages loaded on parallel workers.

- `description`:

  `character` short description of the algorithm.

- `reserved_words`:

  `character` config names used by rml and not passed to the algorithm.

- `config`:

  `list` all settings of the model.

- `fitted`:

  `logical` TRUE once the model is trained.

- `transformers`:

  `list` of models whose outputs are the input features of this model.

- `gradient_transformers`:

  `list` of base models (or column names of `X`) this model boosts: they
  are boosted by this model, which learns to correct their output.
  Several outputs are combined by `gradient_transformers_aggregator`.

- `yin_transformers,yout_transformers`:

  `list` reserved for target transformation functions.

- `objects`:

  `list` fitted state: `model` (the trained object), `features` (table
  of the features used, with class and importance), `fitting_time` (when
  fitting finished), `fitting_duration` (seconds), `n_output`.

## Methods

- `fit(X, y)`:

  Trains the model and all its transformers and gradient transformers.
  Does nothing if already fitted.

- `predict(X)`:

  Returns a data.frame of model outputs, named `<name>_<output>`.

- `reset(reset_transformers = TRUE, reset_gradient_transformers = TRUE, set_features.include = TRUE)`:

  Makes the model unfitted. With no transformers and
  `set_features.include = TRUE`, the features used so far are written to
  `features.include`, so refitting uses the same features.

- `performance(X, y, metrics)`:

  Score of the predictions against `y` (classifiers and regressors), see
  [`correlation`](https://genpack.github.io/rml/reference/correlation.md).

- `performance.cv(X, y, metrics)`:

  Repeated train/test cross-validation on a deep copy of the model.

- `deep_copy(name_suffix = NULL)`:

  Copy of the model, its transformers and gradient transformers.

- `info.features()`, `info.model()`, `info.transformers()`,
  `info.edge_list()`:

  Information about the features and the network of models.

- `info.network()`:

  `list(nodes, links)` of the model network: transformers feed their
  parent, gradient transformers are boosted by it.

- `from_config(config, root = NULL)`:

  Sets the model's parameters, transformers and gradient transformers
  from a yaml or json file, yaml or json text, or a list, and returns
  the model. See
  [`model_from_config`](https://genpack.github.io/rml/reference/model_from_config.md)
  for the format.

- `plot.importance(top = 20, plotter)`:

  Bar chart of the feature importance of a fitted model. Regressors have
  more plotters, see
  [`REGRESSOR-class`](https://genpack.github.io/rml/reference/REGRESSOR-class.md).

- `plot.network(plotter, legend)`:

  Draws the network: `'DiagrammeR'` (default; Graphviz layout, boxes
  fitted to labels, hover a node for details), `'visNetwork'`
  (interactive, through rvis if installed, otherwise visNetwork) or
  `'igraph'` (static). Falls back to the next installed package.

- `model.save(path)`, `model.load(path)`:

  Save or load native model files; use
  [`model_save`](https://genpack.github.io/rml/reference/model_save.md)
  and
  [`model_load`](https://genpack.github.io/rml/reference/model_save.md).

- `supports_gradient_transformers()`:

  TRUE if training uses the output of gradient transformers.

## Configuration

Input columns:

- `features.include`, `features.exclude`:

  Input columns to use or drop, before transformers run.

- `features.include.at`, `features.exclude.at`:

  Columns to keep or drop after the transformers ran.

- `column_filters`:

  List of filters on the feature table, each
  `list(column = , filter = )` with `filter` written as R code. Default
  `list(list(column = 'n_unique', filter = ' > 1'))` removes constant
  columns.

- `pp.coerce_integer_features`:

  Convert numeric columns holding whole numbers to integer. Default
  FALSE.

Output:

- `name_in_output`:

  Prefix output column names with the model name. Default TRUE.

- `keep_columns`:

  Also return the input columns the model did not use. Default FALSE.

- `keep_features`:

  Also return the input columns the model used. Default FALSE.

- `pass_columns`, `remove_columns`:

  Restrict which input columns are passed when either switch above is
  on.

- `save_predictions`:

  Reuse the last prediction when
  [`predict()`](https://rdrr.io/r/stats/predict.html) is called again
  with the same data. Default FALSE.

Preprocessing:

- `pp.mask_missing_values`:

  Value replacing missing values, in training and prediction.

- `pp.trim_outliers`:

  Clip outliers of each column in the training data. Default FALSE.
  Related: `pp.trim_outliers.sd_threshold` (4),
  `pp.trim_outliers.adaptive` (FALSE), `pp.trim_outliers.recursive`
  (FALSE).

- `eda.enabled`:

  Add moments, quantiles, missing and unique counts to
  `objects$features`. Default FALSE.

Row sampling (binary targets):

- `smp.enabled`:

  Turn sampling on. Default FALSE.

- `smp.method`:

  `'upsample'` (default), `'downsample'` or `'smote'` (Python package
  smote_variants).

- `smp.class_ratio`:

  Target share of class 1 after balancing.

- `smp.sample_ratio`, `smp.num_rows`:

  Share or maximum number of rows kept.

- `smp.config`:

  Arguments of the SMOTE oversampler; `model` selects the smote_variants
  class.

Feature elimination:

- `fe.enabled`:

  Drop features with importance not above the threshold and retrain.
  Default FALSE.

- `fe.importance_threshold`:

  Threshold, default 0. `fe.quantile` sets it as a quantile of the
  importances instead.

- `fe.recursive`:

  Repeat until no feature is below the threshold. Default FALSE.

Target transformation and boosting:

- `yin_transformer_function`, `yin_transformer_arguments`:

  Function (and extra arguments: a single value or a list) applied to
  `y` before training.

- `yout_transformer_function`, `yout_transformer_arguments`:

  Function (and extra arguments: a single value or a list) applied to
  the output.

- `gradient_transformers_aggregator`:

  Function combining several gradient transformer outputs per row.
  Default `mean`.

Cross-validation and metrics:

- `metrics`:

  Default metrics of `performance()`.

- `cv.ntrain`, `cv.ntest`:

  Number of training samples (1) and test samples per training sample
  (5).

- `cv.train_ratio`, `cv.test_ratio`:

  Share of rows for training (0.5) and of the remaining rows for testing
  (0.2).

- `cv.set`:

  List of validation sets `list(list(X = , y = ))` used instead of
  random test samples.

- `cv.reset_transformer`:

  Refit transformers in each cross-validation round. Default TRUE.

Runtime:

- `verbose`:

  0 silences progress messages. Default 1, or the value of
  `options(rml.verbose = )` so that `options(rml.verbose = 0)` silences
  all models of a session.

- `mc.num_cores`:

  Cores used to fit and run transformers in parallel. Default 1.

- `remove_failed_transformers`:

  Drop transformers that fail to fit instead of stopping. Default TRUE.

## See also

[`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md),
[`REGRESSOR-class`](https://genpack.github.io/rml/reference/REGRESSOR-class.md),
[`vignette('rml-reference', package = 'rml')`](https://genpack.github.io/rml/articles/rml-reference.md)

## Examples

``` r
X = data.frame(a = rnorm(200), b = rnorm(200))
y = as.numeric(X$a + rnorm(200) > 0)
model = CLS.STATS.LR(name = 'lr', transformers = list(MAP.RML.ZFS(name = 'z')), verbose = 0)
model$fit(X, y)
head(model$predict(X))
#>     lr_probs
#> 1 0.38512324
#> 2 0.38875904
#> 3 0.84859617
#> 4 0.03880277
#> 5 0.12467739
#> 6 0.97647390
model$objects$features
#>   fname  fclass n_unique importance
#> 1   z_a numeric      200          1
#> 2   z_b numeric      200          0
```
