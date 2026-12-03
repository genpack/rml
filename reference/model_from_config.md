# Build a model from a yaml or json config

Creates a model, with its transformers and gradient transformers, from a
config: a yaml or json file, a yaml or json string, or a `list`. Use
[`vignette('rml-config-gallery')`](https://genpack.github.io/rml/articles/rml-config-gallery.md)
for examples.

## Usage

``` r
model_from_config(config, root = NULL)
```

## Arguments

- config:

  `character` path of a .yml, .yaml or .json file, yaml or json text, or
  a `list`.

- root:

  `character` folder against which relative feature file paths are
  resolved. Default: the config file's folder, or the working directory.

## Value

An unfitted model.

## Config format

A model is a set of parameters:

- `class`:

  Class of the model, e.g. `CLS.XGBOOST`. Required. A `-` is read as
  `_`.

- `name`:

  Name of the model. Default: the class's short name and a number, e.g.
  `xgboost_1`.

- `features`:

  Input columns of the model (its `features.include`). Without them, the
  model's own feature selection applies, e.g. an encoder takes the
  categorical columns. Each element is a column name or a file of names:
  `file_path` (csv, tsv, rds, txt, yaml or json; relative to the config
  file) and optional `operations`, a list of `fun` (a dplyr verb such as
  `filter` or `pull`, or `head`) and `arguments` (R code, as text).

- `transformers`, `gradient_transformers`:

  Lists of model configs, built the same way. A gradient transformer is
  the base model the model boosts; it can also be the name of a column
  of offsets.

- `hyper_parameters`:

  Optional block of parameters (also `hyperparameters`, `parameters` or
  `config`). Its content is merged with the other parameters, so a
  parameter can be written in the block or next to `class`, but not in
  both.

- any other key:

  A parameter of the model, e.g. `nrounds`, `fe.enabled` or
  `column_filters`.

The master model is either the root of the config or the block under key
`model`. With a `model` block, root-level `features` and
`hyper_parameters` belong to the master model.

## See also

[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
(method `from_config()`)

## Examples

``` r
cfg = "
model:
  class: CLS.STATS.LR
  name: lr_on_encodings
  transformers:
  - class: ENC.RML.TE
    name: te
  - class: MAP.RML.ZFS
    name: z
    features: [a, b]
"
model = model_from_config(cfg)
X = data.frame(a = rnorm(300), b = rnorm(300), g = sample(letters[1:5], 300, replace = TRUE))
y = as.numeric(X$a + (X$g == 'a') + rnorm(300) > 0.5)
model$fit(X, y)
#> 
#>  Fitting model te of type Encoder: Target Encoder ... Done!
#>  Fitting model z of type Mapper: ZFactor Standard Scaler ... Done!
#>  Generate output column(s) from model te ... Done! 
#> 
#>  Generate output column(s) from model z ... Done! 
head(model$predict(X))
#> 
#>  Generate output column(s) from model te ... Done! 
#> 
#>  Generate output column(s) from model z ... Done! 
#>   lr_on_encodings_probs
#> 1            0.58660269
#> 2            0.07280079
#> 3            0.51889863
#> 4            0.35769342
#> 5            0.64670695
#> 6            0.05948805
```
