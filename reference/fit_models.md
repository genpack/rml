# Fit or predict a list of models

`fit_models` trains each model of a list, optionally in parallel;
`predict_models` binds their predictions column-wise. Used by
`transform_x()` to fit and run transformers.

## Usage

``` r
fit_models(models, X, y, num_cores = 1, verbose = 1, remove_failed_models = T)

predict_models(models, X, num_cores = 1, verbose = 1)
```

## Arguments

- models:

  `list` of model objects.

- X:

  Features.

- y:

  Target.

- num_cores:

  Number of cores (1 runs sequentially).

- verbose:

  Verbosity level.

- remove_failed_models:

  `logical` drop models that fail to fit instead of stopping.

## Value

`fit_models`: list of fitted models. `predict_models`: `data.frame`.
