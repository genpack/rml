# Cross-validate a list of models

Runs `performance.cv()` for each model and stores the result in
`objects$performance.cv`. The `multicore` version runs the models in
parallel.

## Usage

``` r
evaluate_models(models, X, y)

evaluate_models.multicore(models, X, y, n_jobs = parallel::detectCores() - 1)
```

## Arguments

- models:

  Named `list` of models.

- X:

  Features.

- y:

  Target.

- n_jobs:

  Number of cores.

## Value

The list of models.
