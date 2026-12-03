# Try adding features to a model

Builds `n_experiment` copies of `base_model`, each with a random subset
of extra columns, cross-validates them and returns the best one if it
beats the base model.

## Usage

``` r
feature_booster(base_model, X, y, n_experiment = 10, subset_size = 10)
```

## Arguments

- base_model:

  Model object.

- X:

  Features (all candidate columns).

- y:

  Target.

- n_experiment:

  Number of copies.

- subset_size:

  Extra columns per copy.

## Value

The best model, or `NULL` if none improved.
