# Legacy genetic feature search

Functions of the older genetic feature search in gentools.R, kept for
existing code.

## Usage

``` r
immune(flist, features, level, columns)

getFeatureValue.logical(flist, name, dataset)

getFeatureValue.multiplicative(flist, name, dataset)

genBinFeatBoost.fit(
  X,
  y,
  target = 0.9,
  epochs = 10,
  max_fails = 2,
  cycle_survivors = 500,
  cycle_births = 2000,
  final_survivors = 5,
  metric = cross_enthropy
)

createFeatures(flist, nf, types, prefix = "FEAT", X, y)

getFeatureValue(flist, fnames, X)
```

## Arguments

- flist:

  Feature list.

- features:

  Features.

- level:

  Level.

- columns:

  Columns.

- dataset:

  Data.

- X:

  Features.

- y:

  Target.

- target, epochs, max_fails, cycle_survivors, cycle_births,
  final_survivors, metric:

  Search settings.

- nf:

  Number of features.

- types:

  Feature types.

- prefix:

  Name prefix.

- fnames, name:

  Feature names.
