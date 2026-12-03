# Save and load models

`model_save` writes the model (as RDS) and the native files of
Python-based or keras models into the folder `<path>/<model name>`.
`model_load` reads it back.

## Usage

``` r
model_save(model, path = getwd())

model_load(model_name, path = getwd(), update = F)
```

## Arguments

- model:

  Model object.

- path:

  Parent folder.

- model_name:

  Name of the saved model (its folder name).

- update:

  `logical` rebuild the object with the current class definitions (see
  [`model_update`](https://genpack.github.io/rml/reference/model_update.md)).

## Value

`model_load` returns the model.

## Examples

``` r
X = data.frame(a = rnorm(100)); y = as.numeric(X$a > 0)
m = CLS.STATS.LR(name = 'lr'); m$fit(X, y)
#> Warning: glm.fit: algorithm did not converge
#> Warning: glm.fit: fitted probabilities numerically 0 or 1 occurred
folder = tempfile()
model_save(m, folder)
m2 = model_load('lr', folder)
```
