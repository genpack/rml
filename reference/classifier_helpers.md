# Helpers shared by all classifiers

Steps of fitting and prediction shared by binary and multi-class
classifiers. Methods of
[`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md)
call them; a class with several parents (like
[`CLS.SKLEARN-class`](https://genpack.github.io/rml/reference/CLS.SKLEARN-class.md))
calls them in its own methods.

- `classifier_setup_classes(model, y)` stores the class labels in
  `model$objects$classes`.

- `classifier_prepare_fit(model, y)` and
  `classifier_finish_fit(model, X, y)` run before and after
  [`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)'s
  `fit()`.

- `classifier_fit_model(model, X, y)` and
  `classifier_predict_model(model, X)` train and run the algorithm,
  one-vs-rest when needed.

- `multiclass_gradient(model, X, y)` is the aggregated softmax margin
  matrix of the gradient transformers.

- `softmax_rows(Z)` turns margins into probabilities;
  `softmax_margins(P)` turns probabilities into margins.

## Usage

``` r
classifier_setup_classes(model, y)

classifier_prepare_fit(model, y)

classifier_finish_fit(model, X, y)

classifier_fit_model(model, X, y)

classifier_predict_model(model, X)

softmax_rows(Z)

softmax_margins(P, eps = 1e-15)

multiclass_gradient(model, X, y = NULL)
```

## Arguments

- model:

  A
  [`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md)
  object.

- y:

  Target vector.

- X:

  Input data.

- Z, P:

  Matrices of margins or probabilities, one column per class.

- eps:

  Smallest probability before taking logs.
