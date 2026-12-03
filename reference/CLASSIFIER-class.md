# Abstract base class of binary classifiers

All rml classifiers are binary: `model.predict()` returns the
probability of class 1, and the `return` setting converts it to log-odds
or 0/1 classes. When the classifier has gradient transformers their
output (log-odds) is added before that conversion. Inherit from this
class to write your own classifier: implement `model.fit(X, y)` and
`model.predict(X)`.

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `return`:

  `'probs'` (default), `'logit'` or `'class'`.

- `return_type_in_output`:

  Add the return type to the output column name. Default TRUE.

- `threshold`:

  Probability threshold for `return = 'class'`. Default 0.5.

- `threshold_determination`:

  `'set_as_config'` (default), `'maximum_f1'`, `'maximum_chi'` or
  `'label_rate_quantile'`: how the threshold is chosen on the training
  data.

- `metric`:

  Main metric, default `'gini'` (`'f1'` for class output).

- `metrics`:

  Default metrics of `performance()`, default `'pearson'`.

- `sig_level`:

  Significance level used by some subclasses. Default 0.1.

## Methods

- `predict_probs(X)`:

  Probabilities of class 1 as a vector, whatever `return` is set to.

- `set_threshold(X, y)`:

  Chooses `threshold` according to `threshold_determination`.

## See also

[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md),
[`classifier_transform_yout`](https://genpack.github.io/rml/reference/classifier_transform_yout.md)
