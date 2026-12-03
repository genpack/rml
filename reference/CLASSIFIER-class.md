# Abstract base class of classifiers

Base class of all rml classifiers, binary and multi-class. The number of
classes is found from the target `y` when the model is fitted:

- **Binary** (0/1, logical, or any target with two labels):
  `model.predict()` returns the probability of class 1 (the second
  label), and the `return` setting converts it to log-odds or 0/1
  classes. Gradient transformer output (log-odds) is added before that
  conversion.

- **Multi-class** (three labels or more, given as a factor, character or
  numeric vector): the model returns one column per class,
  `<name>_probs_<class>`. With `return = 'logit'` the columns are
  softmax margins (log-probabilities centred to mean zero per row); with
  `return = 'class'` there is one column holding the most likely label.
  Gradient transformers must be multi-class classifiers with the same
  classes (or a set of margin columns, one per class): their margins are
  added in softmax space, so the model learns a correction on top of
  them, as with multi-class gradient boosting.

Algorithms that support multi-class targets themselves (see
[`mc_supporting_classifiers`](https://genpack.github.io/rml/reference/mc_supporting_classifiers.md))
are trained once on all classes. Any other classifier is trained
one-vs-rest: one binary model per class, whose probabilities are
normalised to sum to 1.

Inherit from this class to write your own classifier: implement
`model.fit(X, y)` and `model.predict(X)`. For a multi-class target
`model.fit()` receives `y` coded as `0, 1, ..., K-1` (the position of
the label in `objects$classes`, minus one). If your algorithm handles
that natively, override `supports_multiclass()` to return TRUE and
return a K-column probability matrix from `model.predict()`; otherwise
do nothing and one-vs-rest is used.

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `return`:

  `'probs'` (default), `'logit'` or `'class'`.

- `return_type_in_output`:

  Add the return type to the output column name. Default TRUE.

- `classes`:

  Optional vector of class labels, in the order of the output columns.
  By default the levels of a factor target, or the sorted unique values
  of any other target. Set it when a training sample may miss a class.

- `threshold`:

  Probability threshold for `return = 'class'` (binary only). Default
  0.5.

- `threshold_determination`:

  `'set_as_config'` (default), `'maximum_f1'`, `'maximum_chi'` or
  `'label_rate_quantile'`: how the threshold is chosen on the training
  data (binary only).

- `metric`:

  Main metric, default `'gini'` (`'f1'` for class output).

- `metrics`:

  Default metrics of `performance()`: `'pearson'` for binary models,
  `'log_loss'` for multi-class models (see
  [`multiclass_performance`](https://genpack.github.io/rml/reference/multiclass_performance.md)).

- `sig_level`:

  Significance level used by some subclasses. Default 0.1.

## Methods

- `predict_probs(X)`:

  Class probabilities whatever `return` is set to: a vector (probability
  of class 1) for binary models, a `data.frame` with one column per
  class for multi-class models.

- `is_multiclass()`:

  TRUE once the model is fitted on a target with more than two classes.

- `supports_multiclass()`,
  `supports_multiclass_gradient_transformers()`,
  `supports_one_vs_rest()`:

  What the algorithm can do with a multi-class target.

- `set_threshold(X, y)`:

  Chooses `threshold` according to `threshold_determination`.

## See also

[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md),
[`classifier_transform_yout`](https://genpack.github.io/rml/reference/classifier_transform_yout.md),
[`multiclass_performance`](https://genpack.github.io/rml/reference/multiclass_performance.md)

## Examples

``` r
X = iris[1:4]
m = CLS.RPART.DT(name = 'tree', verbose = 0)
m$fit(X, iris$Species)
head(m$predict(X))
#>   tree_probs_setosa tree_probs_versicolor tree_probs_virginica
#> 1                 1                     0                    0
#> 2                 1                     0                    0
#> 3                 1                     0                    0
#> 4                 1                     0                    0
#> 5                 1                     0                    0
#> 6                 1                     0                    0
m$performance(X, iris$Species, metrics = c('accuracy', 'log_loss'))
#> $accuracy
#> [1] 0.96
#> 
#> $log_loss
#> [1] 0.1431763
#> 
```
