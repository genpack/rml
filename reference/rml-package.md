# rml: machine learning pipelines built from models and transformers

rml wraps algorithms from R and Python packages (stats, xgboost, keras,
scikit-learn, category_encoders and others) in reference classes with
one interface: `model$fit(X, y)` and `model$predict(X)`. Models can be
chained: a model's `transformers` produce its input features, and its
`gradient_transformers` are its base models, which it boosts by learning
to correct their output.

## Details

Start with
[`vignette('rml-getting-started', package = 'rml')`](https://genpack.github.io/rml/articles/rml-getting-started.md)
and see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for the settings shared by all models. Python-based classes need a
Python setup; see
[`python_setup`](https://genpack.github.io/rml/reference/python_setup.md)
and
[`vignette('rml-troubleshooting')`](https://genpack.github.io/rml/articles/rml-troubleshooting.md).

## Author

Nicholas Berta
