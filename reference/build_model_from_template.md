# builds a model object from a template which is given in a list of templates.

builds a model object from a template which is given in a list of
templates.

## Usage

``` r
build_model_from_template(
  template_name,
  model_name = NULL,
  features = NULL,
  templates = default_templates,
  metric = "gini",
  max_depth = 4
)
```

## Arguments

- template_name:

  `character`: Specify template name. Must be among the names of the
  list given via argument `templates`

- model_name:

  `character`: Specify the name of the model being generated. Every
  model object can have a name. If name is not specified, a random name
  will be generated.

- features:

  `character or data.frame`: Specify feature names from which model will
  be trained. The models's config parameter `features.include` will be
  set accordingly to extract specified features from the training
  dataset. features can also be a data frame of features (output of
  function evaluate_features)

- templates:

  `list`: A named list of templates. Argument `template_name` must be
  among the names of this list.

- metric:

  `character`: metric used to rank features when `features` is a table
  from
  [`evaluate_features`](https://genpack.github.io/rml/reference/evaluate_features.md).

- max_depth:

  `integer`: Maximum depth of nested transformers. Prevents endless
  recursion when templates refer to each other.

## Value

A object inheriting from class `MODEL`
