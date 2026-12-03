# Build one model from a template

Creates the model of `template$class` and sets its config from the
template, drawing random values where the template gives a set or a
random function. Transformers are not added; see
[`build_model_from_template`](https://genpack.github.io/rml/reference/build_model_from_template.md).

## Usage

``` r
build_model_instance_from_template(model_name = NULL, template)
```

## Arguments

- model_name:

  Name of the model.

- template:

  `list` template.

## Value

Model object, or `NULL` if the class cannot be created.
