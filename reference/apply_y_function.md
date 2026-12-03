# Apply a target or output transformer function

Used for config `yin_transformer_function` / `yout_transformer_function`
and their `_arguments`.

## Usage

``` r
apply_y_function(fun, y, arguments = NULL)
```

## Arguments

- fun:

  Function or function name.

- y:

  Data the function is applied to.

- arguments:

  `NULL`, a `list` of extra arguments, or a single extra argument.

## Value

The result of the function.
