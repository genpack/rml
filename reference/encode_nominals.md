# Recode categorical values

Replaces the values of categorical columns using lookup lists.

## Usage

``` r
encode_nominals(X, encodings = list(), remove_space = T)
```

## Arguments

- X:

  `data.frame`.

- encodings:

  Named `list`: for each column name, a named list or vector mapping old
  values to new values.

- remove_space:

  `logical` remove white space from the new values.

## Value

`data.frame`.
