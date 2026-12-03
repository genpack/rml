# Drop or rename columns

`column_drop` removes the named columns if present. `column_rename`
renames columns given as `new = 'old'` pairs.

## Usage

``` r
column_rename(tbl, ...)

column_drop(tbl, ...)
```

## Arguments

- tbl:

  `data.frame`.

- ...:

  Column names (`column_drop`) or named character values `new = 'old'`
  (`column_rename`).

## Value

`data.frame`.
