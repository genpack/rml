# Division without infinite values

Divides `x` by `y`, replacing zero denominators by `gain` times the
smallest non-zero absolute denominator (with the sign kept).

## Usage

``` r
smart_divide(x, y, gain = 0.1, tolerance = .Machine$double.eps)
```

## Arguments

- x:

  `numeric` numerator.

- y:

  `numeric` denominator.

- gain:

  Multiplier of the smallest non-zero denominator.

- tolerance:

  Values within this distance of 0 count as zero.

## Value

`numeric` vector.
