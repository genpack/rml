# Interactive class counts by feature threshold

Interactive plotly bar or pie chart of the count of each binary class
for rows whose feature value is below a threshold chosen with a slider
(requires plotly, crosstalk, reshape2).

## Usage

``` r
binary_class_bar(
  X,
  y,
  ncuts = 1000,
  C0_tag = "C0",
  C1_tag = "C1",
  round_digits = 2,
  horizontal = T
)

binary_class_pie(
  X,
  y,
  ncuts = 1000,
  C0_tag = "C0",
  C1_tag = "C1",
  round_digits = 2,
  horizontal = T
)
```

## Arguments

- X:

  `data.frame` of features.

- y:

  Binary target.

- ncuts:

  Number of thresholds.

- C0_tag, C1_tag:

  Class labels.

- round_digits:

  Rounding of thresholds.

- horizontal:

  `logical` horizontal bars.

## Value

A crosstalk widget.
