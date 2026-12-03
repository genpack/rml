# Optimal binner (smbinning)

Bins each numeric column with `smbinning::smbinning` (conditional
inference trees).

Inherits from
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `percentageOfRecords`:

  Minimum share of rows per bin (0 to 0.5). Default 0.05.

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = BIN.SMBINNING.OB()
m$fit(X, y)
head(m$predict(X))
} # }
```
