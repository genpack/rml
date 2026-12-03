# Gradient boosted trees on Spark (sparklyr)

Trains `sparklyr::ml_gbt_classifier` on a Spark connection. Other
arguments of that function can be passed.

Inherits from
[`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md).

## Configuration

Arguments specific to this class (see
[`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
for arguments shared by all models):

- `spark_home`:

  Spark installation. Default `Sys.getenv('SPARK_HOME')`.

- `spark_config`:

  Spark configuration. Default `sparklyr::spark_config()`.

- `connection`:

  An existing Spark connection; a local one is created if missing.

## Examples

``` r
if (FALSE) { # \dontrun{
X = data.frame(a = rnorm(300), b = rnorm(300))
y = as.numeric(X$a - X$b + rnorm(300) > 0)
m = CLS.SPARKLYR.GBT(max_iter = 20)
m$fit(X, y)
head(m$predict(X))
} # }
```
