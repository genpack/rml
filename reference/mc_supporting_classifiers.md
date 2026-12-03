# Classifiers by multi-class capability

`mc_supporting_classifiers`: classifier classes trained once on all
classes of a multi-class target. Other classifiers are trained
one-vs-rest. `mc_gb_supporting_classifiers`: classifier classes that
support gradient transformers on a multi-class target (boosting in
softmax space). Subclasses of these classes inherit the capability.

## Usage

``` r
mc_supporting_classifiers

mc_gb_supporting_classifiers
```

## Format

An object of class `character` of length 9.

An object of class `character` of length 4.

## See also

[`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md)
