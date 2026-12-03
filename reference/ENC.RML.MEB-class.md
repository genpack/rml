# Model encoder with fallback to the global model

Like
[`ENC.RML.ME-class`](https://genpack.github.io/rml/reference/ENC.RML.ME-class.md),
but holds out 30% of the training rows and drops a category's model when
the global model scores better (gini) on that category.

Inherits from
[`ENC.RML.ME-class`](https://genpack.github.io/rml/reference/ENC.RML.ME-class.md).
