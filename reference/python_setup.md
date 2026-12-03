# Setting up Python for rml

Classes with `SKLEARN`, `CATEGORY_ENCODERS`, `PYLMNN` or `KERAS` in
their name run Python code through the reticulate package. They need a
Python that has the module installed and that reticulate can load.

The most common error is
`ModuleNotFoundError: No module named 'sklearn'` although sklearn is
installed. It means reticulate uses a different Python from the one the
module was installed into. Check with `reticulate::py_config()`.

Fixes, simplest first:

1.  Let reticulate install the modules into the Python it manages.
    Restart R and, before creating any Python-based model, run
    `reticulate::py_require(c("scikit-learn", "category_encoders", "joblib"))`.
    Put the line in `~/.Rprofile` to run it in every session.

2.  Use your own Python: set `RETICULATE_PYTHON=/path/to/python` in
    `~/.Renviron` and restart R, or call
    `reticulate::use_python("/path/to/python", required = TRUE)` before
    the first Python-based model.

3.  Pass `python_address = "/path/to/python"` to the first Python-based
    model of the session.

Reticulate binds to one Python per R session, the first time Python is
used, so restart R after changing the choice. The Python must have the
same architecture as R: an x86-64 build of R (`R.version$arch` is
`"x86_64"`) cannot load an ARM64 Python, and an ARM64 R cannot load an
x86-64 Python.

[`vignette("rml-troubleshooting")`](https://genpack.github.io/rml/articles/rml-troubleshooting.md)
covers these steps in detail, with other common problems.

## Examples

``` r
if (FALSE) { # \dontrun{
reticulate::py_require(c("scikit-learn", "category_encoders", "joblib"))
reticulate::py_module_available("sklearn")   # TRUE
reticulate::py_config()                      # which Python is used
lr = CLS.SKLEARN.LR(name = 'lr')
} # }
```
