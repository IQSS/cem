cem
===

Authors:  Stefano M. Iacus, Gary King, Giuseppe Porro, Richard Nielsen

This R package is designed to improve the estimation of causal effects via an extremely powerful method of matching that is widely applicable and exceptionally easy to understand and use (if you understand how to draw a histogram, you will understand this method). The program implements the Coarsened Exact Matching (CEM) algorithm described in:

Stefano M. Iacus, Gary King, and Giuseppe Porro, "<a href="https://gking.harvard.edu/files/abs/cem-plus-abs.shtml">*Causal Inference Without Balance Checking: Coarsened Exact Matching*</a>"


and "<a href="https://gking.harvard.edu/files/abs/cem-math-abs.shtml"> *Multivariate Matching Methods That are Monotonic Imbalance Bounding* </a>".

Documentation
-------------

The package vignette, *CEM: Software for Coarsened Exact Matching*, is a complete user's guide with worked examples:

* read it here on GitHub, with the output and the figures of all the examples: [docs/cem.md](docs/cem.md);
* in R, after installing the package: `vignette("cem")`.

The source of the vignette is [vignettes/cem.Rmd](vignettes/cem.Rmd); [docs/cem.md](docs/cem.md) is generated from it with `Rscript docs/render.R`.

Installation
------------

```r
# released version from CRAN
install.packages("cem")

# development version from GitHub
# install.packages("remotes")
remotes::install_github("IQSS/cem", build_vignettes = TRUE)
```

For more information, see package website at:

https://gking.harvard.edu/cem
