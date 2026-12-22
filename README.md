cem
===

Authors:  Stefano Iacus, Gary King, Giuseppe Porro

This R package is designed to improve the estimation of causal effects via an extremely powerful method of matching that is widely applicable and exceptionally easy to understand and use (if you understand how to draw a histogram, you will understand this method). The program implements the Coarsened Exact Matching (CEM) algorithm described in:

Stefano M. Iacus, Gary King, and Giuseppe Porro, "<a href="https://gking.harvard.edu/files/abs/cem-plus-abs.shtml">*Causal Inference Without Balance Checking: Coarsened Exact Matching*</a>"


and "<a href="https://gking.harvard.edu/files/abs/cem-math-abs.shtml"> *Multivariate Matching Methods That are Monotonic Imbalance Bounding* </a>".

Documentation
-------------

The package vignette, *CEM: Software for Coarsened Exact Matching*, is a complete user's guide with worked examples:

* source on GitHub: [vignettes/cem.Rmd](vignettes/cem.Rmd) (code without output);
* with the output of all the examples: run `vignette("cem")` in R after installing the package, or see the vignette listed on the [CRAN page of the package](https://CRAN.R-project.org/package=cem).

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
