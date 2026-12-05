# [`spTools`](https://github.com/cwendorf/spTools/)

## Additional Functions for the `statpsych` Package

### Overview

`spTools` is a small collection of functions that add to the array of tools in Doug Bonett's `statpsych` package. Some functions provide calculations not present in `statpsych`, whereas other functions offer vector input versions of `statpsych` functions. Still other functions further standardize `statpsych` output.

### Installation

This package is not currently available on CRAN. It can be installed directly from GitHub:

``` r
if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
remotes::install_github("cwendorf/spTools")
library(spTools)
```

If you prefer not to install the package, you can load the current functions directly:

```r
source("https://raw.githubusercontent.com/cwendorf/spTools/main/source-spTools.R")
```

### Citation

Wendorf, C.A. (2026). *spTools: Additional functions for the statpsych package* [R Package]. [https://github.com/cwendorf/spTools](https://github.com/cwendorf/spTools)
