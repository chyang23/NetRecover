
# NetRecover

<!-- badges: start -->
<!-- badges: end -->

NetRecover is an R package for estimating and evaluating Gaussian graphical models 
using the Graphical LASSO algorithm. It provides functions for simulating Gaussian 
data, estimating sparse precision matrices, and evaluating network recovery 
performance. Users can also provide their own data to investigate different scenarios.

## Installation

You can install the development version of NetRecover from [GitHub](https://github.com/chyang23/NetRecover) with:

``` r
# install.packages("remotes")
remotes::install_github("chyang23/NetRecover")
```

## Example

This is a basic example which shows you how to solve a common problem:

``` r
library(NetRecover)

set.seed(123)

# Generate a scale-free network and Gaussian observations
sim <- simdata(n = 50, p = 30)

# Estimate the precision matrix using Graphical LASSO
fit <- glasso_cd(
  X = sim$X,
  lambda = 0.3
)

# Check convergence
fit$converged
fit$niter

# Evaluate the estimated network
evaluation <- eval_graph(
  Omega_hat = fit$Omega_hat,
  Omega_true = sim$Omega_true
)

print(evaluation)

# Compare the true and estimated networks
plot_network(
  data = list(sim$A_true, fit$A_hat),
  title = c("Ground Truth", "Estimated Network")
)
```

## Vignette
For a detailed tutorial covering data simulation,
network estimation, performance evaluation, and 
visualization, see the Getting Started with NetRecover vignette.

Install the package with vignette support:
``` r
# install.packages("remotes")
remotes::install_github(
  "chyang23/NetRecover",
  build_vignettes = TRUE
)

```
Then open the vignette:
```r
vignette("getting-started", package = "NetRecover")
```

## Notes
NetRecover assumes that observations are generated 
from a multivariate Gaussian distribution. 
The regularization parameter lambda controls the 
sparsity of the estimated network.

For simulated datasets, the true precision matrix is 
available, allowing quantitative evaluation of network 
recovery. For observed datasets where the ground truth is 
unknown, NetRecover can estimate and visualize the network, 
but recovery metrics requiring the true graph cannot be
directly calculated.
