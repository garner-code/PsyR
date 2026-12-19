# Simulate largest roots of Wishart matrices

The `wishartlr_sample` function simulates the largest roots of Wishart
matrices given the matrix dimensions and number of simulations and
calculates the first three moments of the resulting distribution.

## Usage

``` r
wishartlr_sample(p, q, n_sim = 1e+05, return_samples = FALSE, seed = NULL)
```

## Arguments

- p:

  Integer. The first matrix dimension.

- q:

  Integer. The second matrix dimension.

- n_sim:

  Integer. The number of simulations to run. Default is 100000.

- return_samples:

  Logical. Whether to include the simulated largest roots in the
  returned list. Default is `FALSE`.

- seed:

  Integer or NULL. The random seed for reproducibility. Default is NULL.
  When a seed is supplied, the caller's random number generator state is
  restored when the function exits.

## Value

A list containing the following elements:

- mu1:

  The mean of the largest roots.

- mu2:

  The second moment (variance) of the largest roots.

- mu3:

  The third moment (skewness) of the largest roots.

- largest_roots:

  A numeric vector of the largest roots simulated. Only returned if
  `return_samples` is TRUE.

## Details

The function generates Wishart matrices with an identity scale matrix
and computes the largest eigenvalue (root) of each matrix. The Wishart
distribution is commonly used in multivariate statistics, particularly
in covariance matrix estimation.

## Examples

``` r
# Simulate largest roots of Wishart matrices
wishart_moments <- wishartlr_sample(p = 5, q = 10, n_sim = 1000, seed =
123)
```
