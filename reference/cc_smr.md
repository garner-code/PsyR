# Convert the critical constant for the SMR test into a critical constant for the computation of confidence intervals.

This takes the square root of the SMR parameter output by smr_crit, as
per Bird & Hadzi-Pavlovic (2005), page 360.

## Usage

``` r
cc_smr(p, q, v_e, alpha, n_sim = 1e+05, seed = NULL)
```

## Arguments

- p:

  Integer. The matrix dimension (number of variables).

- q:

  Integer. The degrees of freedom for the Wishart distribution.

- v_e:

  Integer. The error degrees of freedom for the test statistic.

- alpha:

  Numeric. The significance level (e.g., 0.05 for a 95% confidence
  level).

- n_sim:

  Integer. The number of simulations to run for estimating the moments.
  Default is 100000.

- seed:

  Integer or NULL. The random seed for reproducibility. Default is NULL.

## Value

Numeric. The critical value for the confidence interval computation.

## Examples

``` r
critical_constant <- cc_smr(2, 2, 96, .05)
print(critical_constant)
#> [1] 2.994811
```
