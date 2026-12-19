# compute critical constant for individual CI

Compute the critical constant for an individual planned between subjects
contrasts. This can be applied to either single factor or between
subjects designs, with v_e degrees of freedom for error.

## Usage

``` r
cc_ind_t(v_e, alpha = 0.05)
```

## Arguments

- v_e:

  single value - residual degrees of freedom from the ANOVA model

- alpha:

  single value - alpha rate (acceptable rate of type 1 error). Default =
  0.05.

## Value

a single value - the critical constant (as referenced in eq 3 of Bird
(2002))

## Details

This will control the noncoverage error rate at the defined alpha, for
each contrast in the set.

WARNING: if you are using this method for more than one contrast then
your family-wise error rate will be greater than alpha

See Bird (2002)
[doi:10.1177/0013164402062002001](https://doi.org/10.1177/0013164402062002001)
p. 205.

## Examples

``` r
N = 16 # total sample size
J = 4 # number of groups
v_e = N - J
alpha = 0.05
cc_ind_t(v_e, alpha)
#> [1] 2.178813
```
