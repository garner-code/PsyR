# Critical constant for post-hoc simultaneous between CIs

Computes the critical constant for use in calculating post-hoc
simultaneous confidence intervals for between groups contrast effects.
For further details see equation 7 (p. 217) from Bird (2002),
[doi:10.1177/0013164402062002001](https://doi.org/10.1177/0013164402062002001)
.

## Usage

``` r
cc_ph_b(v_b, v_e, alpha = 0.05)
```

## Arguments

- v_b:

  a single numeric value - df between

- v_e:

  a single numeric value - df residual

- alpha:

  a single numeric value - acceptable type 1 error rate for the family
  of contrasts

## Value

- a single numeric value that is the critical constant for use in the
  construction of post-hoc simultaneous confidence intervals for between
  subject effects

## Examples

``` r
N = 16 # total number of subjects
J = 4 # number of groups
v_b = J-1
v_e = N - J
alpha = 0.05
cc_ph_b(v_b, v_e, alpha)
#> [1] 3.235875
```
