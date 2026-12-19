# Critical constant for post-hoc simultaneous between x within CIs

Computes the critical constant for use in calculating post-hoc
simultaneous confidence intervals for between x within contrast effects.
For further details see equation 9 (p. 217) from Bird (2002),
[doi:10.1177/0013164402062002001](https://doi.org/10.1177/0013164402062002001)
.

## Usage

``` r
cc_ph_bw(v_w, v_b, v_e, alpha = 0.05)
```

## Arguments

- v_w:

  a single numeric value - df within

- v_b:

  a single numeric value - df between

- v_e:

  a single numeric value - df error

- alpha:

  desired type 1 error rate e.g. p=.05

## Value

a single numeric value that is the critical constant for use in the
construction of post-hoc simultaneous confidence intervals for between x
within subject effects

## Examples

``` r
N = 16 # total number of subjects
W = 3 # number of levels within
J = 4 # number of groups
v_w = W - 1
v_b = J - 1
v_e = N - J
alpha = 0.05
cc_ph_bw(v_w, v_b, v_e, alpha)
#> [1] 4.191986
```
