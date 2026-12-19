# Cumulative density function for Roy's (1953) Greatest Characteristic Root distribution

Compute the cumulative density function for the largest root of a
covariance matrix, given s, m, n, and theta.

## Usage

``` r
gcr_cdf(s, m, n, theta)
```

## Arguments

- s:

  min(v_b, v_w) where v_b = df between, and v_w = df within (Bird,
  2002, p. 217)

- m:

  (\|v_b - v_w\|-1)/2

- n:

  (v_e - v_w - 1)/2 where v_e = N-J, where N is the total sample size
  and J is the number of groups

- theta:

  the critical GCR value, for which the probability of is desired

## Value

a single numeric value that is p(theta)

## Details

See Chiani et al (2016) for in relation to GCR:
[doi:10.1016/j.jmva.2015.10.007](https://doi.org/10.1016/j.jmva.2015.10.007)

and See Bird (2002) for definitions of s, m, & n
[doi:10.1177/0013164402062002001](https://doi.org/10.1177/0013164402062002001)

## Examples

``` r
# a 2 x 2 factorial design where factor A is between and B is within, w
# 100 participants
s <- 1
m <- -0.5
n <- 96
theta <- 0.4
gcr_cdf(s,m,n,theta)
#> [1] 1
```
