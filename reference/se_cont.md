# Compute the standard error of a contrast

This computes the estimated standard error of a contrast, given the mean
square error (MSE), the contrast vector, and the relevant n.

## Usage

``` r
se_cont(MSE, contrast_vector, n)
```

## Arguments

- MSE:

  mean square error: a single numeric value

- contrast_vector:

  a vector defining the contrast

- n:

  n observations: a single numeric value

## Value

SE: a single numeric value

## Details

See the definition of sigma from equation 3 of Bird (2002), p. 203

## Examples

``` r
x <- 2.2
y <- c(1, -1)
z <- 50
se_cont(x, y, z)
#> [1] 0.2966479
```
