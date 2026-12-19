# Compute the range over which the average effect would likely vary

Compute the quantity to be added/subtracted from the main effect to get
the confidence intervals for the contrast

## Usage

``` r
compute_contrast_ci(cc, se_contrast)
```

## Arguments

- cc:

  The critical constant, given the effect (Bird (2002), eq 3, term CC)

- se_contrast:

  The standard error of the contrast (Bird (2002), eq 3, sigma)

## Value

the range of confidence, to be added to/subtracted from the effect

## Details

Bird (2002) Confidence intervals for effect sizes in analysis of
variance. Educational and Psychological Measurement, 62(2).
[doi:10.1177/0013164402062002001](https://doi.org/10.1177/0013164402062002001)

## Examples

``` r
x <- 2.5
y <- 1.2
compute_contrast_ci(x, y)
#> [1] 3
```
