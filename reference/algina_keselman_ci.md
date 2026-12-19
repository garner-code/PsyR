# Algina-Keselman confidence intervals for standardized effects

Computes the approximate confidence interval proposed by Algina and
Keselman (2003) for a standardized contrast of correlated means. The
method first inverts the noncentral t distribution for the observed t
statistic, then multiplies the noncentrality-parameter limits by the
contrast standard error divided by the sample standard deviation used to
standardize the effect.

## Usage

``` r
algina_keselman_ci(estimate, se_contrast, df, scale, alpha = 0.05, adjust = 1)
```

## Arguments

- estimate:

  A numeric vector of estimated contrasts in dependent-variable units.

- se_contrast:

  A numeric vector of positive contrast standard errors.

- df:

  A numeric vector of positive error degrees of freedom.

- scale:

  A numeric vector of positive sample standard deviations used to
  standardize the contrasts. For the pairwise method in Equation 9 of
  Algina and Keselman (2003), this is the square root of the mean of the
  two sample variances involved in the contrast.

- alpha:

  A single type-I error rate. Default is `0.05`.

- adjust:

  A single positive integer giving the number of comparisons in a
  Bonferroni family. Use `1` for an individual interval. Default is `1`.

## Value

A data frame containing the standardized effect estimate and standard
error, the observed t statistic, the estimated noncentrality parameter,
its lower and upper confidence limits, and the corresponding
standardized-effect confidence limits. A missing value in any row of the
four numeric inputs produces missing calculated values for that row.

## Details

The confidence limits are generally asymmetric. `adjust` implements the
Bonferroni construction used in the paper by using tail probability
`alpha / (2 * adjust)`. This method was developed for contrasts of
correlated (repeated-measures) means; it should not be used for
independent groups.

Algina, J., & Keselman, H. J. (2003). Approximate confidence intervals
for effect sizes. *Educational and Psychological Measurement, 63*(4),
537-553.
[doi:10.1177/0013164403256358](https://doi.org/10.1177/0013164403256358)

## Examples

``` r
algina_keselman_ci(
    estimate = 32.500 - 22.467,
    se_contrast = sqrt((58.121 + 49.016 - 2 * 35.517) / 30),
    df = 29,
    scale = sqrt(mean(c(58.121, 49.016))),
    adjust = 3
)
#>   effect_size standard_error statistic df     ncp ncp_lower ncp_upper     lower
#> 1    1.370806      0.1498843   9.14576 29 9.14576  5.412618  12.87088 0.8112668
#>      upper   scale
#> 1 1.929143 7.31905
```
