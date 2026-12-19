# Get the contrast coefficient vectors from a list of contrast tables output by emmeans `contrast` function

Get the contrast coefficient vectors from a list of contrast tables
output by emmeans `contrast` function

## Usage

``` r
get_contrast_coefficients(contrast_tables)
```

## Arguments

- contrast_tables:

  An `emmGrid` contrast table, or a list of `emmGrid` contrast tables
  produced by
  [`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html).

## Value

a list of the same size as contrast tables. Each element of the list is
a c x k matrix of contrast coefficient vectors

## Examples

``` r
data(spacing)
# fit model
mod <- afex::aov_ez("subj","yield", spacing, within = "spacing", between = "group")
#> Converting to factor: group
#> Contrasts set to contr.sum for the following variables: group
sum_emm_btwn <- emmeans::emmeans(mod, "group") # get marginal means
con <- list( # define some contrasts
            "12vs34" = c(0.5, 0.5, -0.5, -0.5),
             "1vs2" = c(1, -1, 0, 0),
             "3vs4" = c(0, 0, 1, -1)
             )
btwn_con <- emmeans::contrast(sum_emm_btwn, con) # get contrast table
get_contrast_coefficients(btwn_con)
#> [[1]]
#>       c.1 c.2 c.3
#> [1,]  0.5   1   0
#> [2,]  0.5  -1   0
#> [3,] -0.5   0   1
#> [4,] -0.5   0  -1
#> 
```
