# Calculate CIs for a contrast table (emmeans object) given a critical constant

Calculate CIs for a contrast table (emmeans object) given a critical
constant

## Usage

``` r
get_cis(contrast_table, cc)
```

## Arguments

- contrast_table:

  An original `emmGrid` contrast table from emmeans.

- cc:

  Critical constant used to calculate confidence limits.

## Value

contrast_table - a summary table of the contrasts with the CI info added

## Details

Each estimable contrast receives limits equal to its estimate plus or
minus `cc` times its standard error. When emmeans records a polynomial
method for the table, printing adds a note about the level spacing or
scores.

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
cc <- cc_ind_t(v_e=12, alpha=0.05) # for example
get_cis(btwn_con, cc)
#>   contrast estimate    SE df t.ratio    cc   lower  upper
#> 1   12vs34    2.958 2.116 12   1.398 2.179  -1.651  7.568
#> 2     1vs2  -14.083 2.992 12  -4.707 2.179 -20.603 -7.564
#> 3     3vs4   -2.500 2.992 12  -0.836 2.179  -9.019  4.019
```
