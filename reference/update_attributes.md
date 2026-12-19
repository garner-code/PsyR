# Update attributes of contrast table with Psy CI info

This function adds to the attributes of the contrast table, to let you
know the methods that have been applied by PsyR to compute confidence
intervals and, when requested by
[`psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md),
procedure-specific adjusted p-values. The added attributes tell you the
key parameters that were used. Specifically, the family of contrasts (if
relevant), factors that were interpreted as between or within factors
(where relevant), degrees of freedom (between and within post-hoc
dimensions, where relevant), the alpha value applied, and the critical
constant value. The displayed `F_value` and `p_value` always use an
ordinary F distribution with one numerator degree of freedom; individual
and Bonferroni procedures do not use between or within post-hoc
dimensions. Roy GCR and SMR tables also receive a
`psyr_probability_parameters` attribute using the parameter names from
Psy's probability calculator.

## Usage

``` r
update_attributes(
  contrast_table,
  method,
  family = NA,
  between_factors = NA,
  within_factors = NA,
  v_e,
  v_w = NA,
  v_b = NA,
  alpha = 0.05,
  smr_params = NULL,
  p_value_method = NULL
)
```

## Arguments

- contrast_table:

  a table of contrast values of class emmGrid

- method:

  a single string - method for confidence interval computation - "ind",
  "bf", or "ph" - see "?psyci" for further details

- family:

  a single string - family of contrasts - "b", "w" or "bw" - see
  "?psyci" for further details

- between_factors:

  a list of between subject factor names, default = NA

- within_factors:

  a list of within subject factor names, default = NA

- v_e:

  single value. df error

- v_w:

  Single value giving the within dimension used by a post-hoc procedure.
  The default is `NA`.

- v_b:

  Single value giving the between dimension used by a post-hoc
  procedure. The default is `NA`.

- alpha:

  single value. applied alpha rate. default = .05

- smr_params:

  a list of parameters used for the Studentized Maximum Root method, if
  this methods was used. Must have named elements p and q. default =
  NULL

- p_value_method:

  Optional method code used to compute `p_adj`. When supplied, messages
  distinguish the ordinary `F_value` and `p_value` from the
  procedure-specific adjusted probability and confidence interval.
  Default is `NULL` for direct calls that have not computed PsyR
  p-values.

## Value

an emmeans contrast table with attributes updated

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
contrast_table <- summary(btwn_con)
v_e = contrast_table$df[1]
v_b = compute_df(mod, fctrs=list("group"))
critical_constant = cc_ph_b(v_b=v_b, v_e=v_e, alpha=0.05)
update_attributes(contrast_table, method="ph", family="b",
  between_factors=list("group"), v_e=v_e,
  v_b=v_b, alpha=.05)
#>  contrast estimate   SE df t.ratio p.value
#>  12vs34       2.96 2.12 12   1.398  0.1873
#>  1vs2       -14.08 2.99 12  -4.707  0.0005
#>  3vs4        -2.50 2.99 12  -0.836  0.4197
#> 
#> Results are averaged over the levels of: spacing 
#> Family-wise correction assumes current contrasts are: between subject contrasts 
#> PsyR used an alpha rate of: 0.05 
#> PsyR assumed between subject factor(s) are: group 
#> PsyR used post-hoc between dimension of: 3 
```
