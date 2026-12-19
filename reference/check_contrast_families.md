# Infer or check families for emmeans contrast tables

Infers whether each supplied
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html)
table belongs to a between-subject (`"b"`), within-subject (`"w"`), or
between-by-within (`"bw"`) family. When `family_list` is supplied, the
inferred result is used to check the declaration. The check uses factor
roles stored in an `afex_aov` model and the linear functions retained by
the original `emmGrid` object. When `emmeans` has marginalized or
conditioned away a model factor, the checker recovers coefficients on
the complete model-factor grid before classifying the table.

## Usage

``` r
check_contrast_families(
  model,
  contrast_tables,
  family_list = NULL,
  between_factors = NA,
  within_factors = NA,
  mode = c("error", "warn", "none"),
  tol = sqrt(.Machine$double.eps)
)
```

## Arguments

- model:

  An ANOVA model inheriting from `afex_aov`.

- contrast_tables:

  An `emmGrid`, `summary_emm`, or list of such contrast tables produced
  by
  [`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html).
  Complete checking requires the original `emmGrid`; a `summary_emm` has
  lost its coefficient grid.

- family_list:

  Optional list or character vector containing one family code per
  contrast table. Valid codes are `"b"`, `"w"`, and `"bw"`. A single
  code is recycled over multiple tables. When `NULL` (the default), the
  family is inferred from the model and the retained contrast
  coefficients. An explicit value is checked against the inferred
  family.

- between_factors:

  Optional between-subject factor names to cross-check against the model
  metadata and the factors detected in each table.

- within_factors:

  Optional within-subject factor names to cross-check against the model
  metadata and the factors detected in each table.

- mode:

  How mismatches or unverifiable tables are handled: `"error"`,
  `"warn"`, or `"none"`. With `"none"`, classifications are returned but
  no family conditions are signalled. Strict checking requires the
  original `emmGrid`; a `summary_emm` is necessarily unverifiable
  because its coefficient grid is no longer available.

- tol:

  Numeric tolerance used only when detecting whether coefficient
  patterns vary over a factor. It is not used to judge contrast
  validity.

## Value

An object of class `psyr_family_check`. It is a list containing an
overall validity flag, the resolved `families`, whether they were
`inferred`, model factor roles, normalized fallback factor arguments,
detailed table classifications, a table-level summary, and any issues.

## Details

This function checks the subject-domain classification of each table. It
deliberately does not assess whether contrast coefficients are zero-sum,
orthogonal, product/rank-one, planned independently of the data, or
members of a coherent multiplicity family.

For custom contrasts on a full cell-means grid, same-direction weights
are treated as marginal averaging only when their normalized joint
profile is common across the other subject-domain strata. A one-level
selector is treated as conditioning. A partial-support averaging pattern
with more than one but fewer than all levels is reported as unverifiable
when its role could change the family classification.

## Examples

``` r
data(fatigue)
fatigue$Group <- factor(fatigue$Group)
model <- afex::aov_ez("id", "Errors", fatigue, between = "Group")
#> Contrasts set to contr.sum for the following variables: Group
marginal_means <- emmeans::emmeans(model, "Group")
contrasts <- emmeans::contrast(
    marginal_means,
    list("Alert versus others" = c(-1, 1 / 3, 1 / 3, 1 / 3))
)
check_contrast_families(
    model,
    contrasts
)
#> $valid
#> [1] TRUE
#> 
#> $roles
#> $roles$between
#> [1] "Group"
#> 
#> $roles$within
#> character(0)
#> 
#> $roles$levels
#> $roles$levels$Group
#> [1] "1" "2" "3" "4"
#> 
#> 
#> $roles$source
#> [1] "afex_between_attribute" "afex_within_attribute" 
#> 
#> $roles$verifiable
#> [1] TRUE
#> 
#> $roles$issues
#> character(0)
#> 
#> 
#> $factor_arguments
#> $factor_arguments$between
#> character(0)
#> 
#> $factor_arguments$within
#> character(0)
#> 
#> 
#> $families
#> [1] "b"
#> 
#> $inferred
#> [1] TRUE
#> 
#> $tables
#> $tables[[1]]
#> $tables[[1]]$detected_family
#> [1] "b"
#> 
#> $tables[[1]]$scope
#> [1] "joint"
#> 
#> $tables[[1]]$between_factors
#> [1] "Group"
#> 
#> $tables[[1]]$within_factors
#> character(0)
#> 
#> $tables[[1]]$contrasts
#>   index               label detected_family scope between_factors
#> 1     1 Alert versus others               b joint           Group
#>   within_factors
#> 1               
#> 
#> $tables[[1]]$extraction
#> $tables[[1]]$extraction$grid
#>   Group
#> 1     1
#> 2     2
#> 3     3
#> 4     4
#> 
#> $tables[[1]]$extraction$coefficients
#>             c.1
#> [1,] -1.0000000
#> [2,]  0.3333333
#> [3,]  0.3333333
#> [4,]  0.3333333
#> 
#> $tables[[1]]$extraction$contrasts
#>   index               label
#> 1     1 Alert versus others
#> 
#> $tables[[1]]$extraction$by_factors
#> character(0)
#> 
#> $tables[[1]]$extraction$averaged_factors
#> character(0)
#> 
#> $tables[[1]]$extraction$level_order
#> $tables[[1]]$extraction$level_order$Group
#> [1] "1" "2" "3" "4"
#> 
#> 
#> $tables[[1]]$extraction$provenance
#> [1] "complete"
#> 
#> $tables[[1]]$extraction$issues
#> character(0)
#> 
#> 
#> $tables[[1]]$participation
#> $tables[[1]]$participation[[1]]
#> $tables[[1]]$participation[[1]]$factors
#>   factor    role  status participates .strong .profile_mismatch
#> 1  Group between varying         TRUE    TRUE             FALSE
#> 
#> $tables[[1]]$participation[[1]]$missing_context
#> character(0)
#> 
#> $tables[[1]]$participation[[1]]$ambiguous_context
#> character(0)
#> 
#> $tables[[1]]$participation[[1]]$incomplete_levels
#> list()
#> 
#> $tables[[1]]$participation[[1]]$unknown_grid_factors
#> character(0)
#> 
#> $tables[[1]]$participation[[1]]$joint_grid_incomplete
#> [1] FALSE
#> 
#> $tables[[1]]$participation[[1]]$metadata_complete
#> [1] TRUE
#> 
#> $tables[[1]]$participation[[1]]$domains
#> data frame with 0 columns and 0 rows
#> 
#> 
#> 
#> $tables[[1]]$issues
#> character(0)
#> 
#> 
#> 
#> $summary
#>                  table declared_family detected_family resolved_family scope
#> 1 contrast_tables[[1]]            <NA>               b               b joint
#>   status
#> 1   pass
#> 
#> $issues
#> character(0)
#> 
#> attr(,"class")
#> [1] "psyr_family_check" "list"             
```
