# Require multivariate emmeans tables for within and mixed families

Checks the model basis retained by original `emmGrid` contrast objects.
Within-subject (`"w"`) and between-by-within (`"bw"`) families require
the multivariate basis. Both declared and detected families are checked;
a conflicting declaration cannot bypass this requirement.

## Usage

``` r
check_emmeans_model(model, contrast_tables, family_list = NULL)
```

## Arguments

- model:

  An ANOVA model inheriting from `afex_aov`.

- contrast_tables:

  An original `emmGrid` contrast table or a non-empty list of original
  tables from
  [`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html).

- family_list:

  Optional list or character vector of family codes (`"b"`, `"w"`,
  `"bw"`). A single code is recycled over multiple tables. When `NULL`,
  families are inferred using
  [`check_contrast_families()`](https://psyr-project.github.io/PsyR/reference/check_contrast_families.md).

## Value

Invisibly, a data frame with `table`, `family`, `detected_basis`,
`multivariate_required`, and `valid` columns. Stops if a required basis
is univariate or unknown, or if an inferred family cannot be resolved.
Between-subject tables do not require a particular basis. This function
checks the basis requirement, not agreement between family declarations
and detected families; use
[`check_contrast_families()`](https://psyr-project.github.io/PsyR/reference/check_contrast_families.md)
for that check.

## Details

The current global `afex_options("emmeans_model")` setting cannot
establish which basis an existing table uses. Changing that option does
not update existing tables. Recreate the marginal means with
`emmeans::emmeans(model, ..., model = "multivariate")`, then recreate
contrasts with the original definitions, averaging weights,
conditioning, and other analysis settings. The ANOVA normally does not
need refitting. This check does not change options, refit models, or
repair tables.
[`psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md)
enforces the same requirement even with `family_check = "warn"` or
`family_check = "none"`.

## Examples

``` r
data(spacing)
model <- afex::aov_ez(
    "subj", "yield", spacing, within = "spacing", between = "group"
)
#> Converting to factor: group
#> Contrasts set to contr.sum for the following variables: group
marginal_means <- emmeans::emmeans(
    model, "spacing", model = "multivariate"
)
contrasts <- emmeans::contrast(
    marginal_means, list("Twenty - Forty" = c(1, -1, 0))
)
diagnostics <- check_emmeans_model(model, contrasts)
```
