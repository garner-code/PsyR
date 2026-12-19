# Print a Psy legacy ANOVA contrast table

Displays `F_crit` and `p_adj` from the selected PsyR procedure alongside
the legacy statistics. Inference cells for error rows are blank. Between
and Within sections use shared column widths.

## Usage

``` r
# S3 method for class 'psyr_legacy_anova'
print(x, ...)
```

## Arguments

- x:

  A legacy ANOVA table attached to a result from
  [`psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md).

- ...:

  Unused.

## Value

`x`, invisibly.
