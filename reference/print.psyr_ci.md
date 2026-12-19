# Print PsyR confidence-interval results

Prints confidence intervals first in dependent-variable units and then
in sample standard-deviation units. By default, the scaled tables divide
the estimate, standard error, and confidence limits by the pooled sample
SD used by the original Psy program. When Algina-Keselman intervals were
requested, the standardized limits instead come from noncentral-t
inversion and the scaling divisor is contrast-specific. The `df1`,
`df2`, `F_value`, `F_crit`, `sig`, `p_value`, `p_adj`, and `method`
columns are unchanged. When a legacy ANOVA table was requested, it is
printed once before both confidence-interval sections. Each section
combines all contrast tables with a `family` column. Numeric values
print to three decimal places, with integer degrees of freedom and blank
unavailable values. Only the PsyR adjusted p-value is displayed, as
`p_adj`; degrees of freedom are `df1` and `df2`, and the procedure is
`method`. Stored values retain full precision and use the same column
names. A polynomial method description from emmeans prints once per
table beneath the raw section. Combined tables and interactions may
retain a description from one input or component. The scaled section
identifies estimable contrasts outside the pairwise scope of
Algina-Keselman standardization. Both notes appear at either verbosity
level. Interaction labels are combined, and family codes print as
`between`, `within`, or `mixed`.

## Usage

``` r
# S3 method for class 'psyr_ci'
print(x, ..., verbose = isTRUE(attr(x, "verbose", exact = TRUE)))
```

## Arguments

- x:

  A result returned by
  [`psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md).

- ...:

  Additional arguments passed to
  [`print.data.frame()`](https://rdrr.io/r/base/print.dataframe.html)
  for the combined contrast tables.

- verbose:

  Whether to print detailed explanatory notes. Defaults to the
  preference supplied to
  [`psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md)
  (`FALSE` if absent). Full retained notes remain available in table
  `mesg` attributes.

## Value

`x`, invisibly.
