# Print a PsyR contrast table

Numeric values print to three decimal places, with integer degrees of
freedom and blank unavailable values. Notes identify a polynomial method
recorded by emmeans and any contrasts outside the pairwise scope of an
Algina-Keselman scaled table. The unadjusted p-value is hidden.
Interaction component labels are combined into a single printed
`contrast` column when their metadata is available. Stored column names
`df1`, `df2`, `p_adj`, and `method` print unchanged.

## Usage

``` r
# S3 method for class 'psyr_contrast_table'
print(x, ..., verbose = isTRUE(attr(x, "verbose", exact = TRUE)))
```

## Arguments

- x:

  A contrast table returned by
  [`psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md).

- ...:

  Additional arguments passed to
  [`print.data.frame()`](https://rdrr.io/r/base/print.dataframe.html).

- verbose:

  Whether to print detailed notes. Defaults to the
  [`psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md)
  verbosity preference. Retained notes remain in the `mesg` attribute.

## Value

`x`, invisibly.
