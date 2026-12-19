# Rescale contrast coefficients using Psy conventions

Rescales a named list of contrast coefficient vectors before it is
supplied to
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html).
The available modes implement the two coefficient transformations from
the original Psy program: mean-difference contrasts and interaction
contrasts.

## Usage

``` r
rescale_contrasts(
  contrasts,
  mode = c("mean_difference", "interaction"),
  interaction_order = 0L,
  zero_sum = c("error", "warn"),
  tol = sqrt(.Machine$double.eps)
)
```

## Arguments

- contrasts:

  A non-empty ordinary named list of equal-length numeric coefficient
  vectors. The coefficient order must match the order of the estimated
  marginal means to which the contrasts will be applied.

- mode:

  Scaling mode. `"mean_difference"` makes the positive coefficients sum
  to one. `"interaction"` scales coefficients for the order given by
  `interaction_order`.

- interaction_order:

  A whole number from 0 to 9. Order 0 is mean-difference scaling, order
  1 is appropriate for a two-factor product interaction, and order 2 is
  appropriate for a three-factor product interaction. This must be 0
  unless `mode = "interaction"`.

- zero_sum:

  How a non-zero-sum vector is handled in a rescaling mode. `"error"`
  stops before rescaling. `"warn"` reproduces Psy's permissive behaviour
  by warning and applying the legacy arithmetic when the positive
  coefficient sum is defined.

- tol:

  A finite relative tolerance greater than or equal to zero and less
  than one, used to determine whether a coefficient vector sums to zero.

## Value

A named list with the same structure, names, and ordering as
`contrasts`, containing the rescaled coefficient vectors.

## Details

For a coefficient vector `x`, let `P` be the sum of its positive
coefficients. Mean-difference mode returns `x / P`, while interaction
mode returns `2^interaction_order * x / P`. At least one positive
coefficient is therefore required, and all-zero or all-nonpositive
vectors are rejected. No coefficients are rounded.

The interaction order describes each supplied coefficient vector, not
the table that will eventually be created by `emmeans`. Two separately
supplied nonzero, zero-sum order-0 contrasts form a correctly scaled
order-1 interaction when crossed using `interaction = list(...)`. More
generally, crossing nonzero, zero-sum component orders `b` and `w`
produces order `b + w + 1`. An already formed two-factor product vector
must instead be supplied using interaction order 1.

Zero-sum balance is assessed after dividing a vector by its largest
absolute coefficient. If `z = x / max(abs(x))`, its relative imbalance
is `abs(sum(z)) / sum(abs(z))`, and it is treated as zero-sum when that
value is no greater than `tol`.

A single mode and interaction order apply to every vector in
`contrasts`. Lists containing contrasts of different orders should be
split, rescaled in separate calls, and recombined. Selectors, averaging
vectors, and contrasts that should retain their supplied scale should
bypass this function. That bypass is the R-workflow equivalent of Psy's
original No Rescaling choice; it does not require a function call.

## Examples

``` r
raw <- list(
    "Groups 1 and 2 versus 3 and 4" = c(1, 1, -1, -1)
)

rescale_contrasts(raw, mode = "mean_difference")
#> $`Groups 1 and 2 versus 3 and 4`
#> [1]  0.5  0.5 -0.5 -0.5
#> 

product <- list(
    "Two-factor interaction" = c(1, -1, -1, 1)
)
rescale_contrasts(
    product,
    mode = "interaction",
    interaction_order = 1
)
#> $`Two-factor interaction`
#> [1]  1 -1 -1  1
#> 
```
