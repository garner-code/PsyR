# Compute a PsyR-compatible p-value for an ANOVA contrast

Computes two-sided p-values that use the same reference distributions as
PsyR's confidence-interval procedures. The returned value is the
smallest family-wise alpha at which the corresponding PsyR confidence
interval would reject the supplied null value. It is therefore a
contrast-specific p-value, not an omnibus test of the complete contrast
family.

## Usage

``` r
compute_contrast_p_value(
  estimate,
  se_contrast,
  method,
  v_e,
  family = NULL,
  n_k = NULL,
  v_b = NULL,
  v_w = NULL,
  smr_params = NULL,
  null = 0
)
```

## Arguments

- estimate:

  A numeric vector of contrast estimates.

- se_contrast:

  A positive numeric vector containing the standard errors of the
  contrast estimates.

- method:

  A single method code: `"ind"` for an individual t procedure, `"bf"`
  for a Bonferroni-t procedure, `"ph"` for a post-hoc procedure, or
  `"smr"` for a Studentized Maximum Root procedure.

- v_e:

  A single positive number giving the error degrees of freedom.

- family:

  For `method = "ph"`, a single family code: `"b"` for a
  between-subjects family, `"w"` for a within-subjects family, or `"bw"`
  for a between-by-within family.

- n_k:

  For `method = "bf"`, the positive integer number of contrasts in the
  family.

- v_b:

  For post-hoc between-subjects calculations, the positive integer
  between-subjects degrees of freedom.

- v_w:

  For post-hoc within-subjects calculations, the positive integer
  within-subjects degrees of freedom.

- smr_params:

  For `method = "smr"`, a named list containing positive integers `p`
  and `q`. It may also contain `n_sim`, the number of Wishart
  simulations (an integer of at least 3; default 100000), and `seed`, an
  optional non-negative integer random seed.

- null:

  A numeric null value. A scalar is recycled across contrasts. Default
  is zero.

## Value

A numeric vector of p-values with the same length as the recycled
`estimate`, `se_contrast`, and `null` inputs. Names are retained from
the first named, non-scalar input. Missing values in any of those inputs
produce a missing p-value.

## Details

`method = "ph"` selects the reference distribution from `family`.
Between- subjects contrasts use Scheffe's F procedure, within-subjects
contrasts use the corresponding Hotelling procedure, and
between-by-within contrasts use Roy's Greatest Characteristic Root
distribution through
[`pgcr()`](https://psyr-project.github.io/PsyR/reference/pgcr.md).

The SMR calculation uses the same simulated moment-based scaled-F
approximation as
[`smr_crit()`](https://psyr-project.github.io/PsyR/reference/smr_crit.md).
Set `smr_params$seed` when results must be reproducible across separate
calls.

For `method = "bf"`, the result is explicitly two-tailed: with observed
`F = t^2`, PsyR returns `min(1, n_k * P(F(1, v_e) >= F))`, equivalently
`min(1, n_k * 2 * P(T(v_e) >= abs(t)))`.

## Examples

``` r
compute_contrast_p_value(
    estimate = 2.5,
    se_contrast = 1.2,
    method = "ind",
    v_e = 24
)
#> [1] 0.04804409

compute_contrast_p_value(
    estimate = c(2.5, -1.1),
    se_contrast = c(1.2, 0.8),
    method = "ph",
    family = "b",
    v_e = 24,
    v_b = 3
)
#> [1] 0.2539958 0.6026361
```
