# Changelog

## PsyR 0.1.0

- Initial CRAN submission.

### Features

- [`psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md)
  computes simultaneous confidence intervals for planned and post-hoc
  contrasts from ‘afex’ ANOVA models and ‘emmeans’ contrast tables, for
  between-subjects, within-subjects and mixed designs.
- Supported procedures: individual and Bonferroni t intervals
  ([`cc_ind_t()`](https://psyr-project.github.io/PsyR/reference/cc_ind_t.md),
  [`cc_bonf_t()`](https://psyr-project.github.io/PsyR/reference/cc_bonf_t.md)),
  post-hoc F-based intervals
  ([`cc_ph_b()`](https://psyr-project.github.io/PsyR/reference/cc_ph_b.md),
  [`cc_ph_w()`](https://psyr-project.github.io/PsyR/reference/cc_ph_w.md)),
  Roy’s greatest characteristic root
  ([`cc_ph_bw()`](https://psyr-project.github.io/PsyR/reference/cc_ph_bw.md),
  [`pgcr()`](https://psyr-project.github.io/PsyR/reference/pgcr.md),
  [`gcr_crit()`](https://psyr-project.github.io/PsyR/reference/gcr_crit.md))
  and the studentized maximum root procedure
  ([`cc_smr()`](https://psyr-project.github.io/PsyR/reference/cc_smr.md),
  [`smr_crit()`](https://psyr-project.github.io/PsyR/reference/smr_crit.md)).
- [`rescale_contrasts()`](https://psyr-project.github.io/PsyR/reference/rescale_contrasts.md)
  scales contrast coefficients as mean-difference or interaction
  contrasts, following the conventions of the ‘Psy’ program.
- [`algina_keselman_ci()`](https://psyr-project.github.io/PsyR/reference/algina_keselman_ci.md)
  gives standardized intervals based on the noncentral t distribution.
- [`compute_contrast_p_value()`](https://psyr-project.github.io/PsyR/reference/compute_contrast_p_value.md)
  reports ‘Psy’-compatible p-values.
- Example data sets and vignettes reproduce the analyses of the ‘Psy’
  program.
