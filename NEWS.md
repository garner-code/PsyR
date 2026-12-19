# PsyR 0.1.0

* Initial CRAN submission.

## Features

* `psyci()` computes simultaneous confidence intervals for planned and
  post-hoc contrasts from 'afex' ANOVA models and 'emmeans' contrast tables,
  for between-subjects, within-subjects and mixed designs.
* Supported procedures: individual and Bonferroni t intervals (`cc_ind_t()`,
  `cc_bonf_t()`), post-hoc F-based intervals (`cc_ph_b()`, `cc_ph_w()`), Roy's
  greatest characteristic root (`cc_ph_bw()`, `pgcr()`, `gcr_crit()`) and the
  studentized maximum root procedure (`cc_smr()`, `smr_crit()`).
* `rescale_contrasts()` scales contrast coefficients as mean-difference or
  interaction contrasts, following the conventions of the 'Psy' program.
* `algina_keselman_ci()` gives standardized intervals based on the noncentral
  t distribution.
* `compute_contrast_p_value()` reports 'Psy'-compatible p-values.
* Example data sets and vignettes reproduce the analyses of the 'Psy' program.
