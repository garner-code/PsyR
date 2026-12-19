# Package index

## Main workflow

Rescale contrasts and compute simultaneous confidence intervals.

- [`psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md) :
  Calculate confidence intervals for contrasts of interest from ANOVA
  models
- [`rescale_contrasts()`](https://psyr-project.github.io/PsyR/reference/rescale_contrasts.md)
  : Rescale contrast coefficients using Psy conventions
- [`get_cis()`](https://psyr-project.github.io/PsyR/reference/get_cis.md)
  : Calculate CIs for a contrast table (emmeans object) given a critical
  constant
- [`compute_contrast_ci()`](https://psyr-project.github.io/PsyR/reference/compute_contrast_ci.md)
  : Compute the range over which the average effect would likely vary
- [`compute_contrast_p_value()`](https://psyr-project.github.io/PsyR/reference/compute_contrast_p_value.md)
  : Compute a PsyR-compatible p-value for an ANOVA contrast
- [`algina_keselman_ci()`](https://psyr-project.github.io/PsyR/reference/algina_keselman_ci.md)
  : Algina-Keselman confidence intervals for standardized effects
- [`print(`*`<psyr_ci>`*`)`](https://psyr-project.github.io/PsyR/reference/print.psyr_ci.md)
  : Print PsyR confidence-interval results
- [`print(`*`<psyr_contrast_table>`*`)`](https://psyr-project.github.io/PsyR/reference/print.psyr_contrast_table.md)
  : Print a PsyR contrast table
- [`print(`*`<psyr_legacy_anova>`*`)`](https://psyr-project.github.io/PsyR/reference/print.psyr_legacy_anova.md)
  : Print a Psy legacy ANOVA contrast table

## Critical constants

Critical constants for individual, Bonferroni and post-hoc intervals.

- [`cc_bonf_t()`](https://psyr-project.github.io/PsyR/reference/cc_bonf_t.md)
  : Compute critical constant using bonferroni t procedure
- [`cc_ind_t()`](https://psyr-project.github.io/PsyR/reference/cc_ind_t.md)
  : compute critical constant for individual CI
- [`cc_ph_b()`](https://psyr-project.github.io/PsyR/reference/cc_ph_b.md)
  : Critical constant for post-hoc simultaneous between CIs
- [`cc_ph_bw()`](https://psyr-project.github.io/PsyR/reference/cc_ph_bw.md)
  : Critical constant for post-hoc simultaneous between x within CIs
- [`cc_ph_w()`](https://psyr-project.github.io/PsyR/reference/cc_ph_w.md)
  : Critical constant for simultaneous post-hoc intervals for
  within-subject contrasts
- [`cc_smr()`](https://psyr-project.github.io/PsyR/reference/cc_smr.md)
  : Convert the critical constant for the SMR test into a critical
  constant for the computation of confidence intervals.

## Distributions

Roy’s greatest characteristic root and the studentized maximum root.

- [`pgcr()`](https://psyr-project.github.io/PsyR/reference/pgcr.md) :
  Probability calculator for Roy's (1953) Greatest Characteristic Root
  distribution
- [`gcr_cdf()`](https://psyr-project.github.io/PsyR/reference/gcr_cdf.md)
  : Cumulative density function for Roy's (1953) Greatest Characteristic
  Root distribution
- [`gcr_crit()`](https://psyr-project.github.io/PsyR/reference/gcr_crit.md)
  : Find the critical value theta (GCR), given alpha, s, m, & n
- [`smr_crit()`](https://psyr-project.github.io/PsyR/reference/smr_crit.md)
  : Compute the critical value for the Studentized Maximum Root (SMR)
  distribution
- [`wishartlr_sample()`](https://psyr-project.github.io/PsyR/reference/wishartlr_sample.md)
  : Simulate largest roots of Wishart matrices
- [`ibeta()`](https://psyr-project.github.io/PsyR/reference/ibeta.md) :
  Incomplete beta function

## Helpers

- [`check_contrast_families()`](https://psyr-project.github.io/PsyR/reference/check_contrast_families.md)
  : Infer or check families for emmeans contrast tables

- [`check_emmeans_model()`](https://psyr-project.github.io/PsyR/reference/check_emmeans_model.md)
  : Require multivariate emmeans tables for within and mixed families

- [`compute_df()`](https://psyr-project.github.io/PsyR/reference/compute_df.md)
  : Compute degrees of freedom for the within or between family of
  contrasts

- [`get_contrast_coefficients()`](https://psyr-project.github.io/PsyR/reference/get_contrast_coefficients.md)
  :

  Get the contrast coefficient vectors from a list of contrast tables
  output by emmeans `contrast` function

- [`get_levels()`](https://psyr-project.github.io/PsyR/reference/get_levels.md)
  : get number of levels in a factor

- [`se_cont()`](https://psyr-project.github.io/PsyR/reference/se_cont.md)
  : Compute the standard error of a contrast

- [`update_attributes()`](https://psyr-project.github.io/PsyR/reference/update_attributes.md)
  : Update attributes of contrast table with Psy CI info

## Data sets

- [`anxiety`](https://psyr-project.github.io/PsyR/reference/anxiety.md)
  : data set looking at treatment outcomes for anxiety
- [`depression`](https://psyr-project.github.io/PsyR/reference/depression.md)
  : depression data - 3 x (3)
- [`distraction`](https://psyr-project.github.io/PsyR/reference/distraction.md)
  : Distraction data - (3 x 3)
- [`drive_sleepy`](https://psyr-project.github.io/PsyR/reference/drive_sleepy.md)
  : Drive sleepy data - 2 x 2
- [`experience`](https://psyr-project.github.io/PsyR/reference/experience.md)
  : Experience of therapist data - 3 x 4
- [`fatigue`](https://psyr-project.github.io/PsyR/reference/fatigue.md)
  : Fatigue data - single-factor between-subjects
- [`kevin_within`](https://psyr-project.github.io/PsyR/reference/kevin_within.md)
  : kevin_within data - single-factor within-subjects
- [`priming`](https://psyr-project.github.io/PsyR/reference/priming.md)
  : Priming lexical decision task data - (3 x 3)
- [`social_anxiety`](https://psyr-project.github.io/PsyR/reference/social_anxiety.md)
  : social_anxiety data - 3 x (4)
- [`spacing`](https://psyr-project.github.io/PsyR/reference/spacing.md)
  : Plant spacing data - 4 x 3
