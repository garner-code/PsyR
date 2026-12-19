# Planned Factorial Analysis of Mixed Designs with Simple Effects

The following is a vignette to demonstrate how to conduct a planned
analysis with simple effects contrasts of a between- x within-subjects
design. Specifically, this vignette highlights how one may use PsyR to
create Simultaneous Confidence Intervals (SCIs) which allow a researcher
to better understand the magnitude and directionality of an effect
captured by a contrast.

## The Packages

To use PsyR to calculate confidence intervals for contrast effects, we
will utilise a workflow with functions from
[afex](https://www.rdocumentation.org/packages/afex/versions/1.4-1) to
generate ANOVA output, and [emmeans](https://rvlenth.github.io/emmeans/)
to obtain estimated marginal means and the required contrast estimates.
So let’s load those packages, and any others that are helpful for our
workflow.

``` r

library(afex)
library(emmeans)
library(PsyR)
library(dplyr)
library(forcats)
library(ggplot2)
```

## The Data

The `depression` dataframe contains the results of a longitudinal study
examining the impact of treatments for depression on *N* = 15 patients.
Patients were randomly assigned to one of 3 treatment conditions
(Treatment 1, Treatment 2, or a waitlist Control), and their happiness
was measured at 3 occasions (pre-treatment, immediately post-treatment,
and at a follow up). The dependent variable is happiness, with a higher
score being indicative of greater happiness.

Let’s load the data, then call the
[`head()`](https://rdrr.io/r/utils/head.html) function to print the
first 5 rows.

``` r

data(depression)
head(depression, 5)
#> # A tibble: 5 × 5
#>   Group GrpNum Time  Happiness Subject
#>   <chr>  <dbl> <chr>     <dbl>   <dbl>
#> 1 Tmt1       1 Pre          13       1
#> 2 Tmt1       1 Pre          12       2
#> 3 Tmt1       1 Pre           7       3
#> 4 Tmt1       1 Pre           8       4
#> 5 Tmt1       1 Pre          10       5
```

To learn more about the `depression` dataframe, call the help function
using [`?df`](https://rdrr.io/r/stats/Fdist.html).

``` r

?depression
```

Also, let’s tidy up the data, labelling the levels of our factors for
greater clarity.

``` r

depression <- depression %>%
  mutate(
    Group = fct_relevel(Group, 'Ctrl', 'Tmt1', 'Tmt2'),
    Time = fct_relevel(Time, 'Pre', 'Post', 'FU'),
    Subject = factor(Subject)
  )
```

Next, let’s visualise our data. Doing so allows us to more intuitively
understand its layout.

``` r

depression %>% 
  group_by(Group, Time) %>%
  summarise(mean_happiness = mean(Happiness)) %>%
  ggplot(aes(x = Time, y = mean_happiness, group = Group, colour = Group)) +
  geom_point(aes(fill = Group, shape = Group), size = 3) +
  geom_line() + 
  scale_shape_manual(values = c(21:24)) +
  theme_classic(base_size = 14) +
  theme(legend.position = c(.15, .80))
```

![](planned-factorial_mixed-designs_simple-effects_files/figure-html/plothappiness-1.png)

## The Analysis

Here we will obtain and store the necessary output from which to use
PsyR to construct SCIs.

To start, we must generate ANOVA output pertaining to our data. To do
so, let’s specify that we want a multivariate analysis, using
[`afex::afex_options()`](https://rdrr.io/pkg/afex/man/afex_options.html).
Next, create a new object `aov_out`, and then call
[`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html). Take in
the `Subject` column to identify subjects, the `Happiness` column as the
dependent variable, the `depression` dataframe, the `Group` column as
the between-subjects factor, and the `Time` column as the
within-subjects factor. Let’s also tell “anova_table” to not enact any
corrections. Note that the generation and storage of
[`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html) output in
this specific manner is essential for downstream compatibility with
functions in the `emmeans` package, and for eventual generation of SCIs
with PsyR.

``` r

afex_options(emmeans_model = "multivariate")

aov_out <- aov_ez(
  id = "Subject", 
  dv = "Happiness", 
  data = depression, 
  between = "Group",
  within = "Time",
  anova_table = list(correction = "none")
)
```

Next, let’s obtain cell means for each of the nine possible cells in our
design. To do so, create a new object `emms`. Then, call
[`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html)
and specify that we want to take in `aov_out` (the object we just made)
and output based upon `Group` and `Time`. Note that the displayed
output, both here and throughout the remainder of this vignette, will be
curated such that only correct and relevant output is shown.

``` r

emms <- emmeans(
  object = aov_out, 
  specs = c("Group", "Time")
)
```

| Group | Time | emmean |
|-------|------|--------|
| Ctrl  | Pre  | 11.00  |
| Tmt1  | Pre  | 10.00  |
| Tmt2  | Pre  | 12.00  |
| Ctrl  | Post | 13.00  |
| Tmt1  | Post | 20.00  |
| Tmt2  | Post | 18.00  |
| Ctrl  | FU   | 12.00  |
| Tmt1  | FU   | 12.00  |
| Tmt2  | FU   | 18.00  |

Time to define our contrasts!

Given this is a planned analysis, contrasts must be defined prior to
data collection. In this example, the following between-subjects main
effects contrasts were chosen for analysis:

- “Ts - Ctrl” ➞ The difference between the average happiness scores of
  Treatments 1 and 2 and the waitlist Control.

- “T1 - T2” ➞ The difference between the average happiness scores of
  Treatment 1 and Treatment 2.

``` r

between_contrasts = list(
  "Ts - Ctrl" = c(-1, 0.5, 0.5),
  "T1 - T2" = c(0, 1, -1)
)
```

Now that we have defined our between-subjects main effects contrasts,
let’s obtain the row means for the between-subjects Group factor. To do
so, create `emms_btwn` by calling
[`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html),
placing `aov_out` in the “Object” argument and outputting based upon the
between-subjects factor `Group`.

``` r

emms_btwn <- emmeans(
  object = aov_out, 
  specs = c("Group")
)
```

| Group | emmean |
|-------|--------|
| Ctrl  | 12.00  |
| Tmt1  | 14.00  |
| Tmt2  | 16.00  |

Next, let’s generate and store statistical output pertaining to our
between-subjects main effects contrasts. To do so, create the `btwn_fx`
object. Next, call
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html),
setting `emms_grp` in the “Object” argument and `btwn_contrasts` in the
“Method” argument.

``` r

btwn_fx <- contrast(
  object = emms_btwn, 
  method = between_contrasts
)
```

| contrast  | estimate | SE   | df    |
|-----------|----------|------|-------|
| Ts - Ctrl | 3.00     | 1.10 | 12.00 |
| T1 - T2   | -2.00    | 1.27 | 12.00 |

Let’s also define our within-subjects main effects contrasts. As with
our between-subjects main effect contrasts, these must be defined prior
to data collection. In this example, the following contrasts were chosen
for analysis:

- “Post - Pre” ➞ The difference between average happiness scores taken
  post versus pre-treatment.

- “FU - Post” ➞ The difference between average happiness scores taken at
  follow-up versus post-treatment.

``` r

within_contrasts = list(
  "Post - Pre" = c(-1, 1, 0),
  "FU - Post" = c(0, -1, 1)
)
```

Following similar steps as with our between-subjects contrasts, let’s
obtain the column means for the different time points of measurement and
store the results of statistical output of the main effects contrasts in
the `win_fx` object.

``` r

emms_win <- emmeans(
  object = aov_out, 
  specs = "Time"
)
```

| Time | emmean |
|------|--------|
| Pre  | 11.00  |
| Post | 17.00  |
| FU   | 14.00  |

``` r

win_fx <- contrast(
  object = emms_win, 
  method = within_contrasts
)
```

| contrast   | estimate | SE   | df    |
|------------|----------|------|-------|
| Post - Pre | 6.00     | 0.74 | 12.00 |
| FU - Post  | -3.00    | 0.64 | 12.00 |

Finally, let’s obtain statistical output pertaining to our interaction
contrasts. Note that our interaction contrasts will necessarily be the
product of each combination of our between- and within-subjects main
effects contrasts.

To generate and store this output, create `int_fx` and call
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html).
Place `emms` in the “Object” argument, and a list of our between- and
within-subjects contrasts in the “Interaction” argument.

``` r

int_fx <- contrast(
  object = emms, 
  interaction = list(between_contrasts, within_contrasts)
)
```

| Group     | Time       | estimate | SE   | df    |
|-----------|------------|----------|------|-------|
| Ts - Ctrl | Post - Pre | 6.00     | 1.57 | 12.00 |
| T1 - T2   | Post - Pre | 4.00     | 1.81 | 12.00 |
| Ts - Ctrl | FU - Post  | -3.00    | 1.36 | 12.00 |
| T1 - T2   | FU - Post  | -8.00    | 1.57 | 12.00 |

### Simple Effects

In this analysis, we will define a single all factorial family
consisting of the A(b), B(a), A, B and AB effects. This will allow us to
investigate both *a* and *b* simple effects.

To obtain output pertaining to simple effects contrasts, we require the
cell means from our data. While we had previously stored these within
`emms`, the way in which they are stored in `emms` is incompatible with
the methodology used regarding simple effects contrasts. Instead, we
must generate and store cell means as split by the column of our
dataframe pertaining to the desired simple effects family, in this case
`Group`. To generate these cell means, create `win_by_grp` and call
[`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html).
Place `aov_out` in the “Object” argument, and `Time` by `Group` in the
“Specs” argument.

``` r

win_by_grp <- emmeans(object = aov_out, ~ Time | Group)
```

Next, let’s generate statistical output pertaining to each cell in our
design. To do so, create `win_by_grp_fx` and call
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html).
Place our newly made `win_by_grp` in the “Object” argument and
`within_contrasts` in the “Method” argument.

``` r

win_by_grp_fx <- contrast(
  object = win_by_grp, 
  method = within_contrasts
)
```

| contrast   | Group | estimate | SE   | df    |
|------------|-------|----------|------|-------|
| Post - Pre | Ctrl  | 2.00     | 1.28 | 12.00 |
| FU - Post  | Ctrl  | -1.00    | 1.11 | 12.00 |
| Post - Pre | Tmt1  | 10.00    | 1.28 | 12.00 |
| FU - Post  | Tmt1  | -8.00    | 1.11 | 12.00 |
| Post - Pre | Tmt2  | 6.00     | 1.28 | 12.00 |
| FU - Post  | Tmt2  | 0.00     | 1.11 | 12.00 |

Let’s now store output from which emmeans can compute simple effects
contrasts related to our between-subjects main effects contrasts. To do
so, call [`base::list()`](https://rdrr.io/r/base/list.html) and define
coefficient vectors which point to the “Post” and “FU” levels of our
within-subjects factor.

``` r

within_simple <-  list(
  "Post*" = c(0, 1, 0),
  "FU*" = c(0, 0, 1)
)
```

Next, create the `win_sfx` object. Call
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html),
placing `emms` in the “Object” argument and a list of our
between-subjects and within-subjects simple effects contrasts in the
“Interaction” argument. This will allow emmeans to compute four simple
effects contrasts pertaining to our between-subjects main effects
contrasts at the cell levels of “post” and “FU”.

``` r

win_sfx <- contrast(
  object = emms, 
  interaction = list(between_contrasts, within_simple)
)
```

| Group_custom | Time_custom | estimate | SE   | df    |
|--------------|-------------|----------|------|-------|
| Ts - Ctrl    | Post\*      | 6.00     | 1.12 | 12.00 |
| T1 - T2      | Post\*      | 2.00     | 1.29 | 12.00 |
| Ts - Ctrl    | FU\*        | 3.00     | 1.76 | 12.00 |
| T1 - T2      | FU\*        | -6.00    | 2.03 | 12.00 |

Following similar steps, let’s generate and store statistical output of
simple effects contrasts capturing differences between levels of the
between-subjects factor for each within-subjects main effects contrast.

``` r

btwn_by_grp <- emmeans(object = aov_out, ~ Group | Time)

btwn_by_grp_fx <- contrast(
  object = btwn_by_grp, 
  method = between_contrasts
)
```

| contrast  | Time | estimate | SE   | df    |
|-----------|------|----------|------|-------|
| Ts - Ctrl | Pre  | -0.00    | 1.43 | 12.00 |
| T1 - T2   | Pre  | -2.00    | 1.65 | 12.00 |
| Ts - Ctrl | Post | 6.00     | 1.12 | 12.00 |
| T1 - T2   | Post | 2.00     | 1.29 | 12.00 |
| Ts - Ctrl | FU   | 3.00     | 1.76 | 12.00 |
| T1 - T2   | FU   | -6.00    | 2.03 | 12.00 |

``` r

between_simple <-  list(
  "Ctrl*" = c(1, 0, 0),
  "T1*" = c(0, 1, 0),
  "T2*" = c(0, 0, 1)
)
btwn_sfx <- contrast(
  object = emms, 
  interaction = list(between_simple, within_contrasts)
)
```

| Group_custom | Time_custom | estimate | SE   | df    |
|--------------|-------------|----------|------|-------|
| Ctrl\*       | Post - Pre  | 2.00     | 1.28 | 12.00 |
| T1\*         | Post - Pre  | 10.00    | 1.28 | 12.00 |
| T2\*         | Post - Pre  | 6.00     | 1.28 | 12.00 |
| Ctrl\*       | FU - Post   | -1.00    | 1.11 | 12.00 |
| T1\*         | FU - Post   | -8.00    | 1.11 | 12.00 |
| T2\*         | FU - Post   | 0.00     | 1.11 | 12.00 |

### Applying PsyR to generate SCIs

To generate SCIs relevant to each contrast within our planned analysis,
let’s do the following. First, create the object `all_fx`, within which
we will store a [`base::list()`](https://rdrr.io/r/base/list.html) that
contains statistical output pertaining to all contrasts of interest
within our all factorial family. Next, create `alphas`, which will take
in a list of alphas of $`m`$ length, where $`m`$ = 3 = the number of
families in our analysis. Here, ⍺ will be set at
$`m · ⍺ = 3 · .05 = .15`$. Finally, we must define `family_group`. Note
that while PsyR generally infers the family and participating factors
for every original emmgrid, the family_group argument must be manually
defined when conducting an all-factorial simple effects analysis. To do
so, call [`base::rep()`](https://rdrr.io/r/base/rep.html) to generate
the string “all_factorial” a number of times equal to the length of
`all_fx` (3).

Next, we will call
[`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md)
and input the following.

- The model is set as the previously made `aov_out` object, where the
  model must be made using the afex package (and of class afex_aov).

- The contrast_tables argument is set as the previously made `all_fx`
  list.

- The method is set as “bf” to indicate a Bonferroni adjustment should
  be enacted.

- alpha is set at `alphas`, indicating the desired type I error rate
  should be set per family at .15 (as has been previously established).

- family_group is set as the previously made `family_group`.

``` r

all_fx <- list(win_fx, btwn_fx, int_fx, win_sfx, btwn_sfx)
alphas = 3 * .05
family_group <- rep("all_factorial", length(all_fx))

output <- psyci(
  model = aov_out,
  contrast_tables = all_fx,
  method = "bf",
  alpha = alphas,
  family_group = family_group
)
```

| Group     | Time       | estimate | SE   | df1 | df2 | F_value | F_crit | p_adj | lower  | upper |
|-----------|------------|----------|------|-----|-----|---------|--------|-------|--------|-------|
|           | Post - Pre | 6.00     | 0.74 | 1   | 12  | 66.12   | 9.94   | 0.00  | 3.67   | 8.33  |
|           | FU - Post  | -3.00    | 0.64 | 1   | 12  | 21.89   | 9.94   | 0.01  | -5.02  | -0.98 |
| Ts - Ctrl |            | 3.00     | 1.10 | 1   | 12  | 7.47    | 9.94   | 0.33  | -0.46  | 6.46  |
| T1 - T2   |            | -2.00    | 1.27 | 1   | 12  | 2.49    | 9.94   | 1.00  | -6.00  | 2.00  |
| Ts - Ctrl | Post - Pre | 6.00     | 1.57 | 1   | 12  | 14.69   | 9.94   | 0.04  | 1.07   | 10.93 |
| T1 - T2   | Post - Pre | 4.00     | 1.81 | 1   | 12  | 4.90    | 9.94   | 0.85  | -1.70  | 9.70  |
| Ts - Ctrl | FU - Post  | -3.00    | 1.36 | 1   | 12  | 4.86    | 9.94   | 0.86  | -7.29  | 1.29  |
| T1 - T2   | FU - Post  | -8.00    | 1.57 | 1   | 12  | 25.95   | 9.94   | 0.00  | -12.95 | -3.05 |
| Ts - Ctrl | Post\*     | 6.00     | 1.12 | 1   | 12  | 28.80   | 9.94   | 0.00  | 2.48   | 9.52  |
| T1 - T2   | Post\*     | 2.00     | 1.29 | 1   | 12  | 2.40    | 9.94   | 1.00  | -2.07  | 6.07  |
| Ts - Ctrl | FU\*       | 3.00     | 1.76 | 1   | 12  | 2.90    | 9.94   | 1.00  | -2.55  | 8.55  |
| T1 - T2   | FU\*       | -6.00    | 2.03 | 1   | 12  | 8.71    | 9.94   | 0.22  | -12.41 | 0.41  |
| Ctrl\*    | Post - Pre | 2.00     | 1.28 | 1   | 12  | 2.45    | 9.94   | 1.00  | -2.03  | 6.03  |
| T1\*      | Post - Pre | 10.00    | 1.28 | 1   | 12  | 61.22   | 9.94   | 0.00  | 5.97   | 14.03 |
| T2\*      | Post - Pre | 6.00     | 1.28 | 1   | 12  | 22.04   | 9.94   | 0.01  | 1.97   | 10.03 |
| Ctrl\*    | FU - Post  | -1.00    | 1.11 | 1   | 12  | 0.81    | 9.94   | 1.00  | -4.50  | 2.50  |
| T1\*      | FU - Post  | -8.00    | 1.11 | 1   | 12  | 51.89   | 9.94   | 0.00  | -11.50 | -4.50 |
| T2\*      | FU - Post  | 0.00     | 1.11 | 1   | 12  | 0.00    | 9.94   | 1.00  | -3.50  | 3.50  |

## The Interpretation

Simple Effects Contrasts are generally used to clarify what may be
driving an interaction effect. To demonstrate this, let’s examine the
interaction between **T1 - T2 × FU - Post**, as well as its constituent
simple effects contrasts.

This interaction contrast looks at how treatments 1 and 2 differentially
impact happiness scores at follow-up versus immediately post treatment.
Our SCIs allow us to say the following: patients who received treatment
2, as compared to treatment 1, were on average between 3.05 and 12.95
points happier at follow-up than at post.

To understand what is driving the interaction, we may partition it into
its two constituent simple effects contrasts. From these, we learn the
following:

- T1 - T2 (Post\*) & T1 - T2 (FU\*): There is insufficient evidence of a
  significant difference between treatments at the post-treatment
  measure (-2.07, 6.07), and at the follow-up measure (-12.41, 0.41).

- FU - Post (Tmt1\*) & FU - Post (Tmt2\*): Happiness scores in patients
  who received treatment 1 are between 4.50 and 11.50 points lower at
  follow-up as compared to post treatment. There is insufficient
  evidence of this effect in treatment 2, such that patients are just as
  happy at follow-up as at post-treatment (-3.50, 3.50).

### The Benefits of SCIs

In conducting a simple effects analysis with SCIs, we have been able to
clarify our understanding of the T1 - T2 × FU - Post interaction effect.
Specifically, we have shown that it is driven by the tendency of
patients who received treatment 1 to experience significantly reduced
happiness at follow-up as compared to immediately post-treatment.

Further, by examining the overlap (or lack thereof) between simple
effects confidence intervals, one can infer differences at the
population level. For example, the SCIs of the simple effects of
treatments 1 and 2 at follow-up versus immediately post-treatment allows
us to make a stronger inference that the respective population means are
different, as the upper bound (-4.50) of FU - Post (Tmt1\*) does not
overlap with the lower bound (-3.50) of FU - Post (Tmt 2\*).

------------------------------------------------------------------------

![](../reference/figures/logo.png)

------------------------------------------------------------------------
