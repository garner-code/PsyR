# Between Subjects 2 x 2 Factorial Design with Simple Effects Contrasts

The following is a vignette to demonstrate a planned contrast analysis
for 2 x 2 between-subjects designs with simple effects, as described in
chapter 4 of Bird (2004). Specifically, PsyR will be used to generate
Simultaneous Confidence Intervals (SCIs) for each contrast of interest,
from which one can better understand the magnitude and directionality of
an effect captured by a contrast.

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

The `drive_sleepy` dataframe contains the results of a between-subjects
experiment examining the impact of sleep deprivation and vehicle noise,
vibration and harshness (NVH) on driving performance. Sleep deprivation
has 2 levels (twelve or zero hours of sleep deprivation), and NVH has 2
levels (high or low NVH). The dependent variable is driving performance,
as operationalised by a driving errors score where a higher score is
indicative of poorer performance.

Let’s load the data, then call the
[`head()`](https://rdrr.io/r/utils/head.html) function to print the
first 5 rows.

``` r

data(drive_sleepy)
head(drive_sleepy, 5)
```

    ##   group performance subID sleep_deprivation  nvh
    ## 1     1          44     1                12 high
    ## 2     1          39     2                12 high
    ## 3     1          42     3                12 high
    ## 4     1          47     4                12 high
    ## 5     1          44     5                12 high

To learn more about the `drive_sleepy` dataframe, call the help function
using [`?df`](https://rdrr.io/r/stats/Fdist.html).

``` r

?drive_sleepy
```

Also, let’s tidy up the data, labelling the levels of our independent
variable for greater clarity.

``` r

drive_sleepy <- drive_sleepy %>%
  mutate(
    sleep_deprivation = factor(sleep_deprivation),
    sleep_deprivation = fct_recode(sleep_deprivation, "Zero Hours" = "0", "Twelve Hours" = "12"),
    sleep_deprivation = fct_relevel(sleep_deprivation, "Twelve Hours", "Zero Hours"),
    nvh = factor(nvh),
    nvh = fct_relevel(nvh, "high", "low")
  )
```

Next, let’s visualise our data. Doing so allows us to more intuitively
understand its layout.

``` r

drive_sleepy |> 
  ggplot(aes(x = nvh, y = performance, colour = sleep_deprivation, shape = sleep_deprivation)) +
  stat_summary(fun = mean, geom = "point", size = 3, aes(group = sleep_deprivation)) +
  stat_summary(fun = mean, geom = "line", aes(group = sleep_deprivation)) +
  theme_classic(base_size = 14) +
  theme(legend.position = c(.15, .15))
```

![](between_subjects_2x2_factorial-w-simple_files/figure-html/graphit-1.png)

## The Analysis

Here we will generate the necessary statistical output from which to use
PsyR to construct SCIs.

To start, let’s generate ANOVA output using
[`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html), and store
it in the `aov_out` object. To do so, place `subID` in the “id”
argument, `performance` in the “dv” argument, the `drive_sleepy`
dataframe in the “data” argument, and our between-subjects factors as a
vector in the “between” argument. Let’s also tell “anova_table” to not
enact any corrections. Note that the generation and storage of
[`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html) output in
this specific manner is essential for downstream compatibility with
functions in the `emmeans` package, and for eventual generation of SCIs
with PsyR.

``` r

aov_out <- aov_ez(
  id = "subID",
  dv = "performance",
  data = drive_sleepy,
  between = c("sleep_deprivation", "nvh"),
  anova_table = list(correction = "none")
)
```

Time to define our contrasts!

Assembly of contrasts in this design will follow a slightly different
workflow to other designs without simple effects. Following the
Studentized Maximum Root (SMR) procedure outlined on pages 353 and 354
of Bird and Hadzi-Pavlovic (2005), we will place our contrasts of
interest into a set of lists and then define our SMR parameters based on
our family of models. Here we will define one all factorial family which
will allow us to investigate planned A and B main effects contrasts,
their product interaction contrasts, and any planned simple effects
contrasts pertaining to both the A and B families.

To start, let’s define our between-subjects main effects contrasts for
each factor and store them using
[`base::list()`](https://rdrr.io/r/base/list.html) within the
`btwn_cont` object. These contrasts must be defined in mean difference
scaling. The planned main effects contrasts are as follows:

- “Sleep_Dep” ➞ The difference on driving performance scores when under
  twelve versus zero hours of sleep deprivation.

- “NVH” ➞ The difference on driving performance scores when under high
  versus low levels of NVH.

``` r

btwn_cont <- list(
  "Sleep_Dep" = c(0.5, -0.5, 0.5, -0.5),
  "NVH" = c(0.5, 0.5, -0.5, -0.5)
)
```

Next, let’s generate and store cell means for our data. To do so, create
`emms` and call
[`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html).
Place `aov_out` in the “Object” argument and a vector containing our
independent variables in the “Specs” argument. Note that the displayed
output, both here and throughout the remainder of this vignette, will be
curated such that only correct and relevant output is shown.

``` r

emms <- emmeans(
  object = aov_out, 
  specs = c("sleep_deprivation", "nvh")
)
```

| sleep_deprivation | nvh  | emmean |
|-------------------|------|--------|
| Twelve Hours      | high | 43.44  |
| Zero Hours        | high | 36.80  |
| Twelve Hours      | low  | 45.48  |
| Zero Hours        | low  | 28.16  |

Let’s now generate and store statistical tests of each of our main
effects contrasts. To do so, create `mfx` and call
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html).
Place `emms` in the “Object” argument and `btwn_cont` in the “Method”
argument. Displayed below is a curated table with only the correct
output generated by
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html).
Generating this output is necessary for when we later apply an SMR
correction.

``` r

mfx <- contrast(
  object = emms,
  method = btwn_cont
)
```

| contrast  | estimate | SE   | df    |
|-----------|----------|------|-------|
| Sleep_Dep | 11.98    | 0.96 | 96.00 |
| NVH       | 3.30     | 0.96 | 96.00 |

We must also define our interaction contrast, which is the interaction
scaled product of the main effects contrasts of sleep deprivation and
NVH. For the sake of clarity, this contrast has been defined separately
in this vignette, but it is also possible to add this contrast to the
above `btwn_cont` list.

- “int” ➞ The product of each of our between-subjects main effects
  contrasts, in interaction scaling.

``` r

int <- contrast(
  object = emms, 
  method = list("int" = c(1, -1, -1, 1))
)
```

| contrast | estimate | SE   | df    |
|----------|----------|------|-------|
| int      | -10.68   | 1.92 | 96.00 |

Next, let’s produce simple effects contrasts of NVH at each level of
sleep deprivation and of sleep deprivation at each level of NVH. First,
create the `nvh_by_sleep_dep` object. This will store a model which
attempts to predict our previously made `aov_out` by using driving error
scores at each level of NVH. Next, create the `simp_fx_contrast` object
which will store a contrast defined within a
[`base::list()`](https://rdrr.io/r/base/list.html) which will be used to
generically compare two levels of the same factor. Finally, create
`nvh_simp_fx`, an object which will store statistical output pertaining
to two simple effects contrasts examining the effect of NVH in
participants with twelve hours of sleep deprivation versus that same
effect in participants with zero hours of sleep deprivation.

``` r

nvh_by_sleep_dep <- emmeans(aov_out, ~ nvh | sleep_deprivation)
simp_fx_contrast  <- list("sfx" = c(1, -1))
nvh_simp_fx <- contrast(
  object = nvh_by_sleep_dep, 
  method = simp_fx_contrast
)
```

| contrast | sleep_deprivation | estimate | SE   | df    |
|----------|-------------------|----------|------|-------|
| sfx      | Twelve Hours      | -2.04    | 1.36 | 96.00 |
| sfx      | Zero Hours        | 8.64     | 1.36 | 96.00 |

Following similar steps, let’s also produce simple effects contrasts of
sleep deprivation at both high and low NVH.

``` r

sleep_dep_by_nvh <- emmeans(aov_out, ~ sleep_deprivation | nvh)
sdep_simp_fx <- contrast(
  object = sleep_dep_by_nvh, 
  method = simp_fx_contrast
)
```

| contrast | nvh  | estimate | SE   | df    |
|----------|------|----------|------|-------|
| sfx      | high | 6.64     | 1.36 | 96.00 |
| sfx      | low  | 17.32    | 1.36 | 96.00 |

Finally, let’s apply the SMR correction to all our contrasts and produce
their corresponding SCIs. To do so, we first need to create the `all_fx`
and `alphas` objects. `all_fx` will take in a vector containing all
contrasts tables of interest, and `alphas` will be set at the nominal ⍺
= .05. Note that ⍺ levels will be be adjusted by the
[`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md)
function to ensure the appropriate alpha is used per contrast.

Next, create the object `smr_params` using the
[`base::list()`](https://rdrr.io/r/base/list.html) function. Within the
function call, set `p` and `q` according to the guidelines on page 359
of Bird and Hadzi-Pavlovic (2005). For the purposes of replication, you
may opt to set values for `n_sim` and `seed`.

Finally, create the `output` object by calling
[`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md),
where:

- The model is set as the previously made `aov_out` object, where the
  model must be made using the afex package (and of class afex_aov).

- The contrast_tables argument is set as the previously made `all_fx`
  list.

- The method is set as “smr”, constructing confidence intervals
  according to the SMR method set out in pages 359 - 360 of Bird and
  Hadzi-Pavlovic (2005).

- Alpha is set at `alphas` (both here and by default), indicating the
  desired type I error rate. The
  [`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md)
  function will adjust the nominal ⍺ to be appropriate per contrast so
  as to indirectly control the FWER \< .05.

``` r

all_fx <- c(mfx, int, nvh_simp_fx, sdep_simp_fx) 
alphas = 0.05 # because we adjust by contrast

# because we are testing for A(b) and B(a) (and implicitly for A, B, and AB)
# we define our smr parameters using row 4 of Table 2 of Bird & Hadzi-Pavlovic (2005)
p <- 2 
q <- 2
smr_params <- list(
  p = p,
  q = q,
  n_sim = 100000, # this the default
  seed = 42 # set seed if you want to replicate simulation of smr distribution
)

output <- psyci(
  model = aov_out,
  contrast_tables = all_fx,
  method = "smr",
  smr_params = smr_params,
  alpha = alphas
) 
```

| contrast  | sfx          | estimate | SE   | df1 | df2 | F_value | F_crit | p_adj | lower  | upper |
|-----------|--------------|----------|------|-----|-----|---------|--------|-------|--------|-------|
| Sleep_Dep |              | 11.98    | 0.96 | 1   | 96  | 155.59  | 8.94   | 0.00  | 9.11   | 14.85 |
| NVH       |              | 3.30     | 0.96 | 1   | 96  | 11.81   | 8.94   | 0.02  | 0.43   | 6.17  |
| int       |              | -10.68   | 1.92 | 1   | 96  | 30.91   | 8.94   | 0.00  | -16.42 | -4.94 |
| sfx       | Twelve Hours | -2.04    | 1.36 | 1   | 96  | 2.26    | 8.94   | 0.64  | -6.10  | 2.02  |
| sfx       | Zero Hours   | 8.64     | 1.36 | 1   | 96  | 40.46   | 8.94   | 0.00  | 4.58   | 12.70 |
| sfx       | high         | 6.64     | 1.36 | 1   | 96  | 23.90   | 8.94   | 0.00  | 2.58   | 10.70 |
| sfx       | low          | 17.32    | 1.36 | 1   | 96  | 162.61  | 8.94   | 0.00  | 13.26  | 21.38 |

## The Interpretation

A simple effects analysis allows one to isolate and understand an
interaction effect. This analysis is enhanced by creating SCIs which
help a researcher to understand the magnitude and directionality of
effects pertaining to each contrast. SCIs thus facilitate comparison of
effect sizes which can give greater clarity as to what is driving an
interaction effect. For example, with reference to the current example’s
interaction effect, the following may be said.

- There is an interaction between sleep deprivation and NVH. When
  comparing participants at twelve hours of sleep deprivation to those
  with no sleep deprivation, the effect of high NVH resulted in between
  4.94 and 16.42 more driving errors than in those with twelve hours of
  sleep deprivation.

To understand what may be driving this interaction, we may look towards
simple effects contrasts.

- When at twelve hours of sleep deprivation, there is insufficient
  evidence to suggest that NVH levels cause a difference in driving
  performance (-6.101, 2.021). However, participants at zero hours of
  sleep deprivation performed between 4.58 and 12.70 more driving errors
  when experiencing high rather than low NVH.

- When experiencing high levels of NVH, participants with twelve hours
  of sleep deprivation made between 2.58 and 10.70 more driving errors
  than participants with zero hours. Likewise, when experiencing low
  levels of NVH, participants with twelve hours of sleep deprivation
  make between 13.26 and 21.38 more driving errors than participants
  with zero hours. Further, because this pair of simple effects
  contrasts contains non-overlapping SCIs, as the upper limit of A(b1) =
  10.701 \< lower limit of A(b2) = 13.259, we can make a stronger
  inference that this is likely representative of the true effect at the
  population level.

Thus, the AB interaction effect of sleep deprivation x NVH seems to be
driven by the simple effect of NVH at each level of sleep deprivation,
where the effects of sleep deprivation are most pronounced when NVH is
low.

------------------------------------------------------------------------

![](../reference/figures/logo.png)

------------------------------------------------------------------------

Bird, Kevin. 2004. *Analysis of Variance via Confidence Intervals*.
<https://doi.org/10.4135/9781849208598>.

Bird, Kevin D., and Dusan Hadzi-Pavlovic. 2005. “Studentized Maximum
Root Procedures for Coherent Analyses of Two-Factor Fixed-Effects
Designs.” *Psychological Methods* 10 (3): 352–66.
<https://doi.org/10.1037/1082-989X.10.3.352>.
