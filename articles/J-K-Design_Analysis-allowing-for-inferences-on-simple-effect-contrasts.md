# J x K Design Allowing Simple Effects Inferences

The following is a vignette to demonstrate how to conduct either a
planned, post-hoc, or per contrast error-rate (PCER) analysis of simple
effects contrasts in a J x K design. Here, we will use PsyR to generate
Simultaneous Confidence Intervals (SCIs) pertaining to each defined
contrast, from which one can better understand the directionality and
magnitude of the effect captured by a contrast.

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
library(ggplot2)
```

## The Data

The `experience` dataframe contains the results of a between-subjects
experiment on *N* = 132 participants examining the interaction between
years of experience held by a therapist (10, 3, or less than 1) and type
of therapy (Behavioural, Cognitive, Psychotherapy and Group).
Behavioural and Cognitive therapies may be described as Directive
therapies, whereas Psychotherapy and Group therapy may be described as
Talking therapies. A higher score on the dependent variable (therapy
outcome) is indicative of improved mental health.

Let’s load the data, then call the
[`head()`](https://rdrr.io/r/utils/head.html) function to print the
first 5 rows.

``` r

data(experience)
head(experience, 5)
#> # A tibble: 5 × 5
#>   Experience Therapy     GrpNum Outcome SubjID
#>   <chr>      <chr>        <dbl>   <dbl>  <dbl>
#> 1 10yrs      Behavioural      1      15      1
#> 2 10yrs      Behavioural      1      17      2
#> 3 10yrs      Behavioural      1      19      3
#> 4 10yrs      Behavioural      1      21      4
#> 5 10yrs      Behavioural      1      23      5
```

To learn more about the `experience` dataframe, call the help function
using [`?df`](https://rdrr.io/r/stats/Fdist.html).

``` r

?experience
```

Also, let’s tidy up the data, labelling the levels of our independent
variables for greater clarity.

``` r

experience <- experience %>%
  mutate(
    Experience = factor(
      Experience,
      levels = c("10yrs", "3yrs", "<1yr")
    ),
    Therapy = factor(
      Therapy,
      levels = c("Behavioural", "Cognitive", "Psychotherapy", "Group")
    )
  )
```

Next, let’s visualise our data. Doing so allows a more intuitive
understanding of its layout.

``` r

experience %>%
  ggplot(aes(x = Experience, y = Outcome, colour = Therapy, fill = Therapy, shape = Therapy)) +
  stat_summary(fun = mean, geom = "point", size = 3, aes(group = Therapy)) +
  stat_summary(fun = mean, geom = "line", aes(group = Therapy)) +
  scale_shape_manual(values = c(21:24)) +
  theme_classic(base_size = 14) +
  theme(legend.position = c(.90, .80))
```

![](J-K-Design_Analysis-allowing-for-inferences-on-simple-effect-contrasts_files/figure-html/plotit-1.png)

## The Analysis

Here we will generate the necessary statistical output from which to
demonstrate various methods for simple effects analysis with SCIs.

To start, let’s generate output pertaining to a two-way ANOVA model of
the current data. To do so, create the object `aov_out` by calling
[`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html). Place the
`SubjID` column in the “ID” argument, `Outcome` as our dependent
variable, `experience` as our dataframe, and `Experience` and `Therapy`
as our between-subjects factors. Let’s also tell “anova_table” to not
enact any corrections. Note that the generation and storage of
[`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html) output in
this specific manner is essential for downstream compatibility with
functions in the `emmeans` package, and for eventual generation of SCIs
with PsyR.

Next, create the `emms` object by calling
[`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html)
and specify that we want to take in `aov_out` and output according to
both `Experience` and `Therapy`. Running this code will give us the cell
means for each of the twelve possible cells of the between-subjects
independent variables. Note that the displayed output, both here and
throughout the remainder of this vignette, will be curated such that
only correct and relevant output is shown.

``` r

aov_out <- aov_ez(
  id = "SubjID", 
  dv = "Outcome", 
  data = experience, 
  between = c("Experience", "Therapy"),
  anova_table = list(correction = "none")
)

emms <- emmeans(
  object = aov_out, 
  specs = c("Experience", "Therapy")
)
```

| Experience | Therapy       | emmean |
|------------|---------------|--------|
| 10yrs      | Behavioural   | 15.00  |
| 3yrs       | Behavioural   | 13.00  |
| \<1yr      | Behavioural   | 17.00  |
| 10yrs      | Cognitive     | 19.00  |
| 3yrs       | Cognitive     | 12.00  |
| \<1yr      | Cognitive     | 17.00  |
| 10yrs      | Psychotherapy | 25.00  |
| 3yrs       | Psychotherapy | 27.00  |
| \<1yr      | Psychotherapy | 11.00  |
| 10yrs      | Group         | 29.00  |
| 3yrs       | Group         | 28.00  |
| \<1yr      | Group         | 15.00  |

Now let’s define and obtain our Factor A (Experience of Therapist) and
Factor B (Type of Therapy) main effects contrasts. To do so, create the
`experience_contrasts` and `therapy_contrasts` objects. Next, call
[`base::list()`](https://rdrr.io/r/base/list.html) and define our main
effects contrasts which compare the following:

**Experience**

- “3yrs - \<1yr” ➞ The difference in therapy outcome scores for patients
  of therapists with 3 years of experience as compared to patients of
  therapists with less than 1 year of experience.

- “10yrs - 3yrs” ➞ The difference in therapy outcome scores for patients
  of therapists with 10 years of experience as compared to patients of
  therapists with 3 years of experience.

**Therapy**

- “Directive - Talking” ➞ The difference in therapy outcome scores for
  patients who received Directive therapies (Behavioural and Cognitive)
  as compared to patients who received Talking therapies (Psychotherapy
  and Group)

- “Beh - Cog” ➞ The difference in therapy outcome scores for patients
  who received Behavioural therapy as compared to patients who received
  Cognitive therapy.

- “Psych - Group” ➞ The difference in therapy outcome scores for
  patients who received Psychotherapy as compared to patients who
  received Group therapy.

``` r

experience_contrasts = list(
  "3 - <1yr" = c(0, 1, -1),
  "10yrs - 3yrs" = c(1, -1, 0)
)

therapy_contrasts = list(
  "Directive - Talking" = c(0.5, 0.5, -0.5, -0.5),
  "Beh - Cog" = c(1, -1, 0, 0),
  "Psych - Group" = c(0, 0, 1, -1)
)  
```

### Simple Effects

In this analysis, we will define the A \[A, A(b)\] and interaction (AB)
families. This will allow us to understand the impact of experience
(Factor A) at the cell levels of each type of therapy (Factor B)

To start, let’s generate the marginal means for each level of Experience
(collapsed across all types of therapy). To do so, create `emms_exp`,
and then call
[`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html),
placing `aov_out` in the “Object” argument and the `Experience` column
in the “Specs” argument.

``` r

emms_exp <- emmeans(
  object = aov_out, 
  specs = c("Experience")
)
```

| Experience | emmean |
|------------|--------|
| 10yrs      | 22.00  |
| 3yrs       | 20.00  |
| \<1yr      | 15.00  |

Next, let’s generate and store statistical output pertaining to the main
effects contrasts for Factor A. Create the `exp_fx` object, and store
within it the output of
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html).
Within this function, place our newly made `emms_exp` in the “Object”
argument, `experience_contrasts` in the “Method” argument, and tell the
function to make a Bonferroni adjustment.

``` r

exp_fx <- contrast(
  object = emms_exp, 
  method = experience_contrasts, 
  adjust = "bonferroni"
)
```

| contrast     | estimate | SE   | df     |
|--------------|----------|------|--------|
| 3 - \<1yr    | 5.00     | 1.27 | 120.00 |
| 10yrs - 3yrs | 2.00     | 1.27 | 120.00 |

Let’s now obtain and store output pertaining to simple effects contrasts
which capture the effect of each of our two chosen A main effects
contrasts at each of the four levels of Factor B (Therapy).

To do so, create `Exp_g_therapy`, and store within it the cell means of
each level of experience at each level of therapy, as generated by
[`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html).

Next, to obtain simple effects of the Factor A contrasts at each level
of Factor B, create `Ab_fx` and call
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html).
Place `Exp_g_therapy` in the “Object” argument, `experience_contrasts`
in the “Method” argument, and tell the function to make a Bonferroni
adjustment. Thus, the `Ab_fx` object will contain the results of
statistical tests of our Factor A main effects contrasts (3yrs - \<1yr,
and 10yrs - 3yrs) at each level of Therapy.

``` r

Exp_g_therapy <- emmeans(aov_out, ~ Experience | Therapy)

Ab_fx <- contrast(
  object = Exp_g_therapy, 
  method = experience_contrasts, 
  adjust = "bonferroni"
)
```

| contrast     | Therapy       | estimate | SE   | df     |
|--------------|---------------|----------|------|--------|
| 3 - \<1yr    | Behavioural   | -4.00    | 2.54 | 120.00 |
| 10yrs - 3yrs | Behavioural   | 2.00     | 2.54 | 120.00 |
| 3 - \<1yr    | Cognitive     | -5.00    | 2.54 | 120.00 |
| 10yrs - 3yrs | Cognitive     | 7.00     | 2.54 | 120.00 |
| 3 - \<1yr    | Psychotherapy | 16.00    | 2.54 | 120.00 |
| 10yrs - 3yrs | Psychotherapy | -2.00    | 2.54 | 120.00 |
| 3 - \<1yr    | Group         | 13.00    | 2.54 | 120.00 |
| 10yrs - 3yrs | Group         | 1.00     | 2.54 | 120.00 |

Finally, let’s generate and store statistical output pertaining to our
AB interaction contrasts. Note that interaction contrasts are the
product of each A and B main effect contrasts. Create `interaction_fx`
and call
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html).
Place `emms` in the “Object” argument, and a list containing our
previously established Factor A and Factor B main effects contrasts in
the “Interaction” argument. Finally, tell the function to make a
Bonferroni adjustment.

``` r

interaction_fx <- contrast(
  object = emms,
  interaction = list(experience_contrasts, therapy_contrasts),
  adjust = "bonferroni"
)
```

| experience   | therapy             | estimate | SE   | df     |
|--------------|---------------------|----------|------|--------|
| 3 - \<1yr    | Directive - Talking | -19.00   | 2.54 | 120.00 |
| 10yrs - 3yrs | Directive - Talking | 5.00     | 2.54 | 120.00 |
| 3 - \<1yr    | Beh - Cog           | 1.00     | 3.59 | 120.00 |
| 10yrs - 3yrs | Beh - Cog           | -5.00    | 3.59 | 120.00 |
| 3 - \<1yr    | Psych - Group       | 3.00     | 3.59 | 120.00 |
| 10yrs - 3yrs | Psych - Group       | -3.00    | 3.59 | 120.00 |

## Applying PsyR to generate Simultaneous Confidence Intervals

### Planned Analysis with a Bonferroni adjustment

To run our planned analysis, let’s do the following. First, create the
object `all_fx` and store within it a vector containing lists of the
results of statistical output pertaining to each of our previously
defined contrasts.

Next, create `alphas` and store within it a list of $`m`$ length, where
$`m`$ = 2 = the number of families in our analysis. Here, ⍺ will be set
at $`m · ⍺ = 2 · .05 = .1`$.

Next, we will call
[`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md)
and input the following.

- The model is set as the previously made `aov_out` object, where the
  model must be made using the afex package (and of class afex_aov).

- The contrast_tables argument is set as the previously made `all_fx`
  list.

- The method is set as “bf” to indicate a Bonferroni adjustment should
  be enacted.

- Alpha is set at `alphas`, indicating the desired type I error rate
  should be set per family at .1 (as has been previously established).

- Finally, set independent as `FALSE`. Independent is by default set at
  `TRUE`, indicating that the correction set in “method” should be
  applied to each family individually. As we are running a simple
  effects analysis where we have defined a Factor A family, we need
  independent to be `FALSE` to appropriately control the type I error
  rate at the set PFER (.1).

Note that PsyR infers the family and participating factors for every
original `emmgrid`, and as such there is no need to specify these
features in the
[`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md)
function call.

``` r

all_fx <- c(exp_fx, Ab_fx, interaction_fx)
alphas <- rep(list(2 * .05), times = 3)

output_bf <- psyci(
  model = aov_out, 
  contrast_tables = all_fx, 
  method = "bf", 
  alpha = alphas,
  independent = FALSE
) 
```

| Experience | Therapy | estimate | SE | df1 | df2 | F_value | F_crit | p_adj | lower | upper |
|----|----|----|----|----|----|----|----|----|----|----|
| 3 - \<1yr |  | 5.00 | 1.27 | 1 | 120 | 15.54 | 7.75 | 0.00 | 1.47 | 8.53 |
| 10yrs - 3yrs |  | 2.00 | 1.27 | 1 | 120 | 2.49 | 7.75 | 1.00 | -1.53 | 5.53 |
| 3 - \<1yr | Behavioural | -4.00 | 2.54 | 1 | 120 | 2.49 | 7.75 | 1.00 | -11.06 | 3.06 |
| 10yrs - 3yrs | Behavioural | 2.00 | 2.54 | 1 | 120 | 0.62 | 7.75 | 1.00 | -5.06 | 9.06 |
| 3 - \<1yr | Cognitive | -5.00 | 2.54 | 1 | 120 | 3.89 | 7.75 | 0.82 | -12.06 | 2.06 |
| 10yrs - 3yrs | Cognitive | 7.00 | 2.54 | 1 | 120 | 7.62 | 7.75 | 0.11 | -0.06 | 14.06 |
| 3 - \<1yr | Psychotherapy | 16.00 | 2.54 | 1 | 120 | 39.79 | 7.75 | 0.00 | 8.94 | 23.06 |
| 10yrs - 3yrs | Psychotherapy | -2.00 | 2.54 | 1 | 120 | 0.62 | 7.75 | 1.00 | -9.06 | 5.06 |
| 3 - \<1yr | Group | 13.00 | 2.54 | 1 | 120 | 26.27 | 7.75 | 0.00 | 5.94 | 20.06 |
| 10yrs - 3yrs | Group | 1.00 | 2.54 | 1 | 120 | 0.16 | 7.75 | 1.00 | -6.06 | 8.06 |
| 3 - \<1yr | Directive - Talking | -19.00 | 2.54 | 1 | 120 | 56.11 | 7.75 | 0.00 | -26.06 | -11.94 |
| 10yrs - 3yrs | Directive - Talking | 5.00 | 2.54 | 1 | 120 | 3.89 | 7.75 | 0.82 | -2.06 | 12.06 |
| 3 - \<1yr | Beh - Cog | 1.00 | 3.59 | 1 | 120 | 0.08 | 7.75 | 1.00 | -8.98 | 10.98 |
| 10yrs - 3yrs | Beh - Cog | -5.00 | 3.59 | 1 | 120 | 1.94 | 7.75 | 1.00 | -14.98 | 4.98 |
| 3 - \<1yr | Psych - Group | 3.00 | 3.59 | 1 | 120 | 0.70 | 7.75 | 1.00 | -6.98 | 12.98 |
| 10yrs - 3yrs | Psych - Group | -3.00 | 3.59 | 1 | 120 | 0.70 | 7.75 | 1.00 | -12.98 | 6.98 |

### Post-Hoc Analysis with a Scheffé adjustment

We will now demonstrate how to conduct a post-hoc analysis including
simple effects contrasts using the Scheffé method. This method will
follow the same steps as a planned analysis, with three exceptions.

- First, “alphas” must be redefined, where $`⍺ = 1 - (1 - ⍺)^m`$ and
  $`m = 2`$ (as there are two standard factorial families contained
  within the non-standard simple effects family we are analysing). Thus,
  ⍺ is set at .025 per family.

- Second, we must calculate $`ν_1`$ and store it within the `nu1`
  object. Here, $`ν_1 = K(J-1)`$, so we will run code which captures the
  number of unique levels of K (Therapy; K = 4) and of J - 1
  (Experience; J = 3 ∴ J - 1 = 2). Thus, $`ν_1 = 8`$.

- Finally, “method” must be set as post-hoc.

``` r

alphas <- rep(list(1 - (1 - 0.05)^2), times = 3)
nu1 <- length(unique(levels(experience$Therapy))) * 
  (length(unique(levels(experience$Experience))) - 1)

output_ph <- psyci(
  model = aov_out, 
  contrast_tables = all_fx, 
  method = "ph", 
  alpha = alphas,
  independent = FALSE, 
  nu1 = nu1
) 
```

| Experience | Therapy | estimate | SE | df1 | df2 | F_value | F_crit | p_adj | lower | upper |
|----|----|----|----|----|----|----|----|----|----|----|
| 3 - \<1yr |  | 5.00 | 1.27 | 1 | 120 | 15.54 | 13.86 | 0.06 | 0.28 | 9.72 |
| 10yrs - 3yrs |  | 2.00 | 1.27 | 1 | 120 | 2.49 | 13.86 | 0.96 | -2.72 | 6.72 |
| 3 - \<1yr | Behavioural | -4.00 | 2.54 | 1 | 120 | 2.49 | 13.86 | 0.96 | -13.44 | 5.44 |
| 10yrs - 3yrs | Behavioural | 2.00 | 2.54 | 1 | 120 | 0.62 | 13.86 | 1.00 | -7.44 | 11.44 |
| 3 - \<1yr | Cognitive | -5.00 | 2.54 | 1 | 120 | 3.89 | 13.86 | 0.86 | -14.44 | 4.44 |
| 10yrs - 3yrs | Cognitive | 7.00 | 2.54 | 1 | 120 | 7.62 | 13.86 | 0.48 | -2.44 | 16.44 |
| 3 - \<1yr | Psychotherapy | 16.00 | 2.54 | 1 | 120 | 39.79 | 13.86 | 0.00 | 6.56 | 25.44 |
| 10yrs - 3yrs | Psychotherapy | -2.00 | 2.54 | 1 | 120 | 0.62 | 13.86 | 1.00 | -11.44 | 7.44 |
| 3 - \<1yr | Group | 13.00 | 2.54 | 1 | 120 | 26.27 | 13.86 | 0.00 | 3.56 | 22.44 |
| 10yrs - 3yrs | Group | 1.00 | 2.54 | 1 | 120 | 0.16 | 13.86 | 1.00 | -8.44 | 10.44 |
| 3 - \<1yr | Directive - Talking | -19.00 | 2.54 | 1 | 120 | 56.11 | 13.86 | 0.00 | -28.44 | -9.56 |
| 10yrs - 3yrs | Directive - Talking | 5.00 | 2.54 | 1 | 120 | 3.89 | 13.86 | 0.86 | -4.44 | 14.44 |
| 3 - \<1yr | Beh - Cog | 1.00 | 3.59 | 1 | 120 | 0.08 | 13.86 | 1.00 | -12.36 | 14.36 |
| 10yrs - 3yrs | Beh - Cog | -5.00 | 3.59 | 1 | 120 | 1.94 | 13.86 | 0.98 | -18.36 | 8.36 |
| 3 - \<1yr | Psych - Group | 3.00 | 3.59 | 1 | 120 | 0.70 | 13.86 | 1.00 | -10.36 | 16.36 |
| 10yrs - 3yrs | Psych - Group | -3.00 | 3.59 | 1 | 120 | 0.70 | 13.86 | 1.00 | -16.36 | 10.36 |

### Standard Analysis with Independent Families

Finally, we will demonstrate a planned standard analysis with one
independent family.

To conduct this analysis, we must first obtain statistical output
pertaining to the main effects contrasts for Factor B: Therapy. To do
so, create `emms_therapy` and call
[`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html),
placing `aov_out` in the “model” argument and the `Therapy` column in
the “Specs” argument. This will generate the row means for each type of
therapy.

``` r

emms_therapy <- emmeans(
  object = aov_out, 
  specs = c("Therapy")
)
```

| Therapy       | emmean |
|---------------|--------|
| Behavioural   | 15.00  |
| Cognitive     | 16.00  |
| Psychotherapy | 21.00  |
| Group         | 24.00  |

Next, create `therapy_fx` by calling
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html).
Place our newly made `emms_therapy` in the “Object” argument and
`therapy_contrasts` in the “Method” argument. Thus, `therapy_fx` will
contain the results of statistical tests for each of our B main effects
contrasts.

``` r

therapy_fx <- contrast(
  object = emms_therapy, 
  method = therapy_contrasts
)
```

| contrast            | estimate | SE   | df     |
|---------------------|----------|------|--------|
| Directive - Talking | -7.00    | 1.04 | 120.00 |
| Beh - Cog           | -1.00    | 1.46 | 120.00 |
| Psych - Group       | -3.00    | 1.46 | 120.00 |

Finally, let’s use PsyR to generate SCIs for each of our contrasts. To
do so, we must first create `stndrd_fx` which will contain a list of our
main effects for factor A and B as well as their interactions. Next,
call
[`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md),
setting the following:

- The model is set as the previously made `aov_out` object, where the
  model must be made using the afex package (and of class afex_aov).

- The contrast_tables argument is set as the previously made `all_fx`
  list.

- The method is set as “bf” to indicate a Bonferroni adjustment should
  be enacted.

``` r

stndrd_fx <- list(exp_fx, therapy_fx, interaction_fx)

output_ind <- psyci(
  model = aov_out, 
  contrast_tables = stndrd_fx, 
  method = "bf"
) 
```

| Experience | Therapy | estimate | SE | df1 | df2 | F_value | F_crit | p_adj | lower | upper |
|----|----|----|----|----|----|----|----|----|----|----|
| 3 - \<1yr |  | 5.00 | 1.27 | 1 | 120 | 15.54 | 5.15 | 0.00 | 2.12 | 7.88 |
| 10yrs - 3yrs |  | 2.00 | 1.27 | 1 | 120 | 2.49 | 5.15 | 0.23 | -0.88 | 4.88 |
|  | Directive - Talking | -7.00 | 1.04 | 1 | 120 | 45.70 | 5.90 | 0.00 | -9.51 | -4.49 |
|  | Beh - Cog | -1.00 | 1.46 | 1 | 120 | 0.47 | 5.90 | 1.00 | -4.56 | 2.56 |
|  | Psych - Group | -3.00 | 1.46 | 1 | 120 | 4.20 | 5.90 | 0.13 | -6.56 | 0.56 |
| 3 - \<1yr | Directive - Talking | -19.00 | 2.54 | 1 | 120 | 56.11 | 7.20 | 0.00 | -25.80 | -12.20 |
| 10yrs - 3yrs | Directive - Talking | 5.00 | 2.54 | 1 | 120 | 3.89 | 7.20 | 0.31 | -1.80 | 11.80 |
| 3 - \<1yr | Beh - Cog | 1.00 | 3.59 | 1 | 120 | 0.08 | 7.20 | 1.00 | -8.62 | 10.62 |
| 10yrs - 3yrs | Beh - Cog | -5.00 | 3.59 | 1 | 120 | 1.94 | 7.20 | 1.00 | -14.62 | 4.62 |
| 3 - \<1yr | Psych - Group | 3.00 | 3.59 | 1 | 120 | 0.70 | 7.20 | 1.00 | -6.62 | 12.62 |
| 10yrs - 3yrs | Psych - Group | -3.00 | 3.59 | 1 | 120 | 0.70 | 7.20 | 1.00 | -12.62 | 6.62 |

## The Interpretation

Simple Effects Contrasts are of most use in helping understand what is
driving an interaction effect. To demonstrate this, let’s examine the
interaction between **3yrs - \<1yr × Directive - Talking**, as well as
its constituent simple effects contrasts.

The difference between three and less than 1 year of therapist
experience results in a between 11.94 and 26.06 more therapy outcome
points in Talking as compared to Directive therapies. To understand what
is driving this interaction, we may partition it into its constituent
simple effects contrasts: **3yrs - \<1yr × Talking** and **3yrs - \<1yr
× Directive**. From these, and with reference to an a priori analysis,
we learn the following:

- **3yrs - \<1yr × Talking:** As compared to patients of therapists with
  less than 1 year of experience, patients of therapists with 3 years of
  experience have greater therapy outcome scores on both Psychotherapy
  (8.94, 23.06) and on Group therapy (5.94, 20.06).

- **3yrs - \<1yr × Directive:** When administering Directive therapies,
  therapists with 3 years of experience, as compared to those with \< 1
  year of experience, may or may not lead to patients scoring higher on
  the therapy outcome measure. This applies to both Behavioural (-11.06,
  3.06) and Cognitive (-12.06, 2.06) therapies.

Further, by examining the overlap (or lack thereof) between the simple
effects confidence intervals, one can make stronger inferences regarding
differences at the population level. For example, the SCIs of the simple
effects of Talking therapies at 3yrs - \< 1yr do not overlap with those
of Directive therapies, implying that the population value for 3yrs - \<
1yr is different for Talking and Directive therapies. However, when
comparing within Talking or Directive therapies, the simple effects SCIs
overlap, suggesting that at the population level these therapies lead to
the same therapy outcome impacts per level of therapist experience
(3yrs - \< 1yr).

------------------------------------------------------------------------

![](../reference/figures/logo.png)

------------------------------------------------------------------------
