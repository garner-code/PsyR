# Using PsyR to Rescale Contrasts

The following is a vignette to demonstrate how to use
[`PsyR::rescale_contrasts()`](https://psyr-project.github.io/PsyR/reference/rescale_contrasts.md)
to scale contrasts into either mean difference, integer, or three-factor
product interaction scaling. A contrast compares two groups using
weighted vector coefficients, where the sum of coefficients must be 0.
Scaling a contrast changes the overall weight of the vector coefficients
while maintaining the relative weight of coefficients across the vector.
For example, `(.5, .5, -1)` and `(1, 1, -2)` contain differently
weighted coefficients, but the relative weighting of coefficients within
each of the contrasts is the same. Scaling a contrast correctly is
important so as to produce sample estimates ($`\widehat{\psi}`$) and
sample standard errors (SEs) of appropriate magnitude, and consequently
to construct appropriate Simultaneous Confidence Intervals (SCIs).

- A contrast in **mean difference scaling** requires that all positive
  coefficients sum to 1 and that all negative coefficients sum to -1.
  This is used when comparing between two subsets of averaged means.

- A contrast in **integer scaling** (sometimes referred to as
  interaction scaling) is one in which the smallest absolute value of a
  coefficient is 1. Integer scaling is appropriate when assessing two
  factor interactions.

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

To demonstrate the importance of appropriate contrast scaling, we need
some data to play around with. Here we will use the `distraction`
dataframe, which contains the results of a (3 x 3) within-subjects
factorial design. *N* = 10 participants were asked to respond within a
period of time to the presentation of a target stimulus viewed under
three levels of auditory distraction (low, medium, high) and three
levels of visual distraction (none, dissimilar, similar). The dependent
variable is the number of trials upon which participants responded
within the required time period to the target stimulus, with a higher
score indicating better performance.

Let’s quickly tidy up the data, such that the auditory distraction
factor is ordered Low, Medium, High, and that the visual distraction
factor is ordered None, Dissimilar, Similar.

``` r

distraction <- distraction %>%
  mutate(
    Auditory = fct_relevel(Auditory, 'Low', 'Medium', 'High'),
    Visual = fct_relevel(Visual, 'None', 'Dissimilar', 'Similar'),
    Subject = factor(Subject)
  )
```

Let’s also visualise the data.

![](rescale_contrasts_demo_files/figure-html/vis_data-1.png)

## Preparing To Scale Our Contrasts

Let’s now generate ANOVA output and estimated marginal means pertaining
to the `distraction` dataframe. For a more thorough explanation of this
process, see the “Planned Contrast A-B Within-Subjects Design” vignette.

``` r

afex_options(emmeans_model = "multivariate")

aov_out <- aov_ez(
  id = "Subject",
  dv = "Performance",
  data = distraction,
  within = c("Auditory", "Visual"),
  anova_table = list(correction = "none")
)
```

``` r

emms_aud <- emmeans(
  object = aov_out, 
  specs = c("Auditory")
)

emms_vis <- emmeans(
  object = aov_out, 
  specs = c("Visual")
)

emms_int <- emmeans(
  object = aov_out, 
  specs = c("Auditory", "Visual")
)
```

## The Contrasts

To demonstrate the importance of appropriate scaling, we will create
contrasts which compare the same two means but are differently scaled.
Here, the following contrasts of interest will be defined.

**Auditory Distraction Main Effects Contrasts**

- “LowMed - High” ➞ The difference between the number of completed
  trials averaged across the low and medium auditory distraction
  conditions as compared to the number of completed trials in the high
  auditory distraction condition.

- “Low - Med” ➞ The difference between the average number of completed
  trials when in the low auditory distraction condition as compared to
  the number of completed trials when in the high auditory distraction
  condition.

**Visual Distraction Main Effects Contrasts**

- “None - Some” ➞ The difference between the number of completed trials
  when in the no visual distraction condition as compared to the number
  of completed trials averaged across the dissimilar and similar visual
  distraction conditions.

- “Dissim - Sim” ➞ The difference between the number of completed trials
  when in the dissimilar visual distraction condition as compared to the
  number of completed trials in the similar visual distraction
  condition.

**Mean Difference Scaling**

``` r

aud_md <- list(
  "LowMed - High" = c(0.5, 0.5, -1),
  "Low - Med" = c(1, -1, 0)
)

vis_md <- list(
  "None - Some" = c(1, -0.5, -0.5),
  "Dissim - Sim" = c(0, 1, -1)
)
```

**Integer Scaling**

``` r

aud_integer <- list(
  "LowMed - High" = c(1, 1, -2),
  "Low - Med" = c(1, -1, 0)
)

vis_integer <- list(
  "None - Some" = c(2, -1, -1),
  "Dissim - Sim" = c(0, 1, -1)
)
```

**Nonsense Scaling (for demonstration purposes only!)**

``` r

aud_silly <- list(
  "LowMed - High" = c(3, 3, -6),
  "Low - Med" = c(2, -2, 0)
)

vis_silly <- list(
  "None - Some" = c(6, -3, -3),
  "Dissim - Sim" = c(0, 3, -3)
)
```

## When Scaling Goes Wrong

To understand why scaling affects the magnitude of an SCI, it is useful
to understand how the sample value (the estimate) of a contrast is
calculated. The sample value of a contrast, $`\widehat{\psi}`$, is
calculated by summing the products of each coefficient vector and its
respective sample mean. Let’s demonstrate this by calculating
$`\widehat{\psi}`$ for our two auditory main effects contrasts using
each different type of scaling. Under the hood, this is how
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html)
calculates each contrast’s “estimate”.

**Mean Difference Scaling**

``` r

est_LowMed_High_md <- sum(c(0.5, 0.5, -1) * c(13, 12, 8))
est_LowMed_High_md
#> [1] 4.5

est_Low_Med_md <- sum(c(1, -1, 0) * c(13, 12, 8))
est_Low_Med_md
#> [1] 1

aud_md_fx <- contrast(
  object = emms_aud,
  method = aud_md
)
```

| contrast      | estimate | SE   |
|---------------|----------|------|
| LowMed - High | 4.50     | 0.63 |
| Low - Med     | 1.00     | 0.75 |

**Integer Scaling**

``` r

est_LowMed_High_int <- sum(c(1, 1, -2) * c(13, 12, 8))
est_LowMed_High_int
#> [1] 9

est_Low_Med_int <- sum(c(1, -1, 0) * c(13, 12, 8))
est_Low_Med_int
#> [1] 1

aud_integer_fx <- contrast(
  object = emms_aud,
  method = aud_integer
)
```

| contrast      | estimate | SE   |
|---------------|----------|------|
| LowMed - High | 9.00     | 1.27 |
| Low - Med     | 1.00     | 0.75 |

**Nonsense Scaling**

``` r

est_LowMed_High_silly <- sum(c(3, 3, -6) * c(13, 12, 8))
est_LowMed_High_silly
#> [1] 27

est_Low_Med_silly <- sum(c(2, -2, 0) * c(13, 12, 8))
est_Low_Med_silly
#> [1] 2

aud_silly_fx <- contrast(
  object = emms_aud,
  method = aud_silly
)
```

| contrast      | estimate | SE   |
|---------------|----------|------|
| LowMed - High | 27.00    | 3.80 |
| Low - Med     | 2.00     | 1.49 |

To understand why this impacts the magnitude of an SCI, recall that SCIs
are calculated using the following formula:
``` math
\widehat{\psi} ± CC · SE(\widehat{\psi})
```
As such, $`\widehat{\psi}`$ and $`\text{SE}(\widehat{\psi})`$, both of
which vary with scaling, directly impact the magnitude of an SCI.

## Using `PsyR::rescale_contrasts()`

To easily rescale contrasts (so as to avoid creating sample estimates,
SEs, and SCIs of improper magnitude), PsyR provides the
[`rescale_contrasts()`](https://psyr-project.github.io/PsyR/reference/rescale_contrasts.md)
function. This takes in a
[`base::list()`](https://rdrr.io/r/base/list.html) of contrasts, a
string to indicate the desired scaling mode, and an integer (where 0
indicates mean difference scaling, 1 indicates interaction scaling, and
2 indicates a three-factor product interaction). Let’s use it to rescale
our nonsense contrasts.

``` r

aud_scaled <- rescale_contrasts(
  contrasts = aud_silly, 
  mode = "mean_difference", 
  interaction_order = 0
)
aud_scaled
#> $`LowMed - High`
#> [1]  0.5  0.5 -1.0
#> 
#> $`Low - Med`
#> [1]  1 -1  0

vis_scaled <- rescale_contrasts(
  contrasts = vis_silly, 
  mode = "mean_difference", 
  interaction_order = 0
)
vis_scaled
#> $`None - Some`
#> [1]  1.0 -0.5 -0.5
#> 
#> $`Dissim - Sim`
#> [1]  0  1 -1
```

For more information, call the help function:

``` r

?rescale_contrasts()
```

## Comparing SCIs With and Without Appropriate Scaling

The following output demonstrates how the magnitude of SCIs differ
depending upon the scaling of a contrast.

``` r

md_scis <- psyci(
  model = aov_out, 
  contrast_tables = c(aud_md_fx, vis_md_fx, md_int),
  method = "bf"
)
```

| Auditory      | Visual      | estimate | SE   | lower | upper |
|---------------|-------------|----------|------|-------|-------|
| LowMed - High |             | 4.50     | 0.63 | 2.80  | 6.20  |
|               | None - Some | 4.50     | 0.51 | 3.12  | 5.88  |
| LowMed - High | None - Some | -4.50    | 0.95 | -7.45 | -1.55 |

``` r

integer_scis <- psyci(
  model = aov_out, 
  contrast_tables = c(aud_integer_fx, vis_integer_fx, integer_int),
  method = "bf"
)
```

| Auditory      | Visual      | estimate | SE   | lower  | upper |
|---------------|-------------|----------|------|--------|-------|
| LowMed - High |             | 9.00     | 1.27 | 5.60   | 12.40 |
|               | None - Some | 9.00     | 1.02 | 6.25   | 11.75 |
| LowMed - High | None - Some | -18.00   | 3.79 | -29.80 | -6.20 |

``` r

silly_scis <- psyci(
  model = aov_out, 
  contrast_tables = c(aud_silly_fx, vis_silly_fx, silly_int),
  method = "bf"
)
```

| Auditory      | Visual      | estimate | SE    | lower   | upper  |
|---------------|-------------|----------|-------|---------|--------|
| LowMed - High |             | 27.00    | 3.80  | 16.80   | 37.20  |
|               | None - Some | 27.00    | 3.07  | 18.75   | 35.25  |
| LowMed - High | None - Some | -162.00  | 34.13 | -268.16 | -55.84 |

## Rescaling for a (3 x 3) x 2 design

In a three factor design it can be necessary to scale
product-interaction contrasts in a manner other than mean-difference or
integer scaling. Suppose that in the current example, a follow-up study
was conducted where in addition to assessing the impact of auditory and
visual distractors, participants were randomly assigned to one of two
levels of a between-subjects drug intervention. Here, one group were
given Drug X, and the other group were given a placebo control. The data
look as follows.

![](rescale_contrasts_demo_files/figure-html/vis_drug-1.png)

Suppose the following main effects contrasts were defined.

``` r

aud_md <- list(
  "LowMed - High" = c(0.5, 0.5, -1)
)

vis_md <- list(
  "None - Some" = c(1, -0.5, -0.5)
)

drug_md <- list(
  "X - Placebo" = c(1, -1)
)
```

Such that the resulting product interaction contrast was as follows:

``` r

drug_int <- list(
  "drug_int" = c(0.5, -0.25, -0.25, 0.5, -0.25, -0.25, -1, 0.5, 0.5, -0.5, 
                 0.25, 0.25, -0.5, 0.25, 0.25, 1, -0.5, -0.5)
)
```

However, a product interaction contrast in a three factor design
requires different scaling so as to produce accurate SCIs. Let’s rescale
this contrast using
[`rescale_contrasts()`](https://psyr-project.github.io/PsyR/reference/rescale_contrasts.md).

``` r

drug_scaled <- rescale_contrasts(
  contrasts = drug_int,
  mode = "interaction",
  interaction_order = 2 #2 indicates we want to scale for a three-factor interaction
)

names(drug_scaled)[names(drug_scaled) == "drug_int"] <- "drug_scaled"
drug_scaled
#> $drug_scaled
#>  [1]  0.50 -0.25 -0.25  0.50 -0.25 -0.25 -1.00  0.50  0.50 -0.50  0.25  0.25
#> [13] -0.50  0.25  0.25  1.00 -0.50 -0.50
```

------------------------------------------------------------------------

![](../reference/figures/logo.png)

------------------------------------------------------------------------
