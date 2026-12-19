# Planned Contrast A-B Within-Subjects Design

The following is a vignette to demonstrate a planned contrast analysis
of a factorial within- x within-subjects design using a multivariate
model (Bird 2004). Specifically, this vignette highlights how one may
use PsyR to create Simultaneous Confidence Intervals (SCIs) which allow
a researcher to better understand the magnitude and directionality of an
effect captured by any given contrast.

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

The `distraction` dataframe contains the results of a (3 x 3)
within-subjects factorial design. Here, *N* = 10 participants were asked
to respond within a period of time to the presentation of a target
stimulus viewed under three levels of auditory distraction (low, medium,
high) and three levels of visual distraction (none, dissimilar,
similar). The dependent variable is the number of trials upon which
participants responded within the required time period to the target
stimulus, with a higher score indicating better performance.

Let’s load the data, then call the
[`head()`](https://rdrr.io/r/utils/head.html) function to print the
first 5 rows.

``` r

data(distraction)
head(distraction, 5)
#> # A tibble: 5 × 4
#>   Subject Auditory Visual Performance
#>     <dbl> <chr>    <chr>        <dbl>
#> 1       1 Low      None             9
#> 2       2 Low      None            11
#> 3       3 Low      None            13
#> 4       4 Low      None            11
#> 5       5 Low      None            14
```

To learn more about the `distraction` dataframe, call the help function
using [`?df`](https://rdrr.io/r/stats/Fdist.html).

``` r

?distraction
```

Also, let’s tidy up the data, labelling the levels of our
within-subjects factors for greater clarity.

``` r

distraction <- distraction %>%
  mutate(
    Auditory = fct_relevel(Auditory, 'Low', 'Medium', 'High'),
    Visual = fct_relevel(Visual, 'None', 'Dissimilar', 'Similar'),
    Subject = factor(Subject)
  )
```

Next, let’s visualise our data. Doing so allows one to more intuitively
understand its layout.

``` r

distraction %>% 
  ggplot(aes(x = Auditory, y = Performance, colour = Visual, fill = Visual, shape = Visual)) +
  stat_summary(fun = mean, geom = "point", size = 3, aes(group = Visual)) +
  stat_summary(fun = mean, geom = "line", aes(group = Visual)) +
  scale_shape_manual(values = c(21:24)) +
  ylim(0, 19) +
  theme_classic(base_size = 14) +
  theme(legend.position = c(.15, .3))
```

![](planned-contrast_A-B-within-subjects-design_files/figure-html/plotdata-1.png)

## The Analysis

Let’s now begin laying the foundation for the eventual creation of SCIs
pertaining to our contrasts of interest. First, let’s generate and store
ANOVA output. To do so, create the object `aov_out`, within which we
will store the output of an
[`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html) call.
Place the `Subject` column in the “ID” argument, `Performance` as the
dependent variable, `distraction` as the dataframe, and `Auditory` and
`Visual` as the within-subjects factors. Let’s also tell “anova_table”
to not enact any corrections. Note that the generation and storage of
[`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html) output in
this specific manner is essential for downstream compatibility with
functions in the `emmeans` package, and for eventual generation of SCIs
with PsyR.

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

Time to define our contrasts!

Given this is a planned analysis, contrasts must be defined prior to
viewing the data. In this example, the following contrasts were chosen
for analysis:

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

``` r

aud_contrasts <- list(
  "LowMed - High" = c(0.5, 0.5, -1),
  "Low - Med" = c(1, -1, 0)
)

vis_contrasts <- list(
  "None - Some" = c(1, -0.5, -0.5),
  "Dissim - Sim" = c(0, 1, -1)
)
```

Let’s now generate and store the the row means for the levels of the
auditory-distraction factor (collapsed across all levels of
visual-distraction). To do so, create the `emms_aud` object. Then, call
[`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html)
and place `aov_out` in the “Object” argument and the `Auditory` column
in the “Specs” argument. Note that the displayed output, both here and
throughout the remainder of this vignette, will be curated such that
only correct and relevant output is shown.

``` r

emms_aud <- emmeans(
  object = aov_out, 
  specs = c("Auditory")
)
```

| Auditory | emmean |
|----------|--------|
| Low      | 13.00  |
| Medium   | 12.00  |
| High     | 8.00   |

Next, let’s obtain statistical test output pertaining to these two
contrasts. To do so, create `aud_fx`, then call
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html),
setting `emms_aud` in the “Object” argument and `aud_contrasts` in the
“Method” argument.

``` r

aud_fx <- contrast(
  object = emms_aud, 
  method = aud_contrasts
)
```

| contrast      | estimate | SE   | df   |
|---------------|----------|------|------|
| LowMed - High | 4.50     | 0.63 | 9.00 |
| Low - Med     | 1.00     | 0.75 | 9.00 |

Let’s also follow the same steps regarding the visual-distraction
factor; first we will generate column means for each level of the
visual-distraction factor (collapsed across auditory-distraction), and
then generate statistical output for each visual-distraction main
effect.

``` r

emms_vis <- emmeans(
  object = aov_out, 
  specs = c("Visual")
)

vis_fx <- contrast(
  object = emms_vis, 
  method = vis_contrasts
)
```

| contrast     | estimate | SE   | df   |
|--------------|----------|------|------|
| None - Some  | 4.50     | 0.51 | 9.00 |
| Dissim - Sim | 1.00     | 0.61 | 9.00 |

Next, let’s generate tests of each of our interaction contrasts. Note
that our interaction contrasts are necessarily the products of our
auditory- and visual-distraction main effects contrasts, such that there
are 4 interaction contrasts. These will be stored within `int_fx`. Also
note that `emms_int` will not generate marginal means, but rather
generate cell means for each of the 9 possible cells in the (3 x 3)
design.

``` r

emms_int <- emmeans(
  object = aov_out, 
  specs = c("Auditory", "Visual")
)

int_fx <- contrast(
  object = emms_int, 
  interaction = list(aud_contrasts, vis_contrasts)
)
```

| Auditory      | Visual       | estimate | SE   | df   |
|---------------|--------------|----------|------|------|
| LowMed - High | None - Some  | -4.50    | 0.95 | 9.00 |
| Low - Med     | None - Some  | -3.00    | 1.32 | 9.00 |
| LowMed - High | Dissim - Sim | 3.00     | 0.92 | 9.00 |
| Low - Med     | Dissim - Sim | -2.00    | 1.81 | 9.00 |

Finally, let’s call
[`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md)
to generate our SCIs. Within
[`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md),
specify the following:

- The model is the previously made `aov_out` object, where the model
  must be made using the afex package (and of class afex_aov).

- The contrast_tables argument is set to take in a list statistical
  output pertaining to our audio and visual main effects contrasts as
  well as our interaction effects.

- The method is set as “bf” to indicate a Bonferroni adjustment should
  be enacted.

Note that PsyR infers the family and participating factors for every
original `emmGrid`, and as such there is no need to specify these
features in the
[`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md)
function call.

``` r

output <- psyci(
  model = aov_out, 
  contrast_tables = list(aud_fx, vis_fx, int_fx), 
  method = "bf"
) 
```

| Auditory      | Visual       | estimate | SE   | df1 | df2 | F_value | F_crit | p_adj | lower | upper |
|---------------|--------------|----------|------|-----|-----|---------|--------|-------|-------|-------|
| LowMed - High |              | 4.50     | 0.63 | 1   | 9   | 50.47   | 7.21   | 0.00  | 2.80  | 6.20  |
| Low - Med     |              | 1.00     | 0.75 | 1   | 9   | 1.79    | 7.21   | 0.43  | -1.01 | 3.01  |
|               | None - Some  | 4.50     | 0.51 | 1   | 9   | 77.19   | 7.21   | 0.00  | 3.12  | 5.88  |
|               | Dissim - Sim | 1.00     | 0.61 | 1   | 9   | 2.65    | 7.21   | 0.28  | -0.65 | 2.65  |
| LowMed - High | None - Some  | -4.50    | 0.95 | 1   | 9   | 22.53   | 9.68   | 0.00  | -7.45 | -1.55 |
| Low - Med     | None - Some  | -3.00    | 1.32 | 1   | 9   | 5.18    | 9.68   | 0.20  | -7.10 | 1.10  |
| LowMed - High | Dissim - Sim | 3.00     | 0.92 | 1   | 9   | 10.59   | 9.68   | 0.04  | 0.13  | 5.87  |
| Low - Med     | Dissim - Sim | -2.00    | 1.81 | 1   | 9   | 1.22    | 9.68   | 1.00  | -7.62 | 3.62  |

As the chosen A and B contrasts are orthogonal, it is also valid to
conduct an analysis controlling the type I error rate at the Per
Contrast Error Rate (PCER). To do so, follow the same steps as in the
planned analysis, but set “method” as `"ind"`.

``` r

output_ind <- psyci(
  model = aov_out, 
  contrast_tables = c(aud_fx, vis_fx, int_fx),
  method = "ind"
)
```

| Auditory      | Visual       | estimate | SE   | df1 | df2 | F_value | F_crit | p_adj | lower | upper |
|---------------|--------------|----------|------|-----|-----|---------|--------|-------|-------|-------|
| LowMed - High |              | 4.50     | 0.63 | 1   | 9   | 50.47   | 5.12   | 0.00  | 3.07  | 5.93  |
| Low - Med     |              | 1.00     | 0.75 | 1   | 9   | 1.79    | 5.12   | 0.21  | -0.69 | 2.69  |
|               | None - Some  | 4.50     | 0.51 | 1   | 9   | 77.19   | 5.12   | 0.00  | 3.34  | 5.66  |
|               | Dissim - Sim | 1.00     | 0.61 | 1   | 9   | 2.65    | 5.12   | 0.14  | -0.39 | 2.39  |
| LowMed - High | None - Some  | -4.50    | 0.95 | 1   | 9   | 22.53   | 5.12   | 0.00  | -6.64 | -2.36 |
| Low - Med     | None - Some  | -3.00    | 1.32 | 1   | 9   | 5.18    | 5.12   | 0.05  | -5.98 | -0.02 |
| LowMed - High | Dissim - Sim | 3.00     | 0.92 | 1   | 9   | 10.59   | 5.12   | 0.01  | 0.91  | 5.09  |
| Low - Med     | Dissim - Sim | -2.00    | 1.81 | 1   | 9   | 1.22    | 5.12   | 0.30  | -6.09 | 2.09  |

## The Interpretation

By using PsyR to generate SCIs, one can understand the effect captured
by a contrast with respect to the magnitude and directionality of the
effect. For example, and with reference to the output generated when
controlling the FWER with a Bonferroni adjustment, an interpretation of
the interaction contrasts may look as follows.

- Exposure to some level of visual distraction (dissimilar or similar)
  as compared to no visual distraction resulted in between 1.55 and 7.45
  fewer trial completions when in the high auditory distraction
  condition as compared to the average of the medium or low auditory
  distraction conditions. However, there was not a significant
  difference between the low and medium auditory distraction conditions
  (-7.10, 1.10).

- Exposure to a dissimilar visual distractor, as compared to a similar
  visual distractor, resulted in between 0.13 and 5.87 more trial
  completions when in the high auditory distraction condition as
  compared to the average of the medium or low auditory distraction
  conditions. However, there was not a significant difference between
  the low and medium auditory distractions conditions (-7.62, 3.62).

------------------------------------------------------------------------

![](../reference/figures/logo.png)

------------------------------------------------------------------------

Bird, Kevin. 2004. *Analysis of Variance via Confidence Intervals*.
<https://doi.org/10.4135/9781849208598>.
