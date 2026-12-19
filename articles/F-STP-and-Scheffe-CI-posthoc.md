# F-STP and Scheffé SCIs Posthoc

The following is a vignette to help understand how to use PsyR to
conduct a post-hoc analysis of single-factor between-subjects data. To
do so, we will conduct an ANOVA-F Simultaneous Test Procedure (STP)
using a Scheffé method. We will then use PsyR to generate Simultaneous
Confidence Intervals (SCIs) for each of our contrasts of interest, as
outlined in Bird (2004).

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

The `fatigue` dataframe contains the results of a between-subjects
experiment examining the impact of driver fatigue on driving errors,
where a higher score is indicative of poorer performance. Participants
were randomly assigned to one of 4 levels of driver fatigue: Alert,
Mild, Moderate, and Extreme.

Let’s load the data, then call the
[`head()`](https://rdrr.io/r/utils/head.html) function to print the
first 5 rows.

``` r

data(fatigue)
head(fatigue, 5)
#>   Group Errors id
#> 1     1      5  1
#> 2     1      4  2
#> 3     1      4  3
#> 4     1      1  4
#> 5     1      7  5
```

To learn more about the `fatigue` dataframe, call the help function
using [`?df`](https://rdrr.io/r/stats/Fdist.html).

``` r

?fatigue
```

Also, let’s tidy up the data, labelling the levels of our independent
variable for greater clarity.

``` r

fatigue <- fatigue %>%
  mutate(
    Group = factor(
      Group,
      levels = c(1, 2, 3, 4),
      labels = c("Alert", "Mild", "Moderate", "Extreme")
    )
  )
```

Next, let’s visualise our data. Doing so allows us to more intuitively
understand its layout.

``` r

fatigue %>%
  ggplot(aes(x = Group, y = Errors, fill = Group)) +
  geom_boxplot() +
  theme_classic(base_size = 14) +
  theme(legend.position = "none")
```

![](F-STP-and-Scheffe-CI-posthoc_files/figure-html/plot_means-1.png)

## The Analysis

Here we will conduct an overall ANOVA-F test. If this returns a
significant result (where F \> F_(c)), we shall follow this up by
constructing contrasts of interest, and then simultaneously testing said
contrasts.

To generate and store this ANOVA-F test, let’s do the following. Create
the `aov_out` object, and then call
[`afex::aov_ez`](https://rdrr.io/pkg/afex/man/aov_car.html). Place `id`
in the “id” argument, `Errors` in the “dv” argument, the `fatigue`
dataframe in the “data” argument, and our between-subjects factor
`Group` in the “between” argument. Let’s also tell “anova_table” to not
enact any corrections. Note that the generation and storage of
[`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html) output in
this specific manner is essential for downstream compatibility with
functions in the `emmeans` package, and for eventual generation of SCIs
with PsyR.

``` r

aov_out <- aov_ez(
  id = "id",
  dv = "Errors",
  data = fatigue,
  between = "Group",
  anova_table = list(correction = "none")
)
```

| Effect | df    | MSE  | F            | p.value |
|--------|-------|------|--------------|---------|
| Group  | 3, 40 | 9.45 | 26.77 \*\*\* | \<.001  |

Having established that our overall ANOVA-F test is significant (as
$`p`$ \< .05, indicating that F \> F_(c)), it is valid and worthwhile to
continue with our analysis. Thus, let’s generate and store group means
for each level of the driver fatigue factor. To do so, create `emms` and
call
[`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html).
Place `aov_out` in the “Object” argument and the independent variable
`Group` in the “Specs” argument. Note that the displayed output, both
here and throughout the remainder of this vignette, will be curated such
that only correct and relevant output is shown.

``` r

emms <- emmeans(
  object = aov_out, 
  specs = "Group"
  )
```

| Group    | emmean |
|----------|--------|
| Alert    | 4.00   |
| Mild     | 6.00   |
| Moderate | 9.00   |
| Extreme  | 15.00  |

Time to define our contrasts! Here, the following four contrasts are
chosen for analysis.

- “Fatigue - Alert” ➞ The difference between the average number of
  driving errors made under the three fatigued conditions as compared to
  driving errors made when Alert.

- “Extreme - Mod, Mild” ➞ The difference between the average number of
  driving errors made by participants in the Extreme fatigue condition
  as compared to the average of the number of driving errors made in the
  Moderate and Mild fatigue conditions.

- “Low - High” ➞ The difference between the average number of driving
  errors made by participants in the of Alert and Mild fatigue
  conditions versus the average number of driving errors made by
  participants in the Moderate and Extreme fatigue conditions.

- “Alert - Mild” ➞ The difference between the average number of driving
  errors made in the Alert and Mild fatigue conditions.

``` r

between_contrasts = list(
  "Fatigue - Alert" = c(-1, 1/3, 1/3, 1/3),
  "Extreme - Mod, Mild" = c(0, -0.5, -0.5, 1),
  "Low - High" = c(0.5, 0.5, -0.5, -0.5),
  "Alert - Mild" = c(1, -1, 0, 0)
)
```

Let’s now generate and store statistical test output pertaining to each
of our chosen contrasts. To do so, create `btwn_fx` and call
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html).
Place `emms` in the “Object” argument, `between_contrasts` in the
“Method” argument, and tell the function to use the Scheffé method.
Displayed below is a table with only the correct output generated by
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html).

``` r

btwn_fx <- contrast(
  object = emms, 
  method = between_contrasts, 
  adjust = "scheffe"
  )
```

| contrast            | estimate | SE   | df    |
|---------------------|----------|------|-------|
| Fatigue - Alert     | 6.00     | 1.07 | 40.00 |
| Extreme - Mod, Mild | 7.50     | 1.14 | 40.00 |
| Low - High          | -7.00    | 0.93 | 40.00 |
| Alert - Mild        | -2.00    | 1.31 | 40.00 |

We may now use PsyR to generate SCIs and $`p`$ values for each of our
contrast estimates. The creation of SCIs allows a researcher to not only
understand whether a contrast has yielded a significant effect, but also
to understand the directionality and magnitude of that effect. To
generate SCIs with PsyR, let’s use the
[`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md)
function and specify the following:

- The model is the previously made `aov_out` object, where the model
  must be made using the afex package (and of class afex_aov).

- The contrast_tables argument is set as the previously made `btwn_fx`
  object. Of note, if one has multiple contrast tables this argument can
  also take in a list.

- The method is set as “ph”, creating confidence intervals (estimate ±
  SE · cc) using a post-hoc method (Bird 2002).

- legacy_summary is set as “TRUE”. While setting this argument to TRUE
  is not necessary for the analysis to run, it can be useful when trying
  to understand how PsyR calculates statistical output. Setting this
  argument to “TRUE” will output a summary table containing each
  contrasts’ sum of squares, degrees of freedom, mean squares error, F
  statistic, relevant F_(c), and adjusted $`p`$ value.

Note that PsyR infers the family and participating factors for every
original `emmGrid`, and as such there is no need to specify these
features in the
[`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md)
function call.

``` r

contrasts_w_cis <- psyci(
  model = aov_out,
  contrast_tables = list(btwn_fx),
  method = "ph",
  legacy_summary = TRUE
)
```

**Summary Table**

| Label               | Source | SS     | df    | MS     | F     | F_crit | p_adj |
|---------------------|--------|--------|-------|--------|-------|--------|-------|
| Fatigue - Alert     | B1     | 297.00 | 1.00  | 297.00 | 31.43 | 8.52   | 0.000 |
| Extreme - Mod, Mild | B2     | 412.50 | 1.00  | 412.50 | 43.65 | 8.52   | 0.000 |
| Low - High          | B3     | 539.00 | 1.00  | 539.00 | 57.04 | 8.52   | 0.000 |
| Alert - Mild        | B4     | 22.00  | 1.00  | 22.00  | 2.33  | 8.52   | 0.514 |
|                     | Error  | 378.00 | 40.00 | 9.45   |       |        |       |

**PsyR SCI Output**

| contrast            | estimate | SE   | df1 | df2 | F_value | F_crit | p_adj | lower | upper |
|---------------------|----------|------|-----|-----|---------|--------|-------|-------|-------|
| Fatigue - Alert     | 6.00     | 1.07 | 1   | 40  | 31.43   | 8.52   | 0.00  | 2.88  | 9.12  |
| Extreme - Mod, Mild | 7.50     | 1.14 | 1   | 40  | 43.65   | 8.52   | 0.00  | 4.19  | 10.81 |
| Low - High          | -7.00    | 0.93 | 1   | 40  | 57.04   | 8.52   | 0.00  | -9.70 | -4.30 |
| Alert - Mild        | -2.00    | 1.31 | 1   | 40  | 2.33    | 8.52   | 0.51  | -5.83 | 1.83  |

## The Interpretation

In creating SCIs, we gain insight into the results which exceeds that of
a traditional approach using only hypothesis testing. For example, a
basic interpretation of our results may be as follows:

The “Fatigue - Alert”, “Extreme - Mod, Mild”, and “Low - High” contrasts
capture significant effects. Compared to Alert drivers, drivers with any
level of fatigue made made at least 2.88 driving errors and possibly as
many as 9.12 errors. Drivers with Extreme fatigue made at least 4.19 and
at most 10.81 more driving errors as compared to the average of driver
errors made in the Moderate and Mild fatigue conditions. Drivers with
Low fatigue (the average of Alert and Mild conditions) made at least
4.30 and at most 9.70 fewer errors than those with High fatigue (the
average of Moderate and Extreme conditions). However, the “Alert - Mild”
contrast does not capture a significant effect. Here the confidence
interval suggests that, on average, alert drivers may make more driving
errors, fewer driving errors or the same number of driving errors as
drivers with mild fatigue.

------------------------------------------------------------------------

![](../reference/figures/logo.png)

------------------------------------------------------------------------

Bird, Kevin. 2004. *Analysis of Variance via Confidence Intervals*.
<https://doi.org/10.4135/9781849208598>.

Bird, Kevin D. 2002. “Confidence Intervals for Effect Sizes in Analysis
of Variance.” *Educational and Psychological Measurement* 62 (2):
197–226. <https://doi.org/10.1177/0013164402062002001>.
