# Planned Contrasts Analysis for Between- x Within-Subjects Designs

The following is a vignette to demonstrate a planned contrast analysis
of a between- x within-subjects design using a multivariate model (Bird
2004). Specifically, this vignette highlights how one may use PsyR to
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

Also, let’s tidy up the data, labelling the levels of our independent
variables for greater clarity.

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
  summarise(Happiness = mean(Happiness)) %>%
  ggplot(aes(x = Time, y = Happiness, group = Group, colour = Group)) +
  geom_point(aes(fill = Group, shape = Group), size = 3) +
  geom_line() + 
  scale_shape_manual(values = c(21:24)) +
  theme_classic(base_size = 14) +
  theme(legend.position = c(.15, .80))
```

![](planned-contrasts_between-within_files/figure-html/plothappiness-1.png)

## The Analysis

Here we will obtain and store the necessary output from which to use
PsyR to generate SCIs.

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
and specify that we want to take in `aov_out` and output based upon
`Group` and `Time`.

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
  patients who received Treatments 1 and 2 and patients who were on the
  waitlist Control.

- “T1 - T2” ➞ The difference between the average happiness scores of
  patients who received Treatment 1 versus those who received Treatment
  2.

``` r

between_contrasts = list(
  "Ts - Ctrl" = c(-1, 0.5, 0.5),
  "T1 - T2" = c(0, 1, -1)
)
```

Now that we have defined our between-subjects main effects contrasts,
let’s obtain the row means for the between-subjects Group factor. To do
so, create `emms_grp` by calling
[`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html),
placing `aov_out` in the “Object” argument and outputting based upon the
between-subjects factor `Group`. Note that the displayed output, both
here and throughout the remainder of this vignette, will be curated such
that only correct and relevant output is shown.

``` r

emms_grp <- emmeans(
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
  object = emms_grp, 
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

- “Post - Pre” ➞ The difference between average happiness scores of
  participants as measured post versus pre-treatment.

- “FU - Post” ➞ The difference between average happiness scores of
  participants as measured at follow-up versus post-treatment.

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

Next, let’s obtain statistical output pertaining to our interaction
contrasts. Note that our interaction contrasts will necessarily be the
product of each combination of our between- and within-subjects main
effects contrasts.

To generate and store this output, create `int_fx` and call
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html).
Place `emms` in the “Object” argument, and place a list of our between-
and within-subjects contrasts in the “Interaction” argument.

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

Finally, let’s call
[`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md)
to generate our SCIs. Within
[`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md),
specify the following:

- The model is the previously made `aov_out` object, where the model
  must be made using the afex package (and of class afex_aov).

- The contrast_tables argument is set to take in a list containing
  statistical output pertaining to each of our main effects and
  interaction contrasts.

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
  contrast_tables = list(btwn_fx, win_fx, int_fx), 
  method = "bf"
) 
```

| Group     | Time       | estimate | SE   | df1 | df2 | F_value | F_crit | p_adj | lower  | upper |
|-----------|------------|----------|------|-----|-----|---------|--------|-------|--------|-------|
| Ts - Ctrl |            | 3.00     | 1.10 | 1   | 12  | 7.47    | 6.55   | 0.04  | 0.19   | 5.81  |
| T1 - T2   |            | -2.00    | 1.27 | 1   | 12  | 2.49    | 6.55   | 0.28  | -5.25  | 1.25  |
|           | Post - Pre | 6.00     | 0.74 | 1   | 12  | 66.12   | 6.55   | 0.00  | 4.11   | 7.89  |
|           | FU - Post  | -3.00    | 0.64 | 1   | 12  | 21.89   | 6.55   | 0.00  | -4.64  | -1.36 |
| Ts - Ctrl | Post - Pre | 6.00     | 1.57 | 1   | 12  | 14.69   | 8.61   | 0.01  | 1.41   | 10.59 |
| T1 - T2   | Post - Pre | 4.00     | 1.81 | 1   | 12  | 4.90    | 8.61   | 0.19  | -1.30  | 9.30  |
| Ts - Ctrl | FU - Post  | -3.00    | 1.36 | 1   | 12  | 4.86    | 8.61   | 0.19  | -6.99  | 0.99  |
| T1 - T2   | FU - Post  | -8.00    | 1.57 | 1   | 12  | 25.95   | 8.61   | 0.00  | -12.61 | -3.39 |

## The Interpretation

Including SCIs in our analysis can strengthen interpretation in that a
researcher may better comment on the directionality and magnitude of an
effect captured by a contrast. To demonstrate this, an interpretation of
the results could look as follows.

**Main Effects**

- Participants who received any treatment, as compared to the waitlist
  control, scored between 0.19 and 5.81 points higher on happiness.
  However, a significant difference between treatments was not detected
  (-5.25, 1.25).

- Participants scored between 4.11 and 7.89 points higher on happiness
  at the post-treatment measure as compared to the pre-treatment
  measure. However their happiness scores were between 1.36 and 4.64
  points lower at follow-up as compared to post-treatment.

**Interactions**

- Participants who received a treatment, as compared to the waitlist
  control, scored between 1.41 and 10.59 points higher on happiness at
  the post-treatment measure as compared to pre-treatment measure.
  However, there is insufficient evidence to conclude that happiness was
  different at follow-up as compared to post treatment (-6.99, 0.99).

- There was insufficient evidence of a significant difference between
  Treatments 1 and 2 at post-treatment as compared to pre-treatment
  (-1.30, 9.30). However, in comparison to Treatment 1, Treatment 2
  resulted in between 3.39 and 12.61 more happiness points at the
  follow-up measure as compared to the post-treatment measure.

------------------------------------------------------------------------

![](../reference/figures/logo.png)

------------------------------------------------------------------------

Bird, Kevin. 2004. *Analysis of Variance via Confidence Intervals*.
<https://doi.org/10.4135/9781849208598>.
