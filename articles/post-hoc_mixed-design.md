# Post-Hoc Mixed Between- x Within-Subjects Design

The following is a vignette to demonstrate how to use PsyR to conduct a
Post-Hoc Analysis of Variance with Simultaneous Confidence Intervals
(SCIs) in a mixed between- x within-subjects design, as in chapter 7 of
Bird (2004). Specifically, PsyR will be used to construct SCIs which
allow a researcher to better understand the directionality and magnitude
of an effect captured by a given contrast.

The method demonstrated in this vignette defines and analyses 3
families. In doing so, contrast F criticals and critical constants are
defined according to their family’s critical value, ensuring that the
Family Wise Error Rate (FWER) is controlled at ⍺. The families are as
follows:

- **Between** - Between-subjects main effect contrasts. SCIs are
  constructed using the Scheffé method.

- **Within** - Within-subjects main effect contrasts. SCIs are
  constructed using a Hotelling’s T² method (Hotelling 1931).

- **Between x Within** - Between- x within-subjects interaction
  contrasts. SCIs are constructed using a Roy’s Greatest Characteristic
  Root (GCR) adjustment (Roy 1957).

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

The `social_anxiety` dataframe contains the results of a 3 x (4)
between-subjects by within-subjects factorial experiment that assessed a
new treatment for social anxiety. Here, N = 90 participants were
randomly allocated to one of three levels of the treatment type factor:
a minimum contact control condition, a standard treatment, or a new
treatment. All participants were then measured on four occasions:
immediately before treatment, immediately after treatment, at a 3 month
follow-up, and at a 6 month follow-up. The dependent variable is a
social anxiety rating, where a lower score is indicative of lower social
anxiety.

Let’s load the data, then call the
[`head()`](https://rdrr.io/r/utils/head.html) function to print the
first 5 rows.

``` r

data(social_anxiety)
head(social_anxiety, 5)
#> # A tibble: 5 × 4
#>   Group Subject Session Score
#>   <int>   <int> <chr>   <int>
#> 1     1       1 Pre        31
#> 2     1       1 Post       26
#> 3     1       1 FU1        25
#> 4     1       1 FU2        31
#> 5     1       2 Pre        44
```

To learn more about the `social_anxiety` dataframe, call the help
function using [`?df`](https://rdrr.io/r/stats/Fdist.html).

``` r

?social_anxiety
```

Also, let’s tidy up the data, labeling the levels of our independent
variables for greater clarity.

``` r

social_anxiety <- social_anxiety %>%
  mutate(
    Session = fct_relevel(
      Session, "Pre", "Post", "FU1", "FU2"
    ),
    Group = factor(Group),
    Group = fct_recode(
      Group,
      "New" = "1",
      "Standard" = "2",
      "MinContact" = "3"
    )
  )
```

Next, let’s visualise our data. Doing so allows us to understand the
overall layout of the data, which (alongside other methods) can be used
to inform which contrasts should be analysed. This is especially
relevant for post-hoc analyses, where we may notice trends and patterns
emerging that could not have been conceptualised a priori.

``` r

social_anxiety %>%
  group_by(Group, Session) %>%
  summarise(
    Score = mean(Score) 
  ) %>% 
  ggplot(aes(x = Session, y = Score, colour = Group, shape = Group)) +
    geom_point() +
    geom_line(aes(group = Group)) +
    theme_classic(base_size = 14) +
    theme(legend.position = c(.15, .20))
```

![](post-hoc_mixed-design_files/figure-html/linegraphit-1.png)

## The Analysis

Here we will conduct three distinct tests of the homogeneity hypothesis
and construct corresponding SCIs per family. The following code builds
towards this approach.

First, let’s call
[`afex::afex_options()`](https://rdrr.io/pkg/afex/man/afex_options.html)
and specify we want a multivariate analysis. Next, let’s create the
object `aov_out` and call
[`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html). Place the
“Subject” column in the “ID” argument, “Score” as our dependent
variable, `social_anxiety` as our dataframe, “Group” as the
between-subjects factor, and “Session” as the within-subjects factor.
Let’s also tell “anova_table” to not enact any corrections. Note that
the generation and storage of
[`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html) output in
this specific manner is essential for downstream compatibility with
functions in the `emmeans` package, and for eventual generation of SCIs
with PsyR.

``` r

afex_options(emmeans_model = "multivariate")

aov_out <- aov_ez(
  id = "Subject", 
  dv = "Score", 
  data = social_anxiety, 
  between = "Group",
  within = "Session",
  anova_table = list(correction = "none")
)
```

Let’s now define and store our between-subjects main effects contrasts.
As this is a post-hoc analysis, these contrasts can be informed by the
observed pattern of sample means. Create the `btwn_contrasts` object,
calling [`base::list()`](https://rdrr.io/r/base/list.html) to define our
between-subjects main effects contrasts, which compare the following:

- “Ts - C” ➞ The difference between social anxiety scores in
  participants who were administered the minimum contact control
  condition versus the average of social anxiety scores in participants
  who were administered either of the two treatment conditions.

- “NT - ST” ➞ The difference between participants’ social anxiety scores
  in when given the New versus Standard treatment.

``` r

btwn_contrasts <- list(
  "Ts - C" = c(0.5, 0.5, -1),
  "NT - ST" = c(1, -1, 0)
) 
```

Let’s now build toward simultaneous test procedure output for each of
these chosen main effects contrasts. Let’s first generate the row means
for each level of our between-subjects factor therapy (collapsed across
all levels of the within-subjects factor). To do so, create the
`emms_btwn` object and call
[`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html),
setting `aov_out` in the “Model” argument and `Group` in the “Specs”
argument. Note that the displayed output, both here and throughout the
remainder of this vignette, will be curated such that only correct and
relevant output is shown.

``` r

emms_btwn <- emmeans(
  object = aov_out, 
  specs = "Group"
)
```

| Group      | emmean |
|------------|--------|
| New        | 27.17  |
| Standard   | 31.70  |
| MinContact | 32.85  |

Next, let’s generate statistical output pertaining to each of our two
between-subjects main effects contrasts. To do so, create the `btwn_fx`
object. Then call
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html),
setting `emms_btwn` in the “Object” argument and our newly defined
`btwn_contrasts` in the “Method” argument.

``` r

btwn_fx <- contrast(
  object = emms_btwn, 
  method = btwn_contrasts
)
```

| contrast | estimate | SE   | df    |
|----------|----------|------|-------|
| Ts - C   | -3.41    | 1.50 | 87.00 |
| NT - ST  | -4.53    | 1.73 | 87.00 |

Let’s now define our within-subjects main effects contrasts. Again, as
this is a post-hoc analysis, these contrasts can be informed by the
pattern of sample means. Create the `win_contrasts` object, calling
[`base::list()`](https://rdrr.io/r/base/list.html) to define our
within-subjects main effects contrasts, which compare the following:

- “Pre - Rest” ➞ The difference between social anxiety scores as
  measured before treatment versus the average of scores after treatment
  administration.

- “Post - FUs” ➞ The difference between social anxiety scores
  immediately after treatment versus the average of scores taken at both
  follow-up measures.

- “FU1 - FU2” ➞ The difference between social anxiety scores measured at
  the 3 and 6 month follow-ups.

``` r

win_contrasts <- list(
  "Pre - Rest" = c(1, -1/3, -1/3, -1/3),
  "Post - FUs" = c(0, 1, -0.5, -0.5),
  "FU1 - FU2" = c(0, 0, 1, -1)
) 
```

Next, let’s generate and store the column means for our within-subjects
factor. To do so, create the `emms_win` object. Then call the
[`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html)
function and specify that we want to take in `aov_out` and output
according to `"Session"`.

``` r

emms_win <- emmeans(
  object = aov_out, 
  specs = "Session"
)
```

| Session | emmean |
|---------|--------|
| Pre     | 33.61  |
| Post    | 26.47  |
| FU1     | 30.12  |
| FU2     | 32.10  |

Let’s now obtain and store statistical output pertaining to each of our
chosen within-subjects main effects contrasts. To do so, create the
`win_fx` object. Then, call
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html),
setting `emms_win` in the “Object” argument and our newly defined
`win_contrasts` in the “Method” argument.

``` r

win_fx <- contrast(
  object = emms_win, 
  method = win_contrasts
)
```

| contrast   | estimate | SE   | df    |
|------------|----------|------|-------|
| Pre - Rest | 4.05     | 0.62 | 87.00 |
| Post - FUs | -4.64    | 0.42 | 87.00 |
| FU1 - FU2  | -1.98    | 0.36 | 87.00 |

Next, let’s generate and store the cell means for each of the 12
possible cells within our design. Create `emms_int`, and then call
[`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html).
Place `aov_out` in the “Object” argument, and tell the function to
output according to both `Group` and `Session`.

``` r

emms_int <- emmeans(
  object = aov_out, 
  specs = c("Group", "Session")
)
```

| Group      | Session | emmean |
|------------|---------|--------|
| New        | Pre     | 32.50  |
| Standard   | Pre     | 34.30  |
| MinContact | Pre     | 34.03  |
| New        | Post    | 22.47  |
| Standard   | Post    | 24.93  |
| MinContact | Post    | 32.00  |
| New        | FU1     | 26.13  |
| Standard   | FU1     | 31.10  |
| MinContact | FU1     | 33.13  |
| New        | FU2     | 27.60  |
| Standard   | FU2     | 36.47  |
| MinContact | FU2     | 32.23  |

Finally, let’s generate and store statistical output pertaining to each
of our interaction effect contrasts. To do so, call
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html)
and setting our newly made `emms_int` in the “Object” argument and both
our contrasts tables in the “Method” argument. Note that our interaction
contrasts will be defined within the
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html)
call as the products of our between- and within-subjects main effects
contrasts.

``` r

int_fx <- contrast(
  object = emms_int,
  interaction = list(btwn_contrasts, win_contrasts)
) 
```

| Group   | Session    | estimate | SE   | df    |
|---------|------------|----------|------|-------|
| Ts - C  | Pre - Rest | 3.71     | 1.32 | 87.00 |
| NT - ST | Pre - Rest | 3.63     | 1.52 | 87.00 |
| Ts - C  | Post - FUs | -5.94    | 0.89 | 87.00 |
| NT - ST | Post - FUs | 4.45     | 1.03 | 87.00 |
| Ts - C  | FU1 - FU2  | -4.32    | 0.76 | 87.00 |
| NT - ST | FU1 - FU2  | 3.90     | 0.87 | 87.00 |

### *A Priori* SCIs

To demonstrate the benefits of a post-hoc method, we must first showcase
a planned analysis. This is to highlight that, compared to a planned
analysis, a post-hoc analysis accepts a loss of statistical power in
exchange for greater flexibility. Here we replicate the Bonferroni
correction first presented in chapter 7 of Bird (2004). To do so, let’s
create the `all_fx` object which is a
[`base::list()`](https://rdrr.io/r/base/list.html) of the three contrast
tables previously made.

Next, call
[`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md)
with the following arguments.

- The model is the previously made `aov_out` object, where the model
  must be made using the afex package (and of class afex_aov).

- The contrast_tables argument is set as the previously made `all_fx`
  object which contains a list of the between, within and between x
  within contrast tables.

- The method is set as “bf”, creating SCIs (estimate ± SE · cc) using
  the Bonferroni-t procedure.

Note that PsyR will automatically adjust ⍺ per contrast so as to control
the FWER at ⍺ = .05. Also note that PsyR infers the family and
participating factors for every original `emmGrid`, and as such there is
no need to specify these features in the
[`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md)
function call.

``` r

all_fx <- list(win_fx, btwn_fx, int_fx)

output_bon <- psyci(
  model = aov_out, 
  contrast_tables = all_fx, 
  method = "bf"
) 
```

| Group   | Session    | estimate | SE   | df1 | df2 | F_value | F_crit | p_adj | lower | upper |
|---------|------------|----------|------|-----|-----|---------|--------|-------|-------|-------|
|         | Pre - Rest | 4.05     | 0.62 | 1   | 87  | 42.49   | 5.96   | 0.00  | 2.53  | 5.56  |
|         | Post - FUs | -4.64    | 0.42 | 1   | 87  | 122.79  | 5.96   | 0.00  | -5.67 | -3.62 |
|         | FU1 - FU2  | -1.98    | 0.36 | 1   | 87  | 30.78   | 5.96   | 0.00  | -2.85 | -1.11 |
| Ts - C  |            | -3.41    | 1.50 | 1   | 87  | 5.19    | 5.20   | 0.05  | -6.83 | 0.00  |
| NT - ST |            | -4.53    | 1.73 | 1   | 87  | 6.85    | 5.20   | 0.02  | -8.47 | -0.58 |
| Ts - C  | Pre - Rest | 3.71     | 1.32 | 1   | 87  | 7.91    | 7.29   | 0.04  | 0.15  | 7.26  |
| NT - ST | Pre - Rest | 3.63     | 1.52 | 1   | 87  | 5.70    | 7.29   | 0.11  | -0.47 | 7.74  |
| Ts - C  | Post - FUs | -5.94    | 0.89 | 1   | 87  | 44.66   | 7.29   | 0.00  | -8.34 | -3.54 |
| NT - ST | Post - FUs | 4.45     | 1.03 | 1   | 87  | 18.79   | 7.29   | 0.00  | 1.68  | 7.22  |
| Ts - C  | FU1 - FU2  | -4.32    | 0.76 | 1   | 87  | 32.58   | 7.29   | 0.00  | -6.36 | -2.27 |
| NT - ST | FU1 - FU2  | 3.90     | 0.87 | 1   | 87  | 19.95   | 7.29   | 0.00  | 1.54  | 6.26  |

To check that PsyR has correctly inferred the number of contrasts per
family, one can set the “Verbose” argument to TRUE. This will print text
detailing how PsyR has produced statistical output, including how many
contrasts it has detected per family. For example:

``` r

psyci(
  model = aov_out, 
  contrast_tables = all_fx, 
  method = "bf",
  verbose = TRUE
)

#> Raw contrast effects and confidence intervals (dependent-variable units)
#> family  contrast     estimate  SE    df1 df2 F_value F_crit p_adj lower upper
#> within  Pre - Rest   4.048    0.621   1  87  42.486  5.959 0.000  2.532  5.564
#> within  Post - FUs  -4.644    0.419   1  87 122.790  5.959 0.000  -5.668 -3.621
#> within  FU1 - FU2   -1.978    0.357   1  87  30.778  5.959 0.000  -2.848 -1.108

#> Table 1 (within):
#> Results are averaged over the levels of: Group
#> PsyR reports `F_value` as the ordinary F(1, df2) contrast statistic.
#> Family-wise correction assumes current contrasts are: within subject contrasts
#> PsyR used an alpha rate of: 0.05
#> PsyR assumed within subject factor(s) are: Session
#> PsyR found no non-contrast rows to drop.
#> PsyR Bonferroni confidence intervals and `p_adj` use family_group 'table_1', 
#> containing k=3 interpretable contrast(s).
#> Orthogonality: this table is orthogonal to contrast_tables[[2]], contrast_tables[[3]].
```

### Post-Hoc SCIs

Using near-identical code, we will now demonstrate the post-hoc method.
To run a post-hoc analysis, change the “Method” argument to `"ph"`. A
post-hoc method affords greater flexibility by controlling the FWER at
the nominal ⍺ regardless of the number of contrasts examined. However,
this flexibility comes at the cost of power. Again note that PsyR will
automatically adjust ⍺ per contrast so as to control the FWER at ⍺ =
.05.

``` r

output_ph <- psyci(
  model = aov_out, 
  contrast_tables = all_fx, 
  method = "ph"
) 
```

| Group   | Session    | estimate | SE   | df1 | df2 | F_value | F_crit | p_adj | lower | upper |
|---------|------------|----------|------|-----|-----|---------|--------|-------|-------|-------|
|         | Pre - Rest | 4.05     | 0.62 | 1   | 87  | 42.49   | 8.33   | 0.00  | 2.26  | 5.84  |
|         | Post - FUs | -4.64    | 0.42 | 1   | 87  | 122.79  | 8.33   | 0.00  | -5.85 | -3.43 |
|         | FU1 - FU2  | -1.98    | 0.36 | 1   | 87  | 30.78   | 8.33   | 0.00  | -3.01 | -0.95 |
| Ts - C  |            | -3.41    | 1.50 | 1   | 87  | 5.19    | 6.20   | 0.08  | -7.14 | 0.32  |
| NT - ST |            | -4.53    | 1.73 | 1   | 87  | 6.85    | 6.20   | 0.04  | -8.83 | -0.22 |
| Ts - C  | Pre - Rest | 3.71     | 1.32 | 1   | 87  | 7.91    | 11.57  | 0.18  | -0.78 | 8.19  |
| NT - ST | Pre - Rest | 3.63     | 1.52 | 1   | 87  | 5.70    | 11.57  | 0.36  | -1.54 | 8.81  |
| Ts - C  | Post - FUs | -5.94    | 0.89 | 1   | 87  | 44.66   | 11.57  | 0.00  | -8.97 | -2.92 |
| NT - ST | Post - FUs | 4.45     | 1.03 | 1   | 87  | 18.79   | 11.57  | 0.00  | 0.96  | 7.94  |
| Ts - C  | FU1 - FU2  | -4.32    | 0.76 | 1   | 87  | 32.58   | 11.57  | 0.00  | -6.89 | -1.74 |
| NT - ST | FU1 - FU2  | 3.90     | 0.87 | 1   | 87  | 19.95   | 11.57  | 0.00  | 0.93  | 6.87  |

By and large, a post-hoc analysis merits the same conclusions as the
above a priori analysis, with the caveat that the loss of power
necessary in a post-hoc method has yielded less precise SCIs. However,
engaging in this method affords greater flexibility to a researcher, who
may define a limitless number of contrasts post-hoc to answer research
questions that could not have been conceived a priori.

## The Interpretation

SCIs allow a researcher to better understand the directionality and
magnitude of effects captured by contrast. This is demonstrated in the
follow interpretation of the post-hoc output.

**Main Effects**

- Within-subjects main effects contrasts: The average of social anxiety
  scores at post-treatment and follow up measures are between 2.26 and
  5.84 units less than scores at pre-treatment. However, participants
  seem to relapse; when comparing scores immediately post-treatment to
  the average of follow-up scores, participants demonstrate an increase
  in social anxiety of between 3.43 and 5.85 units. Further, social
  anxiety is greater at the 6 month follow-up than at 3 month follow-up
  by between 0.95 and 3.01 units.

- Between-subjects main effects contrasts: While there is insufficient
  evidence to conclude that the average scores of treatments for social
  anxiety are significantly different to the minimal contact Control
  condition (-7.14, 0.32), it seems this effect is being driven by the
  lack of effectiveness of the standard treatment. When directly
  comparing the new and standard treatments, the new treatment results
  in a reduction in social anxiety of between 0.22 and 8.83 units.

**Interactions**

When comparing the average of the treatments to the minimal contact
control, the following may be said. Averaged across post-treatment and
follow-up measures, there is insufficient evidence to conclude that
receiving a treatment results in a difference in social anxiety scores
at the average of post and follow-up measures as compared to the
pre-treatment baseline (-0.78, 8.19). However, there is evidence of a
relapse; participants social anxiety scores were between 2.92 and 8.97
points higher when measured at the average of the follow-up conditions
as compared to at the post-treatment measure. This relapse was seemingly
driven by elevated scores at the 6 month follow up; social anxiety
scores at the 6 month follow-up were between 1.74 and 6.89 units greater
than those at the 3 month follow-up.

When comparing the new treatment to the standard treatment, the
following may be said. There is insufficient evidence to suggest a
difference exists between social anxiety levels before treatment and at
the average of post and follow-up treatment measures (-1.54, 8.81).
However, the new treatment seems to lead to reduced relapse as compared
to the standard treatment. Specifically, compared to social anxiety
post-treatment, the average of social anxiety scores across 3 and 6
month follow-up measurements show that participants given the new
treatment scored between 0.96 and 7.94 units lower on social anxiety.
This reduced relapse is sustained when comparing the 6 month to 3 month
follow-up scores, with participants who received the new treatment
experiencing between 0.93 and 6.87 fewer units of social anxiety than
their standard treatment counterparts.

------------------------------------------------------------------------

![](../reference/figures/logo.png)

------------------------------------------------------------------------

Bird, Kevin. 2004. *Analysis of Variance via Confidence Intervals*.
<https://doi.org/10.4135/9781849208598>.

Hotelling, Harold. 1931. “The Generalization of Student’s Ratio.” *The
Annals of Mathematical Statistics* 2 (3): 360–78.
<https://doi.org/10.1214/aoms/1177732979>.

Roy, Samarendra Nath. 1957. *Some Aspects of Multivariate Analysis*.
Statistical Publishing Society, Kolkata.
