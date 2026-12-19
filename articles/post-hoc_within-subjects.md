# Post-Hoc Within-Subjects ANOVA with SCIs

The following is a vignette to help understand how to use PsyR to
construct Simultaneous Confidence Intervals (SCIs) commensurate with a
Post-Hoc Analysis of Variance in a single factor within-subjects design
(Bird 2004). Here, a multivariate approach will be adopted. By
constructing SCIs, a researcher can gain insight into the magnitude and
directionality of an effect captured by contrast.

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
library(tidyr)
library(forcats)
library(ggplot2)
```

## The Data

The `kevin_within` dataframe contains data from a fictional
single-factor within-subjects experiment which assessed the impact of a
new treatment on patient wellbeing. *N* = 5 participants were recruited,
and their wellbeing was measured on 3 occasions: pre-treatment,
post-treatment, and at a 6 month follow-up.

Let’s load the data, then call the
[`head()`](https://rdrr.io/r/utils/head.html) function to print the
first 5 rows.

``` r

data(kevin_within)
head(kevin_within, 5)
#>   Subject Pre Post FU
#> 1       1  18   23 19
#> 2       2  12   15 24
#> 3       3  12   15 21
#> 4       4  10   11 18
#> 5       5   8   11  8
```

To learn more about the `kevin_within` dataframe, call the help function
using [`?df`](https://rdrr.io/r/stats/Fdist.html).

``` r

?kevin_within
```

Also, let’s tidy up the data and label the levels of our within-subjects
factor for greater clarity.

``` r

kevin_within <- kevin_within %>%
  pivot_longer(
    c("Pre", "Post", "FU"),
    names_to = "Session",
    values_to = "Score"
  ) %>%
  mutate(Session = fct_relevel(Session, "Pre", "Post", "FU")
  )
```

Next, let’s visualise our data. This is especially useful in a post-hoc
analysis, where contrasts of interest may be informed by the observed
pattern of sample means.

``` r

kevin_within %>%
  ggplot(aes(x = Session, y = Score, fill = Session)) +
  geom_boxplot() +
  theme_classic(base_size = 14) +
  theme(legend.position = "none")
```

![](post-hoc_within-subjects_files/figure-html/boxplotit-1.png)

## The Analysis

Here we will generate and store ANOVA output pertaining to our data. If
the maximal contrast yields a Hotelling’s T² statistic that is larger
than or equal to the ANOVA F critical (Hotelling 1931), one may define
and then simultaneously test contrasts of interest. Further, we will use
PsyR to generate SCIs from which to gain insight into the directionality
and magnitude of the effects captured our chosen contrasts.

The following code builds towards this approach. To start, let’s use
[`afex::afex_options()`](https://rdrr.io/pkg/afex/man/afex_options.html)
to specify that our analysis will be multivariate. Next. we will
generate ANOVA output using
[`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html) and store
it in the `aov_out` object.
[`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html) will take
in the `Subject` column to identify subjects, the `Score` column as the
dependent variable, `kevin_within` as the dataframe, and set the
`Session` column as the within-subjects factor. Let’s also tell
“anova_table” to not enact any corrections. Note that the generation and
storage of [`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html)
output in this specific manner is essential for downstream compatibility
with functions in the `emmeans` package, and for eventual generation of
SCIs with PsyR.

``` r

afex_options(emmeans_model = "multivariate")

aov_out <- aov_ez(
  "Subject",
  "Score",
  kevin_within,
  within = "Session",
  anova_table = list(correction = "none")
)
```

In this case, the overall test suggests that no contrasts may be defined
which capture significant effects (as $`p`$ \< .05). However, for the
purposes of demonstration, we will continue towards constructing SCIs.

To construct our SCIs, we will need to generate and store mean wellbeing
scores at each level of the within-subjects factor. To do so, create the
`emms` object, and store within it the output from
[`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html),
placing `aov_out` in the “Model” argument and the `Session` column in
the “Specs” argument.

``` r

emms <- emmeans(
  object = aov_out, 
  specs = "Session"
)
```

| Session | emmean |
|---------|--------|
| Pre     | 12.00  |
| Post    | 15.00  |
| FU      | 18.00  |

Time to define our contrasts!

Given this is a post-hoc analysis, contrasts should be defined with
reference to the stated aims of the research, the maximal contrast, and
the pattern of sample means in our data. The following contrasts of
interest are chosen:

- “Post - Pre” ➞ The difference between wellbeing scores obtained at
  post-intervention as compared to at pre-intervention.

- “FU - Post” ➞ The difference between wellbeing scores obtained at the
  6-month follow-up as compared to at post-intervention.

- “FU - Pre” ➞ The difference between wellbeing scores obtained at the
  6-month follow-up as compared to at pre-intervention.

``` r

contrasts <- list(
  "Post - Pre" = c(-1, 1, 0),
  "FU - Post"  = c(0, -1, 1),
  "FU - Pre"   = c(-1, 0, 1)
)
```

Let’s now generate and store statistical output pertaining to each of
these contrasts. To do so, create the `cont_res` object, then call
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html),
setting `emms` in the “Object” argument and `contrasts` in the “Method”
argument.

``` r

cont_res <- contrast(
  object = emms, 
  method = contrasts
)
```

| contrast   | estimate | SE   | df   |
|------------|----------|------|------|
| Post - Pre | 3.00     | 0.63 | 4.00 |
| FU - Post  | 3.00     | 2.70 | 4.00 |
| FU - Pre   | 6.00     | 2.35 | 4.00 |

With this output stored, we may now use PsyR to generate SCIs and
commensurate $`p`$ values. To do so create the `output` object, and
store within it the results of a
[`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md)
call. Within the function, we will specify the following:

- The model is the previously made `aov_out` object, where the model
  must be made using the afex package (and of class afex_aov).

- The contrast_tables argument is set as the previously made `btwn_fx`
  object. Of note, if one has multiple contrast tables this argument can
  also take in a list.

- The method is set as `"ph"`, creating confidence intervals (estimate ±
  SE · cc) using a post-hoc method (Bird 2004).

Note that PsyR infers the family and participating factors for every
original `emmGrid`, and as such there is no need to specify these
features in the
[`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md)
function call.

``` r

output <- psyci(
  model = aov_out, 
  contrast_tables = cont_res, 
  method = "ph"
)
```

| contrast   | estimate | SE   | df1 | df2 | F_value | F_crit | p_adj | lower  | upper |
|------------|----------|------|-----|-----|---------|--------|-------|--------|-------|
| Post - Pre | 3.00     | 0.63 | 1   | 4   | 22.50   | 25.47  | 0.06  | -0.19  | 6.19  |
| FU - Post  | 3.00     | 2.70 | 1   | 4   | 1.23    | 25.47  | 0.67  | -10.64 | 16.64 |
| FU - Pre   | 6.00     | 2.35 | 1   | 4   | 6.55    | 25.47  | 0.23  | -5.84  | 17.84 |

Here, an SCI has not been calculated for the “FU - Pre” contrast. This
is because PsyR has flagged this contrast as polynomial, such that
construction of an SCI is inappropriate. To print text detailing how
PsyR has produced statistical output, including when it has detected a
polynomial contrast, set the “verbose” argument to TRUE. For example:

``` r

output <- psyci(
  model = aov_out, 
  contrast_tables = cont_res, 
  method = "ph",
  verbose = TRUE
)

#>   family   contrast estimate    SE df1 df2 F_value F_crit p_adj    lower  upper
#> 1 within Post - Pre    3.000 0.632   1   4  22.500 25.472 0.059   -0.192  6.192
#> 2 within  FU - Post    3.000 2.702   1   4   1.233 25.472 0.668   -10.636 16.636
#> 3 within   FU - Pre    6.000 2.345   1   4   6.545 25.472 0.234                   
#> Table 1 (within):
#> PsyR suppressed confidence intervals for polynomial contrasts (is_polynomial = TRUE).
#> PsyR reports `F_value` as the ordinary F(1, df2) contrast statistic.
#> Family-wise correction assumes current contrasts are: within subject contrasts
#> PsyR used an alpha rate of: 0.05
#> PsyR assumed within subject factor(s) are: Session
#> PsyR used post-hoc within dimension of: 2
#> PsyR found no non-contrast rows to drop.
#> Orthogonality with other tables was not applicable because only one table was supplied.
```

## The Interpretation

By examining the generated SCIs, we can confirm that there is
insufficient evidence to suggest a significant effect in any of our
contrasts.

- Compared to pre-intervention, scores at post-intervention may have
  improved by up to 6.19 units, or may have regressed by 0.19 units.

- Compared to post-intervention, participants at follow up may have
  improved by up to 16.64 units, or may have regressed by 10.64 units.

------------------------------------------------------------------------

![](../reference/figures/logo.png)

------------------------------------------------------------------------

Bird, Kevin. 2004. *Analysis of Variance via Confidence Intervals*.
<https://doi.org/10.4135/9781849208598>.

Hotelling, Harold. 1931. “The Generalization of Student’s Ratio.” *The
Annals of Mathematical Statistics* 2 (3): 360–78.
<https://doi.org/10.1214/aoms/1177732979>.
