# Planned Contrasts Analysis for Single Factor Within-Subjects Designs

The following is a vignette to demonstrate how to conduct a planned
contrasts analysis of a single factor within-subjects design using a
multivariate model (Bird 2002). Specifically, this vignette highlights
how one may use PsyR to create Simultaneous Confidence Intervals (SCIs)
which allow a researcher to better understand the directionality and
magnitude of an effect captured by a given contrast.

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

The `priming` dataframe contains the results of a lexical
decision-making task used to investigate automatic activation of
stereotypes through priming. *N* = 15 participants were subliminally
primed with a social category label (e.g., “unemployed” or “elderly”)
before responding to target words. The target words were either
stereotypical attributes, atypical attributes, or neutral words, such
that there are 3 levels of the independent variable. The dependent
variable is reaction time (in tenths of a second), where a faster
reaction time is indicative of a greater priming effect.

Let’s load the data, then call the
[`head()`](https://rdrr.io/r/utils/head.html) function to print the
first 5 rows.

``` r

data(priming)
head(priming, 5)
#> # A tibble: 5 × 3
#>   Subject Prime         ReactionTime
#>     <dbl> <chr>                <dbl>
#> 1       1 Stereotypical            5
#> 2       2 Stereotypical            6
#> 3       3 Stereotypical            3
#> 4       4 Stereotypical            3
#> 5       5 Stereotypical            7
```

To learn more about the `priming` dataframe, call the help function
using [`?df`](https://rdrr.io/r/stats/Fdist.html).

``` r

?priming
```

Also, for our convenience, let’s change our independent variable and
subject columns to the `factor` data type.

``` r

priming <- priming %>%
  mutate(
    Prime = factor(Prime),
    Subject = factor(Subject)
  )
```

Next, let’s visualise our data. Doing so allows one to more intuitively
understand its layout.

``` r

priming %>% 
  ggplot(aes(x = Prime, y = ReactionTime, fill = Prime)) +
  geom_boxplot() +
  theme_classic(base_size = 14) +
  theme(legend.position = "none")
```

![](planned-contrasts_within-subjects_files/figure-html/plotdata-1.png)

## The Analysis

Here we will create the building blocks needed by PsyR to construct SCIs
for each contrast. First, we must generate multivariate ANOVA output
pertaining to our data. To do so, call
[`afex::afex_options()`](https://rdrr.io/pkg/afex/man/afex_options.html)
to specify that we want a multivariate analysis. Next, create a new
object `aov_out`, and then call
[`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html).
[`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html) will take
in the `Subject` column to identify subjects, the `ReactionTime` column
as the dependent variable, the `priming` dataframe, and the `Prime`
column set as within-subjects. Let’s also tell “anova_table” to not
enact any corrections. Note that the generation and storage of
[`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html) output in
this specific manner is essential for downstream compatibility with
functions in the `emmeans` package, and for eventual generation of SCIs
with PsyR.

``` r

afex_options(emmeans_model = "multivariate")

aov_out <- aov_ez(
  id = "Subject",
  dv = "ReactionTime",
  data = priming,
  within = "Prime",
  anova_table = list(correction = "none")
)
```

Next, let’s generate and store group means for each level of the `Prime`
within-subjects factor. To do so, create a new object `emms`, calling
the
[`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html)
function and specifying that we want to take in `aov_out` and output
based upon `Prime`. Note that the displayed output, both here and
throughout the remainder of this vignette, will be curated such that
only correct and relevant output is shown.

``` r

emms <- emmeans(aov_out, "Prime")
```

| Prime         | emmean |
|---------------|--------|
| Atypical      | 9.00   |
| Neutral       | 8.00   |
| Stereotypical | 5.00   |

Time to define our contrasts!

Given this is a planned analysis, contrasts must be defined prior to
data collection. In this example, the following contrasts were chosen
for analysis:

- “Stereo - Others” ➞ The difference between the average of reaction
  times after either Atypical or Neutral primes versus after
  Stereotypical primes.

- “Atyp - Neutral” ➞ The difference between reaction times after an
  Atypical versus a Neutral prime.

``` r

experience_contrasts = list(
  "others - stereo" = c(0.5, 0.5, -1),
  "atyp - neutral" = c(1, -1, 0)
)
```

Let’s now obtain relevant statistical output pertaining to each of our
chosen contrasts. To do so, create the `wthn_fx` object, then call
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html),
setting `emms` in the “Object” argument and `experience_contrasts` in
the “Method” argument.

``` r

wthn_fx <- contrast(
  object = emms, 
  method = experience_contrasts
)
```

| contrast        | estimate | SE   | df    |
|-----------------|----------|------|-------|
| others - stereo | 3.50     | 0.56 | 14.00 |
| atyp - neutral  | 1.00     | 0.93 | 14.00 |

Finally, let’s call
[`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md)
to generate our SCIs. Within
[`PsyR::psyci()`](https://psyr-project.github.io/PsyR/reference/psyci.md),
specify the following:

- The model is the previously made `aov_out` object, where the model
  must be made using the afex package (and of class afex_aov).

- The contrast_tables argument is set as the previously made `wthn_fx`
  object. Of note, if one has multiple contrast tables this argument can
  also take in a list.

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
  contrast_tables = wthn_fx, 
  method = "bf"
)
```

| contrast        | estimate | SE   | df1 | df2 | F_value | F_crit | p_adj | lower | upper |
|-----------------|----------|------|-----|-----|---------|--------|-------|-------|-------|
| others - stereo | 3.50     | 0.56 | 1   | 14  | 38.98   | 6.30   | 0.00  | 2.09  | 4.91  |
| atyp - neutral  | 1.00     | 0.93 | 1   | 14  | 1.17    | 6.30   | 0.60  | -1.32 | 3.32  |

## The Interpretation

One interpretation of our analysis may be as follows. Being primed with
a stereotypical word, as opposed to either an atypical or neutral word,
results in between 2.09 and 4.91 tenths of a second faster reaction
time. However, there is insufficient evidence to suggest a difference in
reaction time exists after priming using an atypical versus a neutral
word (-1.32, 3.32).

------------------------------------------------------------------------

![](../reference/figures/logo.png)

------------------------------------------------------------------------

Bird, Kevin D. 2002. “Confidence Intervals for Effect Sizes in Analysis
of Variance.” *Educational and Psychological Measurement* 62 (2):
197–226. <https://doi.org/10.1177/0013164402062002001>.
