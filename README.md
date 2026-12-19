
<!-- README.md is generated from README.Rmd. Please edit that file -->

# PsyR

<!-- badges: start -->

[![R-CMD-check](https://github.com/psyr-project/PsyR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/psyr-project/PsyR/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

PsyR utilises procedures described by Bird (2002) to compute
simultaneous confidence intervals for planned and post-hoc contrasts
from ANOVA models. Simultaneous confidence intervals give a researcher
greater insight into the magnitude of an effect captured by a contrast.
This can allow for more nuanced interpretation of results with respect
to directionality and effect size.

## Installation

PsyR is not yet available on CRAN. Install the development version from
[GitHub](https://github.com/psyr-project/PsyR):

``` r
install.packages("pak") # Run once to install the installer.
pak::pak("psyr-project/PsyR")
```

Alternatively, use `remotes::install_github("psyr-project/PsyR")`.
PsyR’s required R package dependencies are installed automatically,
although some dependencies may require system libraries or build tools
when installed from source. Installing from GitHub does not build the
vignettes; the tutorials are available on the [package
website](https://psyr-project.github.io/PsyR/).

`install.packages("PsyR")` will work with CRAN only after a release has
been submitted, accepted, and made available on CRAN and its mirrors.

## Cheat Sheet

[Download the PsyR cheat sheet here](inst/doc/psyr-cheatsheet.pdf)

## Classic Workflow

An average workflow will go as follows:

- Load data, tidy into longform.

- Use `afex::aov_ez()` to generate an ANOVA model.

- Use `emmeans::emmeans()` to obtain estimated marginal means.

- Specify user-defined contrast coefficients and use
  `PsyR::rescale_contrasts()` to scale them as mean-difference contrasts
  (`mode = "mean_difference"`) or interaction contrasts
  (`mode = "interaction"`, with the appropriate `interaction_order`).
  Match the coefficient order to the estimated marginal means. When
  crossing mean-difference components with `emmeans::contrast()`, their
  products already have the appropriate interaction scaling.

- Use `emmeans::contrast()` to generate statistical output pertaining to
  each contrast.

- Use `psyci()` to generate simultaneous confidence intervals.

## Citation

PsyR takes time and effort to create and maintain. If you use PsyR to
analyse your data, please cite it as follows:

``` r
citation("PsyR")
#> To cite package 'PsyR' in publications use:
#> 
#>   Garner K, Lane S, Gleitzman M, Nolan C, Panayi M, Rittmo J,
#>   Maullin-Sapey T, Bird K (2026). _PsyR: Confidence Intervals for ANOVA
#>   Contrasts_. R package version 0.1.0,
#>   <https://psyr-project.github.io/PsyR/>.
#> 
#> A BibTeX entry for LaTeX users is
#> 
#>   @Manual{,
#>     title = {PsyR: Confidence Intervals for ANOVA Contrasts},
#>     author = {Kelly Garner and Sadie Lane and Melanie Gleitzman and Christopher Nolan and Marios Panayi and Jonathan Rittmo and Thomas Maullin-Sapey and Kevin Bird},
#>     year = {2026},
#>     note = {R package version 0.1.0},
#>     url = {https://psyr-project.github.io/PsyR/},
#>   }
```

## Tutorials

For an in depth tutorial of how to use PsyR, see *Simultaneous
Confidence Intervals for Coherent Hypothesis Testing in Between–Within
Factorial Designs: A Tutorial Using the R Package PsyR* (forthcoming).
For code examples of how to conduct various types of analyses using
PsyR, see the [articles](https://psyr-project.github.io/PsyR/articles/)
on the package website.

## Getting Help

To report a bug, create an issue on
[GitHub](https://github.com/psyr-project/PsyR/issues).

------------------------------------------------------------------------

<img src="./man/figures/logo.png" alt="" width="50%" style="display: block; margin: auto;" />

------------------------------------------------------------------------

<div id="refs" class="references csl-bib-body hanging-indent">

<div id="ref-bird2002" class="csl-entry">

Bird, Kevin D. 2002. “Confidence Intervals for Effect Sizes in Analysis
of Variance.” *Educational and Psychological Measurement* 62 (2):
197–226. <https://doi.org/10.1177/0013164402062002001>.

</div>

</div>
