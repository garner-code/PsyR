# GCR Probability Calculator

The following is a vignette to demonstrate how to use
[`PsyR::pgcr()`](https://psyr-project.github.io/PsyR/reference/pgcr.md)
to manually calculate $`p`$ values pertaining to Roy’s Greatest
Characteristic Root (GCR) $`θ`$, as described in Roy (1957). $`θ`$ is
the largest eigenvalue of $`H(H + E)⁻¹`$, where $`H`$ and $`E`$ are the
hypothesis and error sums-of-squares and cross-products matrices (Bird
and Hadzi-Pavlovic 1983). This vignette assumes the user has already
calculated $`θ`$. Note that `summary(fit, test = "Roy")` and
`broom::tidy(fit, test = "Roy")` report $`λ`$, not $`θ`$, where
$`θ = \frac{λ}{1 + λ}`$. For further reading, see Chiani (2016).

``` r

library(PsyR)
```

## The Design

This vignette will utilise a fictional 3 x (4) between-subjects by
within-subjects factorial design. Thus, *J* = 3 and *p* = 4. *N* = 90
participants were recruited and randomly allocated to one of three
levels of *J*.

## Defining parameters

To calculate the probability of $`θ`$ given the data, we must obtain the
$`s`$, $`m`$ and $`n`$ parameters of the $`θ`$ distribution, as set out
in equation 9 of Bird (2002). The
[`PsyR::pgcr()`](https://psyr-project.github.io/PsyR/reference/pgcr.md)
function can calculate these parameters provided it is supplied with the
degrees of freedom pertaining to the data. Here, the degrees of freedom
are as follows:

``` math
\begin{aligned}
v_w &= p − 1 \\
&= 3\\
\\
v_b &= J − 1\\
&= 2\\
\\
v_e &= N - J \\
&= 87
\end{aligned}
```

``` r

v_w <- 3
v_b <- 2
v_e <- 87
```

Hence, the
[`PsyR::pgcr()`](https://psyr-project.github.io/PsyR/reference/pgcr.md)
function will calculate the parameters $`s`$, $`m`$ and $`n`$ as
follows:

\$\$ \begin{aligned} s &= \text{min}(v\_{\small{B}}, v\_{\small{W}}) \\
&= 2 \\ \\ m &= \frac{(\|v\_{\small{B}} - v\_{\small{W}}\| - 1)}{2}\\ &=
0 \\ \\ n &= \frac{(\|v\_{\small{E}} - v\_{\small{W}}\| - 1)}{2}\\ &=
41.5 \\ \end{aligned} \$\$

## Using `PsyR::pgcr()` to calculate a $`p`$ value

Let’s now compute the probability of observing the calculated GCR in our
current analysis. To do so, we need to supply $`θ`$ and the degrees of
freedom to the `Psyr::pgcr()` function. The output will be a $`p`$ value
drawn from the $`θ_{s, m, n}`$ distribution. For the purpose of
demonstration, let $`θ`$ = .25

``` r

p <- pgcr(.25, v_w, v_b, v_e)
p
#> [1] 0.0001053276
```

Here, $`p < ⍺ = .05`$. This indicates that the model contains
significant effects, such that follow-up analysis would be appropriate.

------------------------------------------------------------------------

![](../reference/figures/logo.png)

------------------------------------------------------------------------

Bird, Kevin D. 2002. “Confidence Intervals for Effect Sizes in Analysis
of Variance.” *Educational and Psychological Measurement* 62 (2):
197–226. <https://doi.org/10.1177/0013164402062002001>.

Bird, Kevin D., and Dusan Hadzi-Pavlovic. 1983. “Simultaneous Test
Procedures and the Choice of a Test Statistic in MANOVA.” *Psychological
Bulletin* 93 (1): 167–78. <https://doi.org/10.1037/0033-2909.93.1.167>.

Chiani, Marco. 2016. “Distribution of the Largest Root of a Matrix for
Roy’s Test in Multivariate Analysis of Variance.” *Journal of
Multivariate Analysis* 143 (January): 467–71.
<https://doi.org/10.1016/j.jmva.2015.10.007>.

Roy, Samarendra Nath. 1957. *Some Aspects of Multivariate Analysis*.
Statistical Publishing Society, Kolkata.
