# Compute degrees of freedom for the within or between family of contrasts

Given a list of within or between factors, and an object of the afex_aov
model class, this function will compute the degrees of freedom for that
family For further details see p. 216-217 from Bird (2002),
[doi:10.1177/0013164402062002001](https://doi.org/10.1177/0013164402062002001)
.

## Usage

``` r
compute_df(model, data = NA, fctrs)
```

## Arguments

- model:

  an anova model object of the afex_aov class

- data:

  instead of the anova model you can use a long form data frame

- fctrs:

  a list of characters or strings - list of relevant factor names

## Value

a single value which is the degrees of freedom for that family

## Examples

``` r
data("spacing")
spacing$group <- as.factor(spacing$group)
spacing$spacing <- as.factor(spacing$spacing)
 # get the degrees of freedom for the between family
 data("spacing")
 spacing$group <- as.factor(spacing$group)
 spacing$spacing <- as.factor(spacing$spacing)
 compute_df(model=NA, data=spacing, fctrs=list("group"))
#> [1] 3
# here is an example for multiple factor inputs, which is illegal
 # due to the factors being from both between and within families
# use the example with caution
compute_df(model=NA, data=spacing, fctrs=list("group", "spacing"))
#> [1] 6
```
