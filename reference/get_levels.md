# get number of levels in a factor

from a long form data frame, get the number of levels in the factor
specified by factor

## Usage

``` r
get_levels(data, fctr)
```

## Arguments

- data:

  a longform dataframe. Predictor variables should be factors

- fctr:

  a single string which matches the name of the factor in the dataframe

## Value

a single numeric value which is the number of levels in factor fctr

## Examples

``` r
data = data.frame(A = c("X", "X", "X", "Y", "Y", "Y"))
data$A <- as.factor(data$A)
fctr = "A"
get_levels(data, fctr)
#> [1] 2
```
