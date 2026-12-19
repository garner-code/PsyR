# depression data - 3 x (3)

The `depression` dataframe contains the results of a longitudinal study
examining the impact of treatments for depression on N = 15 patients.
Patients were randomly assigned to one of 3 treatment conditions
(Treatment 1, Treatment 2, or a waitlist Control), and their happiness
was measured at 3 occasions (pre-treatment, immediately post-treatment,
and at a follow-up). The dependent variable is happiness, with a higher
score being indicative of greater happiness.

## Usage

``` r
depression
```

## Format

### `depression`

A data frame with 45 rows and 5 columns:

- Group:

  Treatment Group: Tmt1, Tmt2, Ctrl

- GrpNum:

  Numerical version of Group (1, 2 , or 3)

- Time:

  Timepoint of happiness measurement - Pre, Post, FU

- Happiness:

  Happiness score: higher indicates greater happiness

- Subject:

  Subject number

## Source

Dr. Melanie Gleitzman, UNSW Sydney.
