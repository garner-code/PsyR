# Drive sleepy data - 2 x 2

The `drive_sleepy` dataframe contains the results of a between-subjects
experiment examining the impact of sleep deprivation and vehicle noise,
vibration and harshness (NVH) on driving performance. Sleep deprivation
has 2 levels (twelve or zero hours of sleep deprivation), and NVH has 2
levels (high or low NVH). The dependent variable is driving performance,
as operationalised by a driving errors score where a higher score is
indicative of poorer performance.

## Usage

``` r
drive_sleepy
```

## Format

### `drive_sleepy`

A data frame with 100 rows and 5 columns:

- group:

  group number: 1-4. 1 = high ~ 12; 2 = low ~ 12; 3 = high ~ 0; 4 = low
  ~ 0

- performance:

  driving performance score: higher indicates poorer performance

- subID:

  subject ID number

- sleep_deprivation:

  sleep deprivation condition: 12 = 12 hours, 0 = 0 hours

- nvh:

  noise, vibration, harshness condition: high vs low

## Source

Bird, K. D. (2004). *Analysis of Variance via Confidence Intervals*,
Chapter 4. Sage Publications.
