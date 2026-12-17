# Analysis of CDC Firearm Mortality Data

## Introduction

Firearm mortality is an important public health issue in the United
States. However, firearm mortality rates are not distributed equally
across states, and these rates may change over time.

Understanding geographic and temporal differences in firearm mortality
can help identify patterns in the burden of firearm-related deaths
across the United States.

This analysis uses publicly available data from the Centers for Disease
Control and Prevention (CDC) to investigate differences in firearm
mortality rates across states and over time.

### Research question

How have firearm mortality rates varied across US states and changed
over time?

The primary objectives are:

1.  Describe changes in firearm mortality rates over time.
2.  Compare firearm mortality rates across states.
3.  Identify states with consistently higher or lower firearm mortality
    rates.

## Data provenance

The dataset used in this analysis is `cdcfiremort`, provided through the
`finalproject` R package.

The original data come from the CDC and contain information on
firearm-related mortality in the United States, including mortality
rates, death counts, geographic locations, and years.

The data are publicly available through the CDC’s mortality data
resources.

The dataset can be accessed through the package using:

``` r

data("cdcfiremort", package = "finalproject")
```

### Loading and inspecting the data

``` r

library(dplyr)
```


    Attaching package: 'dplyr'

    The following objects are masked from 'package:stats':

        filter, lag

    The following objects are masked from 'package:base':

        intersect, setdiff, setequal, union

``` r

library(ggplot2)
library(knitr)

data("cdcfiremort", package = "finalproject")

# Examine the structure
str(cdcfiremort)
```

    'data.frame':   612 obs. of  5 variables:
     $ YEAR      : int  2024 2024 2024 2024 2024 2024 2024 2024 2024 2024 ...
     $ Location  : chr  "Alabama" "Alaska" "Arizona" "Arkansas" ...
     $ Death.Rate: num  23.7 24.4 16.9 20.6 7 15.3 5.8 11.8 19.7 12.7 ...
     $ Deaths.   : int  1212 182 1331 638 2853 961 224 123 148 3191 ...
     $ URL       : chr  "/nchs/state-stats/states/al.html" "/nchs/state-stats/states/ak.html" "/nchs/state-stats/states/az.html" "/nchs/state-stats/states/ar.html" ...

``` r

# Examine the first observations
head(cdcfiremort)
```

      YEAR   Location Death.Rate Deaths.                              URL
    1 2024    Alabama       23.7    1212 /nchs/state-stats/states/al.html
    2 2024     Alaska       24.4     182 /nchs/state-stats/states/ak.html
    3 2024    Arizona       16.9    1331 /nchs/state-stats/states/az.html
    4 2024   Arkansas       20.6     638 /nchs/state-stats/states/ar.html
    5 2024 California        7.0    2853 /nchs/state-stats/states/ca.html
    6 2024   Colorado       15.3     961 /nchs/state-stats/states/co.html

``` r

# Examine variable names
names(cdcfiremort)
```

    [1] "YEAR"       "Location"   "Death.Rate" "Deaths."    "URL"       

``` r

# Dimensions
dim(cdcfiremort)
```

    [1] 612   5

The main variables used in this analysis are:

- `YEAR`: Calendar year of observation.
- `Location`: State or geographic location.
- `Death.Rate`: Firearm mortality rate.
- `Deaths.`: Number of firearm-related deaths.
- `URL`: Source link associated with the observation.

## Data cleaning

Before conducting the analysis, the data are checked for missing values,
duplicate observations, and appropriate variable types.

``` r

# Create a working copy
mortality <- cdcfiremort

# Convert year to numeric
mortality$YEAR <- as.numeric(as.character(mortality$YEAR))

# Convert mortality rate to numeric
mortality$Death.Rate <- as.numeric(as.character(mortality$Death.Rate))

# Convert death counts to numeric
mortality$Deaths. <- as.numeric(as.character(mortality$Deaths.))

# Check missing values
colSums(is.na(mortality))
```

          YEAR   Location Death.Rate    Deaths.        URL
             0          0          0          0          0 

``` r

# Check duplicate state-year observations
sum(duplicated(mortality[c("YEAR", "Location")]))
```

    [1] 0

For comparisons between states, the analysis focuses on the 50 US states
and the District of Columbia. National aggregate observations are
excluded from the state-level comparisons.

``` r

# Identify US states and Washington, DC
us_states <- c(state.name, "District of Columbia")

# Retain state-level observations
mortality_states <- mortality %>%
  filter(Location %in% us_states) %>%
  filter(!is.na(YEAR), !is.na(Death.Rate))

# Check the cleaned dataset
dim(mortality_states)
```

    [1] 612   5

``` r

head(mortality_states)
```

      YEAR   Location Death.Rate Deaths.                              URL
    1 2024    Alabama       23.7    1212 /nchs/state-stats/states/al.html
    2 2024     Alaska       24.4     182 /nchs/state-stats/states/ak.html
    3 2024    Arizona       16.9    1331 /nchs/state-stats/states/az.html
    4 2024   Arkansas       20.6     638 /nchs/state-stats/states/ar.html
    5 2024 California        7.0    2853 /nchs/state-stats/states/ca.html
    6 2024   Colorado       15.3     961 /nchs/state-stats/states/co.html

## Descriptive statistics

First, summary statistics are calculated for firearm mortality rates
across all state-year observations.

``` r

summary(mortality_states$Death.Rate)
```

       Min. 1st Qu.  Median    Mean 3rd Qu.    Max.
       2.10   10.40   13.50   13.85   17.32   33.90 

``` r

mortality_states %>%
  summarise(
    observations = n(),
    states = n_distinct(Location),
    years = n_distinct(YEAR),
    mean_rate = mean(Death.Rate, na.rm = TRUE),
    median_rate = median(Death.Rate, na.rm = TRUE),
    sd_rate = sd(Death.Rate, na.rm = TRUE),
    min_rate = min(Death.Rate, na.rm = TRUE),
    max_rate = max(Death.Rate, na.rm = TRUE)
  ) %>%
  kable(digits = 2,
        caption = "Summary statistics for firearm mortality rates")
```

| observations | states | years | mean_rate | median_rate | sd_rate | min_rate | max_rate |
|-------------:|-------:|------:|----------:|------------:|--------:|---------:|---------:|
|          612 |     51 |    12 |     13.85 |        13.5 |    5.72 |      2.1 |     33.9 |

Summary statistics for firearm mortality rates {.table .caption-top}

### Mortality rates over time

The average firearm mortality rate across states is calculated for each
year.

Each state receives equal weight in this calculation, regardless of
population size.

``` r

annual_mortality <- mortality_states %>%
  group_by(YEAR) %>%
  summarise(
    mean_rate = mean(Death.Rate, na.rm = TRUE),
    median_rate = median(Death.Rate, na.rm = TRUE),
    sd_rate = sd(Death.Rate, na.rm = TRUE),
    n_states = n_distinct(Location),
    .groups = "drop"
  )

kable(
  annual_mortality,
  digits = 2,
  caption = "Annual firearm mortality rates across states"
)
```

| YEAR | mean_rate | median_rate | sd_rate | n_states |
|-----:|----------:|------------:|--------:|---------:|
| 2005 |     11.06 |        10.8 |    4.30 |       51 |
| 2014 |     11.45 |        11.5 |    4.11 |       51 |
| 2015 |     12.46 |        12.0 |    4.71 |       51 |
| 2016 |     13.07 |        12.9 |    4.88 |       51 |
| 2017 |     13.54 |        13.1 |    5.32 |       51 |
| 2018 |     13.45 |        13.1 |    5.18 |       51 |
| 2019 |     13.52 |        12.8 |    5.45 |       51 |
| 2020 |     15.27 |        14.4 |    6.18 |       51 |
| 2021 |     16.52 |        16.3 |    6.85 |       51 |
| 2022 |     15.78 |        15.6 |    6.23 |       51 |
| 2023 |     15.51 |        14.8 |    6.45 |       51 |
| 2024 |     14.61 |        14.2 |    5.90 |       51 |

Annual firearm mortality rates across states {.table .caption-top}

### Visualizing mortality trends

``` r

ggplot(annual_mortality,
       aes(x = YEAR, y = mean_rate)) +
  geom_line() +
  geom_point() +
  labs(
    title = "Firearm Mortality Rates Over Time",
    subtitle = "Annual average across US states and Washington, DC",
    x = "Year",
    y = "Mean firearm mortality rate"
  ) +
  theme_minimal()
```

![](cdfirearmmortality_files/figure-html/unnamed-chunk-7-1.png)

This visualization illustrates how the average state-level firearm
mortality rate changes over the study period.

The graph can help identify periods of increasing or decreasing
mortality and whether the overall pattern appears relatively stable or
variable.

## Differences across states

Next, state-level average mortality rates are calculated across all
available years.

``` r

state_mortality <- mortality_states %>%
  group_by(Location) %>%
  summarise(
    mean_rate = mean(Death.Rate, na.rm = TRUE),
    median_rate = median(Death.Rate, na.rm = TRUE),
    sd_rate = sd(Death.Rate, na.rm = TRUE),
    n_years = n_distinct(YEAR),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_rate))

kable(
  state_mortality,
  digits = 2,
  caption = "Average firearm mortality rates by state"
)
```

| Location             | mean_rate | median_rate | sd_rate | n_years |
|:---------------------|----------:|------------:|--------:|--------:|
| Mississippi          |     24.32 |       23.55 |    5.52 |      12 |
| Louisiana            |     23.27 |       21.90 |    3.73 |      12 |
| Alaska               |     22.69 |       23.45 |    2.33 |      12 |
| Alabama              |     22.14 |       22.55 |    3.28 |      12 |
| New Mexico           |     21.48 |       21.50 |    4.61 |      12 |
| Wyoming              |     20.54 |       20.95 |    3.77 |      12 |
| Montana              |     20.12 |       19.70 |    2.79 |      12 |
| Missouri             |     20.10 |       21.00 |    3.40 |      12 |
| Arkansas             |     19.65 |       19.80 |    2.52 |      12 |
| District of Columbia |     19.22 |       19.00 |    5.53 |      12 |
| Tennessee            |     18.77 |       18.40 |    2.52 |      12 |
| South Carolina       |     18.61 |       18.40 |    2.53 |      12 |
| Oklahoma             |     18.32 |       18.85 |    2.29 |      12 |
| Kentucky             |     17.04 |       17.20 |    2.49 |      12 |
| Nevada               |     16.98 |       16.90 |    1.58 |      12 |
| West Virginia        |     16.42 |       16.70 |    1.66 |      12 |
| Georgia              |     16.31 |       15.75 |    2.50 |      12 |
| Arizona              |     16.27 |       15.95 |    1.95 |      12 |
| Idaho                |     15.71 |       16.10 |    1.51 |      12 |
| Indiana              |     15.33 |       15.15 |    2.42 |      12 |
| Colorado             |     14.64 |       14.75 |    1.96 |      12 |
| North Carolina       |     14.47 |       13.70 |    1.93 |      12 |
| Kansas               |     14.37 |       15.00 |    2.58 |      12 |
| Ohio                 |     13.47 |       13.50 |    2.10 |      12 |
| Utah                 |     13.12 |       13.25 |    1.16 |      12 |
| South Dakota         |     13.07 |       13.25 |    2.11 |      12 |
| Texas                |     13.07 |       12.55 |    1.66 |      12 |
| North Dakota         |     12.91 |       12.60 |    2.12 |      12 |
| Michigan             |     12.75 |       12.20 |    1.59 |      12 |
| Oregon               |     12.73 |       12.35 |    1.38 |      12 |
| Florida              |     12.69 |       12.70 |    1.17 |      12 |
| Pennsylvania         |     12.50 |       12.25 |    1.41 |      12 |
| Virginia             |     12.45 |       12.00 |    1.40 |      12 |
| Maryland             |     12.29 |       12.10 |    1.47 |      12 |
| Delaware             |     11.91 |       11.75 |    1.99 |      12 |
| Illinois             |     11.88 |       11.90 |    2.40 |      12 |
| Wisconsin            |     11.14 |       11.00 |    1.84 |      12 |
| Vermont              |     10.81 |       11.35 |    1.64 |      12 |
| Maine                |     10.78 |       10.95 |    1.79 |      12 |
| Washington           |     10.67 |       10.80 |    1.25 |      12 |
| Nebraska             |      9.75 |        9.80 |    1.24 |      12 |
| Iowa                 |      9.49 |        9.15 |    1.67 |      12 |
| New Hampshire        |      9.38 |        9.45 |    1.20 |      12 |
| Minnesota            |      8.32 |        8.15 |    1.12 |      12 |
| California           |      8.02 |        7.90 |    0.75 |      12 |
| Connecticut          |      5.59 |        5.30 |    0.73 |      12 |
| New Jersey           |      4.95 |        5.10 |    0.49 |      12 |
| New York             |      4.58 |        4.40 |    0.61 |      12 |
| Rhode Island         |      4.20 |        4.35 |    0.83 |      12 |
| Hawaii               |      3.75 |        3.85 |    0.94 |      12 |
| Massachusetts        |      3.49 |        3.45 |    0.24 |      12 |

Average firearm mortality rates by state {.table .caption-top}

### States with the highest and lowest mortality rates

``` r

# Highest average mortality rates
head(state_mortality, 10) %>%
  kable(digits = 2,
        caption = "Ten states with the highest average mortality rates")
```

| Location             | mean_rate | median_rate | sd_rate | n_years |
|:---------------------|----------:|------------:|--------:|--------:|
| Mississippi          |     24.32 |       23.55 |    5.52 |      12 |
| Louisiana            |     23.27 |       21.90 |    3.73 |      12 |
| Alaska               |     22.69 |       23.45 |    2.33 |      12 |
| Alabama              |     22.14 |       22.55 |    3.28 |      12 |
| New Mexico           |     21.48 |       21.50 |    4.61 |      12 |
| Wyoming              |     20.54 |       20.95 |    3.77 |      12 |
| Montana              |     20.12 |       19.70 |    2.79 |      12 |
| Missouri             |     20.10 |       21.00 |    3.40 |      12 |
| Arkansas             |     19.65 |       19.80 |    2.52 |      12 |
| District of Columbia |     19.22 |       19.00 |    5.53 |      12 |

Ten states with the highest average mortality rates {.table
.caption-top}

``` r

# Lowest average mortality rates
tail(state_mortality, 10) %>%
  arrange(mean_rate) %>%
  kable(digits = 2,
        caption = "Ten states with the lowest average mortality rates")
```

| Location      | mean_rate | median_rate | sd_rate | n_years |
|:--------------|----------:|------------:|--------:|--------:|
| Massachusetts |      3.49 |        3.45 |    0.24 |      12 |
| Hawaii        |      3.75 |        3.85 |    0.94 |      12 |
| Rhode Island  |      4.20 |        4.35 |    0.83 |      12 |
| New York      |      4.58 |        4.40 |    0.61 |      12 |
| New Jersey    |      4.95 |        5.10 |    0.49 |      12 |
| Connecticut   |      5.59 |        5.30 |    0.73 |      12 |
| California    |      8.02 |        7.90 |    0.75 |      12 |
| Minnesota     |      8.32 |        8.15 |    1.12 |      12 |
| New Hampshire |      9.38 |        9.45 |    1.20 |      12 |
| Iowa          |      9.49 |        9.15 |    1.67 |      12 |

Ten states with the lowest average mortality rates {.table .caption-top}

``` r

ggplot(state_mortality,
       aes(x = reorder(Location, mean_rate),
           y = mean_rate)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Average Firearm Mortality Rates by State",
    x = "State",
    y = "Average firearm mortality rate"
  ) +
  theme_minimal()
```

![](cdfirearmmortality_files/figure-html/unnamed-chunk-10-1.png)

This comparison highlights geographic variation in firearm mortality.
Differences between states may reflect a combination of demographic,
socioeconomic, geographic, and policy-related factors.

## Statistical analysis

To evaluate whether firearm mortality rates have increased or decreased
over time, an exploratory linear regression is fitted.

The outcome is the annual average firearm mortality rate across states,
and the predictor is calendar year.

``` r

mortality_trend_model <- lm(
  mean_rate ~ YEAR,
  data = annual_mortality
)

summary(mortality_trend_model)
```


    Call:
    lm(formula = mean_rate ~ YEAR, data = annual_mortality)

    Residuals:
        Min      1Q  Median      3Q     Max
    -1.3106 -0.6020 -0.1658  0.7452  1.7571

    Coefficients:
                 Estimate Std. Error t value Pr(>|t|)
    (Intercept) -564.0920   111.5782  -5.056 0.000495 ***
    YEAR           0.2864     0.0553   5.180 0.000413 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 0.9411 on 10 degrees of freedom
    Multiple R-squared:  0.7285,    Adjusted R-squared:  0.7013
    F-statistic: 26.83 on 1 and 10 DF,  p-value: 0.0004132

The estimated coefficient for year represents the average annual change
in the state-averaged firearm mortality rate.

A positive coefficient suggests an increasing trend, whereas a negative
coefficient suggests a decreasing trend.

``` r

# Extract regression results
trend_results <- data.frame(
  Estimate = coef(mortality_trend_model),
  p_value = summary(mortality_trend_model)$coefficients[, 4]
)

kable(
  trend_results,
  digits = 4,
  caption = "Linear regression results for firearm mortality trends"
)
```

|             |  Estimate | p_value |
|:------------|----------:|--------:|
| (Intercept) | -564.0920 |   5e-04 |
| YEAR        |    0.2864 |   4e-04 |

Linear regression results for firearm mortality trends {.table
.caption-top}

This regression provides an exploratory assessment of the overall
temporal pattern. It does not establish why mortality rates change over
time.

## Findings and interpretation

The analysis provides two complementary perspectives on firearm
mortality in the United States.

First, the annual summaries and time-series visualization describe
whether average state-level mortality rates have increased or decreased
over the observed period.

Second, the state-level summaries identify geographic differences in
firearm mortality rates.

The regression analysis provides an estimate of the direction and
magnitude of the average temporal trend.

These findings should be interpreted as descriptive associations rather
than evidence of causal relationships.

## Limitations

Several limitations should be considered when interpreting these
results.

1.  **Geographic differences:** State-level mortality rates may reflect
    differences in population characteristics, socioeconomic conditions,
    urbanization, and other factors.

2.  **Unequal state populations:** The annual average gives each state
    equal weight. It does not represent the population-weighted national
    mortality rate.

3.  **Unmeasured confounding:** This analysis does not adjust for
    demographic or socioeconomic factors that may influence firearm
    mortality.

4.  **Temporal trends:** A simple linear regression assumes a linear
    relationship between year and mortality rate. Actual trends may be
    nonlinear.

5.  **Ecological interpretation:** Because the analysis uses state-level
    data, findings cannot be used to make conclusions about
    individual-level firearm mortality risk.

## Conclusion

This analysis describes geographic and temporal patterns in firearm
mortality across the United States.

Examining variation across states and over time provides useful context
for understanding the public health burden of firearm-related deaths.

Future research could investigate whether differences in state firearm
legislation are associated with differences in firearm mortality rates.
