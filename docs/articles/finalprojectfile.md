# Mira Devgan - BST 260 Final Project

## Dataset 1: cdcfiremort

### Introduction

Firearm mortality is an important public health issue in the United
States, and understanding geographic and temporal differences in firearm
mortality can help identify patterns in firearm-related deaths. However,
firearm mortality rates are not distributed equally across states, and
these rates may change over time. In this analysis, I used CDC data to
investigate differences in firearm mortality rates across states and
over time.

### Research Question

How have firearm mortality rates varied across US states and changed
over time?

### Data Processing

The main variables used in this analysis are:

- Year: Calendar year of observation.
- Location: State or geographic location.
- Death.rate: Firearm mortality rate.
- Deaths.: Number of firearm-related deaths.

Before conducting the analysis, I checked the data for missing values,
duplicate observations, and variable types.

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
mortality <- cdcfiremort
mortality$YEAR <- as.numeric(as.character(mortality$YEAR))
mortality$Death.Rate <- as.numeric(as.character(mortality$Death.Rate))
mortality$Deaths. <- as.numeric(as.character(mortality$Deaths.))
colSums(is.na(mortality))
```

          YEAR   Location Death.Rate    Deaths.        URL
             0          0          0          0          0 

``` r

sum(duplicated(mortality[c("YEAR", "Location")]))
```

    [1] 0

### Exploratory Data Analysis

For comparisons between states, I focused on the 50 US states and the
District of Columbia. First, I calculated summary statistics for firearm
mortality rates across all state-year observations. I also calculated
average firearm mortality rate across states for each year. Each year
was given the same weight, despite population size.

``` r

us_states <- c(state.name, "District of Columbia")
mortality_states <- mortality |>
  filter(Location %in% us_states) |>
  filter(!is.na(YEAR), !is.na(Death.Rate))
summary(mortality_states$Death.Rate)
```

       Min. 1st Qu.  Median    Mean 3rd Qu.    Max.
       2.10   10.40   13.50   13.85   17.32   33.90 

``` r

annual_mortality <- mortality_states  |>
  group_by(YEAR) |>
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

![](finalprojectfile_files/figure-html/unnamed-chunk-2-1.png)

The annual averages show an overall increase in firearm mortality rates
across states during the time period, although the pattern was not
consistently upward. The mean rate increased from 11.06 in 2005 to 16.52
in 2021, and affter reaching this peak, the average declined to 14.61 by
2024. Despite this recent decline, the 2024 average remained
approximately 32% higher than the 2005 average.

The standard deviation across states also increased from 4.30 in 2005 to
6.85 in 2021. This suggests that differences in firearm mortality rates
across states became more pronounced during the period when the overall
average was increasing. The decline in the average rate indicates that
firearm mortality did not continue increasing through 2024, although the
rate remained higher compared to the beginning of the observed period.

Overall, these findings suggest a substantial increase in firearm
mortality during the time period, followed by a more recent decline.
However, the pattern also highlights why it is important to examine
changes over time rather than assuming that mortality rates follow a
consistent linear trend.

Next, I calculated state-level average mortality rates across all
available years.

``` r

state_mortality <- mortality_states |>
  group_by(Location) |>
  summarise(
    mean_rate = mean(Death.Rate, na.rm = TRUE),
    median_rate = median(Death.Rate, na.rm = TRUE),
    sd_rate = sd(Death.Rate, na.rm = TRUE),
    n_years = n_distinct(YEAR),
    .groups = "drop"
  ) |>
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

``` r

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

![](finalprojectfile_files/figure-html/unnamed-chunk-3-1.png)

The state-level averages demonstrate substantial geographic variation in
firearm mortality. Mississippi had the highest average rate across the
observed years (24.32), followed by Louisiana (23.27) and Alaska
(22.69). In contrast, Massachusetts had the lowest average rate (3.49),
followed by Hawaii (3.75) and Rhode Island (4.20). The average rate in
Mississippi was nearly seven times the average rate in Massachusetts,
which shows the considerable differences in firearm mortality across
geographic areas.

There are noticeable higher average rates among several Southern states,
including Mississippi, Louisiana, Alabama, and Arkansas. However, this
pattern is not uniform across the country, as states such as Alaska,
Wyoming, and Montana also appear among those with higher rates. At the
lower end of the distribution, several Northeastern states, including
Massachusetts, Rhode Island, New York, and New Jersey, have
comparatively low average rates.

These differences suggest that firearm mortality is not evenly
distributed geographically. State-level comparisons alone cannot explain
why these differences exist. They may reflect a combination of
demographic, socioeconomic, geographic, and policy-related factors that
are not examined in this analysis.

### Statistical Analysis

To evaluate whether firearm mortality rates have increased or decreased
over time, I fit a linear regression, where the outcome is the annual
average firearm mortality rate across states, and the predictor is year.
The estimated coefficient for year represents the average annual change
in the state-averaged firearm mortality rate, and a positive coefficient
suggests an increasing trend, while a negative coefficient suggests a
decreasing trend.

``` r

mortality_trend_model <- lm(mean_rate ~ YEAR,data = annual_mortality)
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

``` r

confint(mortality_trend_model)
```

                      2.5 %       97.5 %
    (Intercept) -812.703825 -315.4802633
    YEAR           0.163212    0.4096258

The linear regression estimated a positive association between calendar
year and the annual average firearm mortality rate (β = 0.286, SE =
0.055, p = 0.0004). This indicates that the state-averaged mortality
rate increased by approximately 0.29 rate units per year on average over
the observed period. The association was statistically significant, and
the model had an R-squared of 0.729, meaning that approximately 72.9% of
the observed variation in annual average rates was explained by the
linear relationship with year.

Although the regression supports an overall increasing trend, the annual
averages also show that mortality peaked in 2021 and declined afterward.
Therefore, the positive regression coefficient should be interpreted as
an average trend across the full observation period rather than evidence
that mortality increased every year. The model also uses only 12
observed annual averages, with a gap between 2005 and 2014, so we should
interpret the trend cautiously.

### Findings

This analysis provides two perspectives on firearm mortality in the
United States. The annual summaries and describe whether average
state-level mortality rates have increased or decreased over the
observed period, and the state-level summaries identify geographic
differences in firearm mortality rates. The regression analysis provides
an estimate of the direction and magnitude of the average trend. In all,
these findings should be interpreted as associations rather than
evidence of causal relationships.

### Limitations

Several limitations should be considered when interpreting these
results:

- Geographic differences: State-level mortality rates may reflect
  differences in population characteristics, socioeconomic conditions,
  urbanization, and other factors.
- State populations: The annual average gives each state equal weight.
  It does not represent the population-weighted national mortality rate.
- Unmeasured confounding: This analysis does not adjust for demographic
  or socioeconomic factors that may influence firearm mortality.

Additionally, the dataset contains observations for 2005 and 2014–2024,
but does not include the years from 2006 through 2013. Therefore, the
analysis cannot describe annual changes throughout the entire period.
This gap also limits the ability of the linear regression to
characterize the full pattern.

### Conclusion

This analysis describes patterns in firearm mortality across the United
States. Examining variation across states and over time provides useful
context for understanding the public health burden of firearm-related
deaths.

## Dataset 2: gunleg

### Introduction

Firearm legislation varies across the United States, with states
adopting laws that differ in how they regulate firearm access and use.
Understanding how these changes are distributed can provide useful
context for examining differences in firearm policy across states. In
this analysis, I use the RAND State Firearm Law Database to examine the
distribution of recorded restrictive and permissive firearm law entries
across US states. Rather than measuring the overall strictness of each
state’s firearm laws, I focus on the relative balance of recorded
legislative changes classified as restrictive or permissive.

### Research Question

How does the balance of restrictive and permissive firearm legislation
vary across US states?

### Data Processing

The data come from the RAND State Firearm Law Database, which documents
firearm laws across US states and the District of Columbia.

The dataset contains information about individual firearm law records,
including:

- State: the state associated with the law.
- Law.Class: the subject or category of the law, such as background
  checks, minimum age requirements, or waiting periods.
- Effect: whether the law is classified as restrictive or permissive.
- Effective.Date.Year: the year the law took effect, when available.

I cleaned the data to only include “restrictive” and “permissive” values
for Effect.

``` r

library(dplyr)
library(ggplot2)
library(tidyr)
library(knitr)
library(scales)
data("gunleg", package = "finalproject")
legislation <- gunleg |>
  mutate(
    State = trimws(as.character(State)),
    Effect = trimws(as.character(Effect))
  ) |>
  mutate(
    Effect = case_when(
      tolower(Effect) == "restrictive" ~ "Restrictive",
      tolower(Effect) == "permissive" ~ "Permissive",
      TRUE ~ NA_character_
    )
  ) |>
  filter(
    !is.na(State),
    State != "",
    !is.na(Effect)
  )
dim(legislation)
```

    [1] 1902   23

``` r

table(legislation$Effect)
```


     Permissive Restrictive
            440        1462 

``` r

length(unique(legislation$State))
```

    [1] 51

### Exploratory Data Analysis

I first calculated the total number and percentage of recorded entries
classified as restrictive and permissive.

``` r

overall_summary <- legislation |>
  count(Effect, name = "Number of entries") |>
  mutate(
    Percentage = 100 * `Number of entries` / sum(`Number of entries`)
  )

kable(
  overall_summary,
  digits = 1,
  caption = "Overall Distribution of Restrictive and Permissive Entries"
)
```

| Effect      | Number of entries | Percentage |
|:------------|------------------:|-----------:|
| Permissive  |               440 |       23.1 |
| Restrictive |              1462 |       76.9 |

Overall Distribution of Restrictive and Permissive Entries {.table
.caption-top}

Across all 1,902 recorded entries, 1,462 (76.9%) were classified as
restrictive, while 440 (23.1%) were classified as permissive. Thus,
restrictive entries accounted for approximately three-quarters of the
observations in the database and were more than three times as common as
permissive entries. This suggests that, within the recorded database
entries, changes classified as increasing firearm restrictions were
substantially more common than changes classified as easing
restrictions. However, this does not necessarily mean that the overall
firearm policy environment is restrictive in every state.

Next, I calculated the number of restrictive and permissive entries for
each state.

``` r

state_legislation <- legislation |>
  count(State, Effect) |>
  pivot_wider(
    names_from = Effect,
    values_from = n,
    values_fill = 0
  )

if (!"Restrictive" %in% names(state_legislation)) {
  state_legislation$Restrictive <- 0
}
if (!"Permissive" %in% names(state_legislation)) {
  state_legislation$Permissive <- 0
}

state_legislation <- state_legislation |>
  mutate(
    Total = Restrictive + Permissive,
    restrictive_percentage = if_else(
      Total > 0,
      100 * Restrictive / Total,
      NA_real_
    ),
    permissive_percentage = if_else(
      Total > 0,
      100 * Permissive / Total,
      NA_real_
    )
  ) |>
  arrange(desc(Total))

kable(
  head(state_legislation, 10),
  digits = 1,
  caption = "Ten States with the Most Recorded Firearm Law Entries"
)
```

| State | Permissive | Restrictive | Total | restrictive_percentage | permissive_percentage |
|:---|---:|---:|---:|---:|---:|
| California | 8 | 73 | 81 | 90.1 | 9.9 |
| Hawaii | 14 | 62 | 76 | 81.6 | 18.4 |
| Illinois | 6 | 58 | 64 | 90.6 | 9.4 |
| Connecticut | 9 | 54 | 63 | 85.7 | 14.3 |
| Massachusetts | 5 | 55 | 60 | 91.7 | 8.3 |
| New York | 4 | 55 | 59 | 93.2 | 6.8 |
| New Jersey | 6 | 52 | 58 | 89.7 | 10.3 |
| District of Columbia | 8 | 49 | 57 | 86.0 | 14.0 |
| Washington | 7 | 43 | 50 | 86.0 | 14.0 |
| Colorado | 7 | 40 | 47 | 85.1 | 14.9 |

Ten States with the Most Recorded Firearm Law Entries {.table
.caption-top}

The number of recorded firearm law entries varied across states.
California had the largest number of entries (81), followed by Hawaii
(76) and Illinois (64). Among these ten jurisdictions, restrictive
entries made up a substantial majority of the recorded observations,
ranging from 81.6% in Hawaii to 93.2% in New York. Importantly, the
number of entries and the percentage classified as restrictive measure
different things in the data. For example, California had the largest
total number of entries, but New York had the highest restrictive
percentage. This distinction suggests that the volume of documented
legal changes and the balance between restrictive and permissive changes
should be analyzed separately.

Then, I calculated summary statistics describing how the number and
percentage of restrictive and permissive entries vary across states.

``` r

state_summary <- state_legislation %>%
  summarise(
    Number_of_states = n(),
    Mean_restrictive = mean(Restrictive),
    Median_restrictive = median(Restrictive),
    Mean_permissive = mean(Permissive),
    Median_permissive = median(Permissive),
    Mean_restrictive_percentage = mean(restrictive_percentage, na.rm = TRUE),
    Median_restrictive_percentage = median(restrictive_percentage, na.rm = TRUE)
  )

kable(
  state_summary,
  digits = 1,
  caption = "Summary Statistics Across States"
)
```

| Number_of_states | Mean_restrictive | Median_restrictive | Mean_permissive | Median_permissive | Mean_restrictive_percentage | Median_restrictive_percentage |
|---:|---:|---:|---:|---:|---:|---:|
| 51 | 28.7 | 23 | 8.6 | 8 | 73.8 | 74.1 |

Summary Statistics Across States {.table .caption-top}

The mean restrictive percentage across states was 73.8%, while the
overall proportion across all recorded entries was 76.9%. These values
differ because they use different weighting approaches. The overall
percentage gives greater weight to states with more recorded entries,
whereas the mean state percentage gives each equal weight regardless of
its number of observations. The higher overall percentage suggests that
states with larger numbers of recorded entries contributed a somewhat
higher proportion of restrictive entries to the pooled dataset.

The following graph shows the number of recorded restrictive and
permissive entries across states.

``` r

state_legislation_long <- state_legislation |>
  select(State, Restrictive, Permissive) |>
  pivot_longer(
    cols = c(Restrictive, Permissive),
    names_to = "Effect",
    values_to = "Count"
  )

ggplot(
  state_legislation_long,
  aes(
    x = reorder(State, Count),
    y = Count,
    fill = Effect
  )
) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Restrictive and Permissive Firearm Law Entries by State",
    x = "State",
    y = "Number of recorded entries",
    fill = "Classification"
  ) +
  theme_minimal()
```

![](finalprojectfile_files/figure-html/unnamed-chunk-9-1.png)

The distribution of recorded entries differs considerably across states,
both in the total number of observations and in the relative
contribution of restrictive and permissive entries. Several states,
including California, Hawaii, Illinois, and Connecticut, have
comparatively large numbers of recorded entries. However, restrictive
entries account for a larger share of the total in these states.

The graph also illustrates why examining total counts alone can be
misleading. A state may have a high number of restrictive entries simply
because it has more documented entries overall. Comparing the
proportions of restrictive and permissive entries provides an additional
perspective by accounting for the total number of recorded observations
within each state. For this reason, the percentage-based comparison is
useful alongside the raw counts.

The following graph compares the percentage of each state’s recorded
entries that are classified as restrictive.

``` r

ggplot(
  state_legislation,
  aes(
    x = reorder(State, restrictive_percentage),
    y = restrictive_percentage
  )
) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    labels = label_percent(scale = 1)
  ) +
  labs(
    title = "Percentage of Recorded Firearm Law Entries Classified as Restrictive",
    x = "State",
    y = "Restrictive entries (%)"
  ) +
  theme_minimal()
```

![](finalprojectfile_files/figure-html/unnamed-chunk-10-1.png)

The percentage comparison reveals substantial variation in the
composition of recorded firearm law entries across states. New York had
the highest proportion of restrictive entries (93.2%), followed by
Massachusetts (91.7%) and Illinois (90.6%). At the other end of the
distribution, Georgia had the lowest proportion (56.7%), followed by
Missouri and South Dakota (both approximately 57.1%). Even in the states
with the lowest restrictive percentages, restrictive entries still
accounted for more than half of the recorded observations. This suggests
that restrictive entries were the majority classification across all
states represented in the analysis, although the extent of that majority
varied considerably.

The difference between New York and Georgia was approximately 36.5
percentage points. This demonstrates that, despite the overall
predominance of restrictive entries in the database, the balance between
restrictive and permissive entries was not uniform across states. These
findings show significant geographic variation in the direction of
recorded legislative changes.

The following tables identify states with the highest and lowest
percentages of restrictive entries.

``` r

highest_restrictive <- state_legislation %>%
  arrange(desc(restrictive_percentage)) %>%
  select(
    State,
    Restrictive,
    Permissive,
    Total,
    restrictive_percentage
  ) %>%
  head(5)

lowest_restrictive <- state_legislation %>%
  arrange(restrictive_percentage) %>%
  select(
    State,
    Restrictive,
    Permissive,
    Total,
    restrictive_percentage
  ) %>%
  head(5)

kable(
  highest_restrictive,
  digits = 1,
  caption = "Five States with the Highest Restrictive Percentages"
)
```

| State         | Restrictive | Permissive | Total | restrictive_percentage |
|:--------------|------------:|-----------:|------:|-----------------------:|
| New York      |          55 |          4 |    59 |                   93.2 |
| Massachusetts |          55 |          5 |    60 |                   91.7 |
| Illinois      |          58 |          6 |    64 |                   90.6 |
| Delaware      |          38 |          4 |    42 |                   90.5 |
| California    |          73 |          8 |    81 |                   90.1 |

Five States with the Highest Restrictive Percentages {.table
.caption-top}

``` r

kable(
  lowest_restrictive,
  digits = 1,
  caption = "Five States with the Lowest Restrictive Percentages"
)
```

| State        | Restrictive | Permissive | Total | restrictive_percentage |
|:-------------|------------:|-----------:|------:|-----------------------:|
| Georgia      |          17 |         13 |    30 |                   56.7 |
| Missouri     |          20 |         15 |    35 |                   57.1 |
| South Dakota |          12 |          9 |    21 |                   57.1 |
| Mississippi  |          15 |         11 |    26 |                   57.7 |
| Montana      |          11 |          8 |    19 |                   57.9 |

Five States with the Lowest Restrictive Percentages {.table
.caption-top}

Comparing the states at the two ends of the distribution provides a
clearer picture of this geographic variation. In New York, 55 of 59
recorded entries (93.2%) were restrictive, compared with 17 of 30
entries (56.7%) in Georgia. Although both states had more restrictive
than permissive entries, the balance of the two are highly different.
These comparisons should be interpreted with consideration of the number
of recorded entries in each state, since percentages based on smaller
totals may be more sensitive to individual observations.

### Findings

This analysis describes geographic variation in the balance of
restrictive and permissive firearm law entries recorded in the RAND
database. The state-level counts show how many entries fall into each
classification, while the percentage comparison provides a measure of
the relative composition of each state’s recorded entries.

I found that a state with a larger number of restrictive entries does
not necessarily have a higher percentage of restrictive entries.
Similarly, I found that the total number of entries should not be
interpreted as a direct measure of how strict a state’s firearm laws
are. In all, the results are descriptive and do not establish whether
restrictive or permissive firearm legislation causes differences in
firearm mortality or other outcomes.

### Limitations

Several limitations should be considered when interpreting these
results:

- All entries are not unique: The dataset may include multiple records
  associated with a law or changes to existing laws. Therefore, counts
  represent database entries rather than necessarily distinct laws.
- Strength of firearm regulation is not measured: Each entry is
  classified as restrictive or permissive, but laws may differ
  substantially in their scope, implementation, and practical impact.
- The number of recorded entries could vary across states: Differences
  in database coverage and the number of documented laws may influence
  state-level comparisons.

### Conclusion

The RAND State Firearm Law Database provides a way to describe how
recorded restrictive and permissive firearm law entries are distributed
across states. By comparing both the number and percentage of entries in
each classification, this analysis highlights differences in the
composition of recorded firearm legislation across jurisdictions.

## Overall Discussion

Together, these analyses describe two different aspects of
firearm-related patterns across the United States. The CDC analysis
demonstrates substantial geographic variation in firearm mortality
rates, as well as an overall increase in the average state-level rate
during the time period, followed by a decline after 2021. The RAND
analysis demonstrates that restrictive firearm law entries account for
the majority of recorded legislative changes, although the relative
balance of restrictive and permissive entries varies considerably across
states.

These findings provide complementary context for understanding firearm
policy and firearm mortality in the United States. The two datasets were
analyzed separately, but a super interesting future project would be to
compare the results from both datasets, trying to infer whether firearm
mortality and firearm laws are related (the analysis would of course
need to be done with caution and with confounding and batch effects in
mind).

## Sources

Kalesan et al. (2016): `[@kalesan2016]`

Schell et al. (2020): `[@schell2020]`
