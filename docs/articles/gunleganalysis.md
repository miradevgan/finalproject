# Restrictive and Permissive Firearm Legislation Across States

## 1 Research question

How does the balance of restrictive and permissive firearm legislation
vary across US states?

Firearm laws differ across states, and these differences may reflect
variation in how states regulate firearm access, possession, and use.
Some laws impose restrictions on firearm ownership or access, while
others expand the circumstances under which firearms may be carried or
possessed.

This analysis uses the RAND State Firearm Law Database to describe the
distribution of recorded restrictive and permissive firearm law entries
across states. The goal is to examine how the balance between these two
classifications varies geographically.

## 2 Data source

The data come from the RAND State Firearm Law Database, which documents
firearm laws across US states and the District of Columbia.

The dataset contains information about individual firearm law records,
including:

- State: the state associated with the law.
- Law.Class: the subject or category of the law, such as background
  checks, minimum age requirements, or waiting periods.
- Effect: whether the law is classified as restrictive or permissive.
- Effective.Date.Year: the year the law took effect, when available.
- Effect-related information and other contextual details.

For this analysis, `Effect` is used to distinguish restrictive from
permissive laws. `Law.Class` describes the type of law and is not the
restrictive/permissive classification.

The analysis counts recorded law entries rather than attempting to
identify unique statutes. Consequently, counts should be interpreted as
the number of entries in the database, not necessarily the number of
distinct laws currently in effect.

## 3 Load packages and data

``` r

library(dplyr)
library(ggplot2)
library(tidyr)
library(knitr)
library(scales)

data("gunleg", package = "finalproject")
```

## 4 Inspect the original dataset

First, examine the dataset dimensions and the available classifications.

``` r

# Dataset dimensions
dim(gunleg)
```

    [1] 1902   23

``` r

# Number of records by classification
table(gunleg$Effect, useNA = "ifany")
```


     Permissive Restrictive
            440        1462 

``` r

# Number of records by law category
sort(table(gunleg$Law.Class), decreasing = TRUE)
```


                                      minimum age
                                              378
                                background checks
                                              265
                             prohibited possessor
                                              243
                       firearm sales restrictions
                                              159
                carrying a concealed weapon (ccw)
                                              142
                                  castle doctrine
                                              123
                                   waiting period
                                              111
                   firearms in college/university
                                               81
                    local laws preempted by state
                                               64
                               permit to purchase
                                               46
                                       open carry
                                               42
                                   dealer license
                                               41
                                child access laws
                                               39
    firearm removal at scene of domestic violence
                                               36
    required reporting of lost or stolen firearms
                                               34
                             untraceable firearms
                                               26
                                     registration
                                               23
                                  gun trafficking
                                               22
                         safety training required
                                               16
            firearms in K-12 educational settings
                                               11 

``` r

# Number of states represented
length(unique(gunleg$State))
```

    [1] 51

The dataset contains 1,902 recorded entries and includes both state and
District of Columbia records.

## 5 Clean the data

The `Effect` variable contains the restrictive and permissive
classifications. Other values, if present, are excluded from this
particular analysis.

State names and classification labels are standardized to avoid
inconsistencies caused by capitalization or extra spaces.

``` r

legislation <- gunleg %>%
  mutate(
    State = trimws(as.character(State)),
    Effect = trimws(as.character(Effect))
  ) %>%
  mutate(
    Effect = case_when(
      tolower(Effect) == "restrictive" ~ "Restrictive",
      tolower(Effect) == "permissive" ~ "Permissive",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(
    !is.na(State),
    State != "",
    !is.na(Effect)
  )

# Check cleaned data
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

## 6 Descriptive statistics

### 6.1 Overall distribution

Calculate the total number and percentage of recorded entries classified
as restrictive and permissive.

``` r

overall_summary <- legislation %>%
  count(Effect, name = "Number of entries") %>%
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

This table provides an overview of how the database’s recorded entries
are divided between the two classifications.

### 6.2 Distribution across states

Next, calculate the number of restrictive and permissive entries for
each state.

``` r

state_legislation <- legislation %>%
  count(State, Effect) %>%
  pivot_wider(
    names_from = Effect,
    values_from = n,
    values_fill = 0
  )

# Ensure both classification columns exist
if (!"Restrictive" %in% names(state_legislation)) {
  state_legislation$Restrictive <- 0
}

if (!"Permissive" %in% names(state_legislation)) {
  state_legislation$Permissive <- 0
}

state_legislation <- state_legislation %>%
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
  ) %>%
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

### 6.3 Summary across states

Calculate summary statistics describing how the number and percentage of
restrictive and permissive entries vary across states.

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

## 7 Visualizations

### 7.1 Restrictive and permissive entries by state

The first graph compares the number of recorded restrictive and
permissive entries across states.

``` r

state_legislation_long <- state_legislation %>%
  select(State, Restrictive, Permissive) %>%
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

![](gunleganalysis_files/figure-html/unnamed-chunk-7-1.png)

This graph shows both the total number of recorded entries and the
relative contribution of restrictive and permissive classifications in
each state.

### 7.2 Percentage of entries classified as restrictive

The second graph compares the percentage of each state’s recorded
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

![](gunleganalysis_files/figure-html/unnamed-chunk-8-1.png)

This graph focuses on the composition of each state’s recorded entries
rather than the total number of entries. A higher percentage indicates
that a larger share of the state’s recorded entries are classified as
restrictive.

## 8 Identifying states with the highest and lowest restrictive percentages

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

These comparisons describe the relative distribution of recorded
entries. They should be interpreted alongside the total number of
entries in each state, since percentages based on small numbers of
records may be less stable.

## 9 Interpretation

This analysis describes geographic variation in the balance of
restrictive and permissive firearm law entries recorded in the RAND
database.

The state-level counts show how many entries fall into each
classification, while the percentage comparison provides a measure of
the relative composition of each state’s recorded entries.

A state with a larger number of restrictive entries does not necessarily
have a higher percentage of restrictive entries. Similarly, the total
number of entries should not be interpreted as a direct measure of how
strict a state’s firearm laws are.

The results are descriptive and do not establish whether restrictive or
permissive firearm legislation causes differences in firearm mortality
or other outcomes.

## 10 Limitations

Several limitations should be considered when interpreting these
findings.

1.  **Recorded entries are not necessarily unique statutes.** The
    dataset may include multiple records associated with a law or
    changes to existing laws. Therefore, counts represent database
    entries rather than necessarily distinct laws.

2.  **The analysis does not measure the strength of firearm
    regulation.** Each entry is classified as restrictive or permissive,
    but laws may differ substantially in their scope, implementation,
    and practical impact.

3.  **The number of recorded entries may vary across states.**
    Differences in database coverage and the number of documented laws
    may influence state-level comparisons.

4.  **The analysis is descriptive.** It does not establish causal
    relationships between firearm legislation and firearm-related
    outcomes.

5.  **The analysis includes the District of Columbia.** It is not a
    state, so its inclusion should be kept in mind when interpreting the
    geographic comparisons.

## 11 Conclusion

The RAND State Firearm Law Database provides a way to describe how
recorded restrictive and permissive firearm law entries are distributed
across states.

By comparing both the number and percentage of entries in each
classification, this analysis highlights differences in the composition
of recorded firearm legislation across jurisdictions. These descriptive
findings provide context for further research examining the relationship
between firearm legislation and firearm mortality.
