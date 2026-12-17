# proposal

## To: BST260 Teaching Team, Fall 2026

For my project, I would like to look at the CDC Firearm Mortality and
RAND Gun Legislation Database datasets.

## Research Question

Are differences in state firearm legislation associated with differences
in state firearm mortality rates?

## Specification of unit analysis and population

The unit of analysis will be state-year. It will contain all 50 states
and the years will span 2014-2024.

## Definition of exposure variables

The exposure variable will be the number of new restrictive and
permissive firearm laws in each state for each year, from the gunleg
dataset. If a state is missing a law or doesn’t have any laws that took
effect in a year, the count will be coded as 0.

## Specification of outcome variables

The outcome variable will be the firearm mortality rate in each state,
from the cdcfiremort dataset. This is a continuous variable.

## Specification of confounders

Some possible confounders are specific distributions of the state
populations, like age, sex, socioeconomic status, and living area (urban
vs rural). If these factors differ greatly in states, it could affect
law decisions and firearm mortality rates. However, these might be
challenging to measure since they are not included in the datasets
explicitly.

Kalesan et al. (2016): `[@kalesan2016]`

Schell et al. (2020): `[@schell2020]`
