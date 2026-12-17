
# ============================================================
# BST 260 FINAL PROJECT
# Exploring CDC firearm mortality and RAND gun legislation data
#
# Research question:
# Are differences in state firearm legislation associated
# with differences in state firearm mortality rates?
#
# Study period: 2014-2024
# Unit of analysis: State-year
# ============================================================


# ------------------------------------------------------------
# 1. Load the datasets
# ------------------------------------------------------------

# Load the RAND gun legislation dataset
rand_data <- new.env()
load("data/gunleg.rda", envir = rand_data)
gunleg <- rand_data$gunleg

# Load the CDC firearm mortality dataset
cdc_data <- new.env()
load("data/cdcfiremort.rda", envir = cdc_data)
cdcfiremort <- cdc_data$cdcfiremort


# ------------------------------------------------------------
# 2. Inspect the datasets
# ------------------------------------------------------------

# Check dimensions
dim(gunleg)
dim(cdcfiremort)

# Check column names
names(gunleg)
names(cdcfiremort)

# Check variable types
str(gunleg)
str(cdcfiremort)

# Look at the first few rows
head(gunleg)
head(cdcfiremort)

# Check summary statistics
summary(gunleg)
summary(cdcfiremort)


# ------------------------------------------------------------
# 3. Examine the CDC mortality data
# ------------------------------------------------------------

# Which years are available?
sort(unique(cdcfiremort$YEAR))

# How many observations are there per year?
table(cdcfiremort$YEAR)

# Which states and locations are included?
sort(unique(cdcfiremort$Location))

# Check the distribution of firearm mortality rates
summary(cdcfiremort$Death.Rate)

# Check for missing values
colSums(is.na(cdcfiremort))


# ------------------------------------------------------------
# 4. Examine the RAND legislation data
# ------------------------------------------------------------

# What years are covered by the legislation dataset?
range(gunleg$Effective.Date.Year, na.rm = TRUE)

# How many records are there for each type of change?
table(gunleg$Type.of.Change, useNA = "ifany")

# How many records are restrictive versus permissive?
table(gunleg$Effect, useNA = "ifany")

# Cross-tabulate type of change and effect
table(
  gunleg$Type.of.Change,
  gunleg$Effect,
  useNA = "ifany"
)

# Check for missing values in important variables
colSums(is.na(gunleg[
  ,
  c("State",
    "Effect",
    "Type.of.Change",
    "Effective.Date.Year")
]))


# ------------------------------------------------------------
# 5. Restrict RAND data to the study period (2014-2024)
# ------------------------------------------------------------

gunleg_period <- subset(
  gunleg,
  Effective.Date.Year >= 2014 &
    Effective.Date.Year <= 2024
)

# How many records fall within the study period?
nrow(gunleg_period)

# What types of changes occurred during this period?
table(gunleg_period$Type.of.Change, useNA = "ifany")

# How many restrictive and permissive changes occurred?
table(gunleg_period$Effect, useNA = "ifany")

# Cross-tabulate the type of change and effect
table(
  gunleg_period$Type.of.Change,
  gunleg_period$Effect,
  useNA = "ifany"
)


# ------------------------------------------------------------
# 6. Inspect repeals separately
# ------------------------------------------------------------

# Display all repeals during the study period
repeals <- subset(
  gunleg_period,
  Type.of.Change == "Repeal",
  select = c(
    State,
    Law.ID,
    Law.Class,
    Effect,
    Effective.Date.Year,
    Content,
    Additional.Context.and.Notes
  )
)

View(repeals)

# This helps us understand what the Effect variable means
# for repealed laws before deciding how to count them.


# ------------------------------------------------------------
# 7. Inspect modifications separately
# ------------------------------------------------------------

# Display all modifications during the study period
modifications <- subset(
  gunleg_period,
  Type.of.Change == "Modify",
  select = c(
    State,
    Law.ID,
    Law.Class,
    Effect,
    Effective.Date.Year,
    Content,
    Additional.Context.and.Notes
  )
)

View(modifications)


# ------------------------------------------------------------
# 8. Examine newly implemented laws by year
# ------------------------------------------------------------

# Keep only laws that were implemented
implementations <- subset(
  gunleg_period,
  Type.of.Change == "Implement"
)

# Count restrictive and permissive implementations each year
table(
  implementations$Effective.Date.Year,
  implementations$Effect
)

# Count total implementations by year
table(implementations$Effective.Date.Year)

# Count implementations by state
sort(
  table(implementations$State),
  decreasing = TRUE
)


# ------------------------------------------------------------
# 9. Check which states appear in both datasets
# ------------------------------------------------------------

# List states in the RAND dataset
rand_states <- sort(unique(gunleg$State))

# List locations in the CDC dataset
cdc_states <- sort(unique(cdcfiremort$Location))

# Identify locations in CDC that are not in RAND
setdiff(cdc_states, rand_states)

# Identify locations in RAND that are not in CDC
setdiff(rand_states, cdc_states)

# These checks help us determine whether the datasets
# cover the same geographic units.


# ------------------------------------------------------------
# 10. Create state-year counts of implemented laws
# ------------------------------------------------------------

# For the initial exposure measure, count only newly
# implemented laws. Keep modifications and repeals separate
# until their meaning has been reviewed.

implementations <- subset(
  gunleg_period,
  Type.of.Change == "Implement" &
    Effect %in% c("Restrictive", "Permissive")
)

# Count restrictive and permissive implementations
# for each state and year.
#
# reshape() creates one row per state-year, with separate
# columns for restrictive and permissive counts.

law_counts <- as.data.frame(
  table(
    State = implementations$State,
    Year = implementations$Effective.Date.Year,
    Effect = implementations$Effect
  )
)

# Rename the count column
names(law_counts)[4] <- "Number"

# Convert the table into separate restrictive and
# permissive columns.
law_counts_wide <- reshape(
  law_counts,
  idvar = c("State", "Year"),
  timevar = "Effect",
  direction = "wide"
)

# Rename the columns
names(law_counts_wide) <- sub(
  "^Number\\.",
  "",
  names(law_counts_wide)
)

# Replace missing counts with zero
if (!"Restrictive" %in% names(law_counts_wide)) {
  law_counts_wide$Restrictive <- 0
}

if (!"Permissive" %in% names(law_counts_wide)) {
  law_counts_wide$Permissive <- 0
}

law_counts_wide$Restrictive[
  is.na(law_counts_wide$Restrictive)
] <- 0

law_counts_wide$Permissive[
  is.na(law_counts_wide$Permissive)
] <- 0

# Make sure year is numeric
law_counts_wide$Year <- as.integer(
  as.character(law_counts_wide$Year)
)

# Keep the relevant columns
law_counts_wide <- law_counts_wide[
  ,
  c("State", "Year", "Restrictive", "Permissive")
]

# Inspect the resulting counts
head(law_counts_wide)
summary(law_counts_wide)


# ------------------------------------------------------------
# 11. Create a complete state-year grid
# ------------------------------------------------------------

# Use CDC locations as the starting point.
# This creates a row for every CDC location in every study year.

cdc_period <- subset(
  cdcfiremort,
  YEAR >= 2014 & YEAR <= 2024
)

state_year_grid <- expand.grid(
  State = sort(unique(cdc_period$Location)),
  Year = 2014:2024,
  stringsAsFactors = FALSE
)

# Check the number of rows
nrow(state_year_grid)


# ------------------------------------------------------------
# 12. Merge legislation counts with the complete grid
# ------------------------------------------------------------

# Match RAND state names to CDC location names.
# This first version assumes the names match exactly.
# We will inspect unmatched states before interpreting results.

state_year_laws <- merge(
  state_year_grid,
  law_counts_wide,
  by = c("State", "Year"),
  all.x = TRUE
)

# Replace missing law counts with zero.
# Here, zero means no matching implementation record
# in the RAND data for that state-year.
state_year_laws$Restrictive[
  is.na(state_year_laws$Restrictive)
] <- 0

state_year_laws$Permissive[
  is.na(state_year_laws$Permissive)
] <- 0

# Inspect the merged legislation dataset
head(state_year_laws)
dim(state_year_laws)


# ------------------------------------------------------------
# 13. Merge legislation data with CDC mortality data
# ------------------------------------------------------------

# Rename CDC columns so the state and year variables
# match the legislation dataset.

cdc_period$State <- cdc_period$Location
cdc_period$Year <- cdc_period$YEAR

# Merge the datasets by state and year
final_data <- merge(
  state_year_laws,
  cdc_period,
  by = c("State", "Year"),
  all.x = TRUE
)

# Keep the main variables in a readable order
final_data <- final_data[
  ,
  c(
    "State",
    "Year",
    "Restrictive",
    "Permissive",
    "Death.Rate",
    "Deaths."
  )
]

# Sort by state and year
final_data <- final_data[
  order(final_data$State, final_data$Year),
]

# Inspect the final dataset
head(final_data, 20)
dim(final_data)
str(final_data)


# ------------------------------------------------------------
# 14. Check the final dataset
# ------------------------------------------------------------

# How many observations are there?
nrow(final_data)

# How many unique states or locations?
length(unique(final_data$State))

# How many years?
sort(unique(final_data$Year))

# Check for missing values
colSums(is.na(final_data))

# Check whether any state-year combinations are duplicated
sum(duplicated(final_data[c("State", "Year")]))

# Summarize the variables
summary(final_data)

# Total restrictive and permissive implementations
sum(final_data$Restrictive)
sum(final_data$Permissive)

# Average annual mortality rate
mean(final_data$Death.Rate, na.rm = TRUE)


# ------------------------------------------------------------
# 15. Save the prepared dataset
# ------------------------------------------------------------

# Save a CSV copy for inspection
write.csv(
  final_data,
  "data/firearm_state_year.csv",
  row.names = FALSE
)

# Save an R data file for future analysis
save(
  final_data,
  file = "data/firearm_state_year.rda"
)

# ============================================================
# END OF SCRIPT
# ============================================================
