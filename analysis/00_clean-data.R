## 00_clean-data.R

## Load packages
library(tidyverse)

## Import data

# California Public Schools 2025-26
schools <- read_csv("data/SchoolSites2526.csv")

# Student Stability Rate 2025-26
stability <- read_delim(
  "data/sr2526.txt",
  delim = "\t",
  na = c("", "NA", "*")
)

## Filter stability data to school-level totals

stability_school <- stability |>
  filter(
    `Aggregate Level` == "S",
    `Reporting Category` == "TA",
    !`School Code` %in% c("0000000", "0000001")
  )

## Inspect data

dim(stability_school)

## Select variables for analysis

schools_analysis <- schools |>
  select(
    `School Code`,
    `School Name`,
    `School Level`,
    `Enroll Total`,
    `Socioeconomically Disadvantaged (%)`,
    `English Learner (%)`,
    `Students with Disabilities (%)`
  )

## Check schools data

dim(schools_analysis)

schools_analysis |>
  count(`School Code`) |>
  filter(n > 1)

## Select stability variables

stability_analysis <- stability_school |>
  select(
    `School Code`,
    `Adjusted Cumulative Enrollment`,
    `Stability Count`,
    `Stability Rate (percent)`
  )

## Merge datasets

analysis_data <- schools_analysis |>
  inner_join(stability_analysis, by = "School Code")

## Check merged data

dim(analysis_data)

names(analysis_data)

analysis_data |>
  count(`School Code`) |>
  filter(n > 1)

anti_join(
  schools_analysis,
  stability_analysis,
  by = "School Code"
) |>
  nrow()

## Check missing values

analysis_data |>
  summarise(
    missing_stability = sum(is.na(`Stability Rate (percent)`)),
    missing_sed = sum(is.na(`Socioeconomically Disadvantaged (%)`)),
    missing_el = sum(is.na(`English Learner (%)`)),
    missing_swd = sum(is.na(`Students with Disabilities (%)`)),
    missing_enrollment = sum(is.na(`Enroll Total`)),
    missing_school_level = sum(is.na(`School Level`))
  )

## Check variable ranges

analysis_data |>
  summarise(
    min_stability = min(`Stability Rate (percent)`, na.rm = TRUE),
    max_stability = max(`Stability Rate (percent)`, na.rm = TRUE),
    min_sed = min(`Socioeconomically Disadvantaged (%)`, na.rm = TRUE),
    max_sed = max(`Socioeconomically Disadvantaged (%)`, na.rm = TRUE),
    min_enrollment = min(`Enroll Total`, na.rm = TRUE),
    max_enrollment = max(`Enroll Total`, na.rm = TRUE)
  )

analysis_data |>
  count(`School Level`, sort = TRUE)

## Create cleaned analysis dataset

cleaned_data <- analysis_data |>
  rename(
    school_code = `School Code`,
    school_name = `School Name`,
    school_level = `School Level`,
    enrollment = `Enroll Total`,
    sed_pct = `Socioeconomically Disadvantaged (%)`,
    el_pct = `English Learner (%)`,
    swd_pct = `Students with Disabilities (%)`,
    adjusted_enrollment = `Adjusted Cumulative Enrollment`,
    stability_count = `Stability Count`,
    stability_pct = `Stability Rate (percent)`
  ) |>
  mutate(
    stability_prop = stability_pct / 100
  )

## Save cleaned data

write_csv(cleaned_data, "data/cleaned_data.csv")