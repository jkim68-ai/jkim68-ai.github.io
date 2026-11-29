# =============================================================================
# Script:  01_pull_acs.R
# Location: pages/project/src/data/01_pull_acs.R
# Author:  Josh Kim
# Purpose: Pull ACS 1-year Data Profile estimates for US metro areas and the
#          nation (2019, 2021-2025), plus 2025 metro boundaries for mapping.
#          Saves raw data as .Rds so every later script runs from saved files.
# Notes:   - Run once (or only when you need to refresh the data):
#              source("pages/project/src/data/01_pull_acs.R")
#          - 2020 is skipped: the standard 2020 ACS 1-year release was cancelled.
#          - 1-year estimates only cover areas with 65,000+ people.
#          - Uses Data Profiles (DP02-DP05) rather than detailed "B" tables,
#            because the commuting detail table (B08301) is withheld for many
#            mid-sized metros in 1-year data. Data Profiles are not filtered
#            the same way.
#          - Variable codes in the Data Profiles shift between years (and some
#            questions changed in 2025), so each variable is found by its label
#            for every year. The codes used are saved for checking.
#          - Requires a Census API key stored with
#              tidycensus::census_api_key("YOUR_KEY", install = TRUE)
# =============================================================================

library(tidycensus)
library(tidyverse)
library(here)

raw_dir <- here("pages", "project", "data")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

years <- c(2019, 2021, 2022, 2023, 2024, 2025)

# Variables, described by their Data Profile labels ---------------------------
# Labels look like "Percent!!COMMUTING TO WORK!!Workers 16 years and over!!Worked from home".
# Matching ignores capitalization and colons.
label_patterns <- c(
  total_pop         = "^Estimate!!SEX AND AGE!!Total population$",
  median_age        = "^Estimate!!SEX AND AGE!!Total population!!Median age \\(years\\)$",
  workers_total     = "^Estimate!!COMMUTING TO WORK!!Workers 16 years and over$",
  drove_pct         = "^Percent!!COMMUTING TO WORK!!Workers 16 years and over!!Car, truck, or van -- drove alone$",
  carpool_pct       = "^Percent!!COMMUTING TO WORK!!Workers 16 years and over!!Car, truck, or van -- carpooled$",
  transit_pct       = "^Percent!!COMMUTING TO WORK!!Workers 16 years and over!!Public transportation",
  walked_pct        = "^Percent!!COMMUTING TO WORK!!Workers 16 years and over!!Walked$",
  other_pct         = "^Percent!!COMMUTING TO WORK!!Workers 16 years and over!!Other means$",
  wfh_pct           = "^Percent!!COMMUTING TO WORK!!Workers 16 years and over!!Worked from home$",
  commute_min       = "^Estimate!!COMMUTING TO WORK!!Workers 16 years and over!!Mean travel time to work",
  mbsa_pct          = "^Percent!!OCCUPATION!!Civilian employed population 16 years and over!!Management, business, science, and arts occupations$",
  median_income     = "^Estimate!!INCOME AND BENEFITS.*!!Total households!!Median household income",
  bachelors_pct     = "^Percent!!EDUCATIONAL ATTAINMENT!!Population 25 years and over!!Bachelor.s degree or higher$",
  median_rent       = "^Estimate!!GROSS RENT!!Occupied units paying rent!!Median \\(dollars\\)$",
  median_home_value = "^Estimate!!VALUE!!Owner-occupied units!!Median \\(dollars\\)$"
)

# Find the variable code for each label, for each year ------------------------
find_codes <- function(year) {
  profile_vars <- load_variables(year, "acs1/profile") |>
    # Drop the Puerto Rico versions of each table (e.g. DP02PR), which share
    # labels with the U.S. tables but are blank for U.S. metros
    filter(!str_detect(name, "PR_")) |>
    mutate(label_clean = str_remove_all(label, ":"))

  imap_dfr(label_patterns, \(pattern, short_name) {
    hits <- profile_vars |>
      filter(str_detect(label_clean, regex(pattern, ignore_case = TRUE)))

    if (nrow(hits) == 0) {
      message("  ", year, ": no match for ", short_name)
      return(tibble(year = year, short_name = short_name,
                    code = NA_character_, label = NA_character_))
    }
    if (nrow(hits) > 1) {
      message("  ", year, ": ", nrow(hits), " matches for ", short_name,
              ", using ", hits$name[1])
    }
    tibble(year = year, short_name = short_name,
           code = hits$name[1], label = hits$label[1])
  })
}

message("Looking up variable codes for each year ...")
code_lookup <- map(years, find_codes) |> list_rbind()

# Save the codes used, so you can check them later
saveRDS(code_lookup, file.path(raw_dir, "acs1_variable_codes.Rds"))

# Helper: pull one year at one geography ---------------------------------------
pull_year <- function(year, geography) {
  message("Pulling ", geography, " ", year, " ...")
  codes <- code_lookup |> filter(year == !!year, !is.na(code))
  vars  <- set_names(codes$code, codes$short_name)

  get_acs(
    geography = geography,
    variables = vars,
    year      = year,
    survey    = "acs1",
    output    = "wide"
  ) |>
    mutate(year = year)
}

# Metro areas (CBSA) -------------------------------------------------------------
metro_raw <- map(years, pull_year, geography = "cbsa") |> list_rbind()
saveRDS(metro_raw, file.path(raw_dir, "acs1_metro_raw.Rds"))

# Nation (for the national reference line) -----------------------------------
nation_raw <- map(years, pull_year, geography = "us") |> list_rbind()
saveRDS(nation_raw, file.path(raw_dir, "acs1_nation_raw.Rds"))

# 2025 metro boundaries for the map ------------------------------------------
metro_geo <- get_acs(
  geography = "cbsa",
  variables = c(total_pop = "B01003_001"),
  year      = 2025,
  survey    = "acs1",
  geometry  = TRUE
) |>
  select(GEOID, NAME, geometry)
saveRDS(metro_geo, file.path(raw_dir, "acs1_metro_geometry_2025.Rds"))

message("Done. Raw files saved to ", raw_dir)
