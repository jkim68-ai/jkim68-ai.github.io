# =============================================================================
# Script:  02_clean_acs.R
# Location: pages/project/src/data/02_clean_acs.R
# Author:  Josh Kim
# Purpose: Clean the raw ACS Data Profile pulls: keep US metropolitan areas,
#          line up metros across the 2023 boundary update, convert percents to
#          shares, keep metros with a work-from-home value in every year, and
#          assign the two comparison groups by 2025 work-from-home share.
# Input:   pages/project/data/acs1_metro_raw.Rds
#          pages/project/data/acs1_nation_raw.Rds
# Output:  pages/project/data/cleaned/metro_clean.Rds   (one row per metro-year)
#          pages/project/data/cleaned/metro_groups.Rds  (one row per metro)
#          pages/project/data/cleaned/nation_clean.Rds  (one row per year)
# Run:     source("pages/project/src/data/02_clean_acs.R")
# =============================================================================

library(tidyverse)
library(here)

raw_dir   <- here("pages", "project", "data")
clean_dir <- here("pages", "project", "data", "cleaned")
dir.create(clean_dir, recursive = TRUE, showWarnings = FALSE)

metro_raw  <- readRDS(file.path(raw_dir, "acs1_metro_raw.Rds"))
nation_raw <- readRDS(file.path(raw_dir, "acs1_nation_raw.Rds"))

# Line up metros across the 2023 boundary update ------------------------------
# A few metros received new codes in the 2023 delineation update. Old codes are
# mapped to the new ones so each metro is one continuous series. Puerto Rico is
# dropped because the national comparison covers the 50 states and DC only.
geoid_crosswalk <- c(
  "17460" = "17410",   # Cleveland-Elyria, OH -> Cleveland, OH
  "39100" = "28880"    # Poughkeepsie-Newburgh-Middletown, NY -> Kiryas Joel-Poughkeepsie-Newburgh, NY
)

harmonize_metros <- function(df) {
  df |>
    filter(str_detect(NAME, "Metro Area"),          # drop micropolitan areas
           !str_detect(NAME, ", PR Metro Area")) |> # drop Puerto Rico
    mutate(GEOID = if_else(GEOID %in% names(geoid_crosswalk),
                           unname(geoid_crosswalk[GEOID]), GEOID))
}

# Make sure every expected column exists --------------------------------------
# If a variable had no match in some year, its column is filled with NA.
measures <- c("total_pop", "median_age", "workers_total", "drove_pct",
              "carpool_pct", "transit_pct", "walked_pct", "other_pct",
              "wfh_pct", "commute_min", "mbsa_pct", "median_income",
              "bachelors_pct", "median_rent", "median_home_value")

fill_missing_cols <- function(df) {
  for (col in c(paste0(measures, "E"), "wfh_pctM")) {
    if (!col %in% names(df)) df[[col]] <- NA_real_
  }
  df
}

# Convert to tidy measures ----------------------------------------------------
# get_acs(output = "wide") names columns <name>E (estimate) and <name>M (margin).
# Data Profile percents run 0-100; they are converted to shares (0-1).
add_measures <- function(df) {
  df |>
    fill_missing_cols() |>
    transmute(
      GEOID, NAME, year,
      total_pop         = total_popE,
      workers_total     = workers_totalE,
      wfh_share         = wfh_pctE / 100,
      wfh_share_moe     = wfh_pctM / 100,
      drove_share       = drove_pctE / 100,
      carpool_share     = carpool_pctE / 100,
      transit_share     = transit_pctE / 100,
      walked_share      = walked_pctE / 100,
      other_share       = other_pctE / 100,
      mean_commute_min  = commute_minE,
      median_hh_income  = median_incomeE,
      mbsa_share        = mbsa_pctE / 100,
      bachelors_plus_share = bachelors_pctE / 100,
      median_rent       = median_rentE,
      median_home_value = median_home_valueE,
      median_age        = median_ageE
    )
}

# Metros ----------------------------------------------------------------------
metro_all <- metro_raw |>
  harmonize_metros() |>
  add_measures() |>
  # Use each metro's most recent name in every year, so labels stay consistent
  group_by(GEOID) |>
  mutate(NAME = NAME[which.max(year)]) |>
  ungroup()

# Keep metros with a work-from-home value in every year, so every chart uses
# the same set of places.
n_years <- n_distinct(metro_all$year)

metro_clean <- metro_all |>
  group_by(GEOID) |>
  filter(n_distinct(year) == n_years, all(!is.na(wfh_share))) |>
  ungroup()

message("Metros kept in every year: ", n_distinct(metro_clean$GEOID),
        " (of ", n_distinct(metro_all$GEOID), " total)")

# Groups: top and bottom 25% by 2025 work-from-home share ----------------
metro_groups <- metro_clean |>
  filter(year == 2025) |>
  mutate(
    group = case_when(
      wfh_share >= quantile(wfh_share, 0.75) ~ "Remote-heavy",
      wfh_share <= quantile(wfh_share, 0.25) ~ "Office-heavy",
      TRUE ~ "Middle"
    ),
    group = factor(group, levels = c("Remote-heavy", "Middle", "Office-heavy"))
  ) |>
  select(GEOID, NAME, group, wfh_share_2025 = wfh_share)

metro_clean <- metro_clean |>
  left_join(select(metro_groups, GEOID, group), by = "GEOID")

# Work-from-home by year in wide form (for the dumbbell and heatmap) ---------
wfh_wide <- metro_clean |>
  select(GEOID, year, wfh_share) |>
  pivot_wider(names_from = year, values_from = wfh_share, names_prefix = "wfh_")

metro_groups <- metro_groups |>
  left_join(wfh_wide, by = "GEOID") |>
  mutate(
    wfh_change_2019_2025 = wfh_2025 - wfh_2019,
    wfh_change_peak_2025 = wfh_2025 - wfh_2021   # negative = fell from 2021 peak
  )

# Nation ----------------------------------------------------------------------
nation_clean <- nation_raw |>
  add_measures()

# Save --------------------------------------------------------------------------
saveRDS(metro_clean,  file.path(clean_dir, "metro_clean.Rds"))
saveRDS(metro_groups, file.path(clean_dir, "metro_groups.Rds"))
saveRDS(nation_clean, file.path(clean_dir, "nation_clean.Rds"))

message("Cleaned files saved to ", clean_dir)
