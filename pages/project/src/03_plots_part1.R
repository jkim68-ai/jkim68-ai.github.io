# =============================================================================
# Script:  03_plots_part1.R
# Location: pages/project/src/03_plots_part1.R
# Author:  Josh Kim
# Purpose: Part 1 plots — where the two groups are and how work from home
#          rose and fell, 2019-2025.
#            fig01_map_groups.png       geom_sf      map of metros by group
#            fig02_trend_by_group.png   geom_line    WFH share by year, by group
#            fig03_density_2019_2025.png geom_density distribution, 2019 vs 2025
# Input:   pages/project/data/cleaned/*.Rds
#          pages/project/data/acs1_metro_geometry_2025.Rds
# Output:  pages/project/figs/*.png
# Run:     source("pages/project/src/03_plots_part1.R")
# =============================================================================

library(tidyverse)
library(here)
library(sf)
library(scales)

raw_dir   <- here("pages", "project", "data")
clean_dir <- here("pages", "project", "data", "cleaned")
fig_dir   <- here("pages", "project", "figs")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

metro_clean  <- readRDS(file.path(clean_dir, "metro_clean.Rds"))
metro_groups <- readRDS(file.path(clean_dir, "metro_groups.Rds"))
nation_clean <- readRDS(file.path(clean_dir, "nation_clean.Rds"))
metro_geo    <- readRDS(file.path(raw_dir, "acs1_metro_geometry_2025.Rds"))

# Shared look -------------------------------------------------------------------
group_colors <- c(
  "Remote-heavy"  = "#2B6CB0",
  "Middle"        = "#CBD5E0",
  "Office-heavy"  = "#DD6B20",
  "United States" = "#1A202C"
)

source_note <- "Source: U.S. Census Bureau, American Community Survey 1-year estimates"

theme_set(
  theme_minimal(base_size = 12) +
    theme(
      plot.title.position = "plot",
      plot.title          = element_text(face = "bold"),
      plot.caption        = element_text(color = "grey45", hjust = 0),
      panel.grid.minor    = element_blank(),
      legend.position     = "top",
      legend.title        = element_blank()
    )
)

save_fig <- function(plot, name, width = 8, height = 5) {
  ggsave(file.path(fig_dir, name), plot,
         width = width, height = height, dpi = 300, bg = "white")
}

# -----------------------------------------------------------------------------
# Figure 1: Map of metros colored by group
# -----------------------------------------------------------------------------
# State outlines are downloaded once and saved, like the rest of the data.
states_file <- file.path(raw_dir, "us_states_outline.Rds")
if (!file.exists(states_file)) {
  tigris::states(cb = TRUE, resolution = "20m", year = 2024) |>
    filter(!STUSPS %in% c("AK", "HI", "PR", "VI", "GU", "MP", "AS")) |>
    saveRDS(states_file)
}
states <- readRDS(states_file) |> st_transform(5070)

map_data <- metro_geo |>
  inner_join(select(metro_groups, GEOID, group), by = "GEOID") |>
  filter(!str_detect(NAME, ", (AK|HI) Metro Area")) |>   # lower 48 only
  st_transform(5070)

fig01 <- ggplot() +
  geom_sf(data = states, fill = "grey97", color = "grey80", linewidth = 0.2) +
  geom_sf(data = map_data, aes(fill = group), color = "white", linewidth = 0.1) +
  scale_fill_manual(values = group_colors) +
  labs(
    title    = "Where remote-heavy and office-heavy metros are",
    subtitle = "Metro areas grouped by 2025 work-from-home share (top and bottom 25%)",
    caption  = paste0(source_note, ". Alaska and Hawaii not shown.")
  ) +
  theme_void(base_size = 12) +
  theme(
    plot.title      = element_text(face = "bold"),
    plot.caption    = element_text(color = "grey45", hjust = 0),
    legend.position = "top",
    legend.title    = element_blank()
  )

save_fig(fig01, "fig01_map_groups.png", width = 9, height = 6)

# -----------------------------------------------------------------------------
# Figure 2: Work-from-home share by year, remote-heavy vs office-heavy
# -----------------------------------------------------------------------------
# Group averages are weighted by number of workers, so big metros count more.
trend <- metro_clean |>
  filter(group != "Middle") |>
  group_by(group = as.character(group), year) |>
  summarise(wfh = weighted.mean(wfh_share, workers_total, na.rm = TRUE),
            .groups = "drop") |>
  bind_rows(
    nation_clean |> transmute(group = "United States", year, wfh = wfh_share)
  ) |>
  mutate(group = factor(group, levels = c("Remote-heavy", "United States", "Office-heavy")))

fig02 <- ggplot(trend, aes(year, wfh, color = group)) +
  # Dashed across the missing 2020 year, solid after
  geom_line(data = filter(trend, year %in% c(2019, 2021)),
            linetype = "dashed", linewidth = 0.8) +
  geom_line(data = filter(trend, year >= 2021), linewidth = 1.1) +
  geom_point(size = 2.5) +
  annotate("text", x = 2020, y = max(trend$wfh), label = "No 2020\nrelease",
           size = 3.2, color = "grey45", vjust = 1) +
  scale_color_manual(values = group_colors) +
  scale_x_continuous(breaks = c(2019, 2021:2025)) +
  scale_y_continuous(labels = label_percent(accuracy = 1), limits = c(0, NA)) +
  labs(
    title    = "Remote-heavy metros fell furthest from the 2021 peak, but stayed far ahead",
    subtitle = "Share of workers who worked from home, weighted by number of workers. The gap between groups was widest in 2021.",
    x = NULL, y = NULL,
    caption  = source_note
  )

save_fig(fig02, "fig02_trend_by_group.png")

# -----------------------------------------------------------------------------
# Figure 3: Distribution of work-from-home share across metros, 2019 vs 2025
# -----------------------------------------------------------------------------
dens <- metro_clean |>
  filter(year %in% c(2019, 2025)) |>
  mutate(year = factor(year))

national_lines <- nation_clean |>
  filter(year %in% c(2019, 2025)) |>
  mutate(year = factor(year))

year_colors <- c("2019" = "#A0AEC0", "2025" = "#2B6CB0")

fig03 <- ggplot(dens, aes(wfh_share, fill = year)) +
  geom_density(alpha = 0.55, color = NA) +
  geom_vline(data = national_lines,
             aes(xintercept = wfh_share, color = year),
             linetype = "dashed", linewidth = 0.7, show.legend = FALSE) +
  scale_fill_manual(values = year_colors) +
  scale_color_manual(values = year_colors) +
  scale_x_continuous(labels = label_percent(accuracy = 1)) +
  labs(
    title    = "Metros didn't just shift up: they spread out",
    subtitle = "Distribution of work-from-home share across metros. Dashed lines = national share.",
    x = "Share of workers who worked from home", y = NULL,
    caption  = source_note
  ) +
  theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank())

save_fig(fig03, "fig03_density_2019_2025.png")

message("Saved Part 1 figures to ", fig_dir)
