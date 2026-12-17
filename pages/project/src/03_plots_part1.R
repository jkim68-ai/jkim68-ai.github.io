# =============================================================================
# Script:  03_plots_part1.R
# Location: pages/project/src/03_plots_part1.R
# Author:  Josh Kim
# Purpose: Part 1 of the page: how remote work rose and fell, 2019-2025.
#            fig01_map_groups.png         geom_sf       where the two groups are
#            fig02_trend_by_group.png     geom_line     work from home by year, by group
#            fig03_density_2019_2025.png  geom_density  how spread out metros became
#            fig04_dumbbell_2021_2025.png geom_segment  2021 vs 2025, largest remote-heavy metros
#            fig05_heatmap_largest.png    geom_tile     25 largest metros by year
# Input:   pages/project/data/cleaned/*.Rds
# Output:  pages/project/figs/*.png
# Run:     source("pages/project/src/03_plots_part1.R")
# Needs:   install.packages(c("ggrepel", "ggtext"))
# =============================================================================

# Setup: packages, folders, data, colors, theme, helpers ---------------------
library(tidyverse)
library(here)
library(sf)
library(scales)
library(ggrepel)
library(ggtext)

raw_dir   <- here("pages", "project", "data")
clean_dir <- here("pages", "project", "data", "cleaned")
fig_dir   <- here("pages", "project", "figs")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

metro_clean  <- readRDS(file.path(clean_dir, "metro_clean.Rds"))
metro_groups <- readRDS(file.path(clean_dir, "metro_groups.Rds"))
nation_clean <- readRDS(file.path(clean_dir, "nation_clean.Rds"))

# Shared look -------------------------------------------------------------------
remote_col <- "#2B6CB0"
office_col <- "#DD6B20"
middle_col <- "#A0AEC0"
group_colors <- c("Remote-heavy" = remote_col, "Office-heavy" = office_col)

source_note <- "Source: U.S. Census Bureau, American Community Survey 1-year estimates"

# Colored group names for titles and subtitles (direct labels instead of legends)
remote_txt <- glue::glue("<b style='color:{remote_col}'>remote-heavy</b>")
office_txt <- glue::glue("<b style='color:{office_col}'>office-heavy</b>")

theme_set(
  theme_minimal(base_size = 12) +
    theme(
      plot.title.position = "plot",
      plot.title          = element_markdown(face = "bold"),
      plot.subtitle       = element_markdown(),
      plot.caption        = element_text(color = "grey45", hjust = 0),
      # Sample-size tag sits in the bottom-right corner, across from the caption
      plot.tag            = element_text(size = 9, color = "grey45",
                                         hjust = 1, vjust = 0),
      plot.tag.location   = "plot",
      plot.tag.position   = c(0.99, 0.01),
      panel.grid.minor    = element_blank(),
      legend.position     = "none"
    )
)

save_fig <- function(plot, name, width = 8, height = 5) {
  ggsave(file.path(fig_dir, name), plot,
         width = width, height = height, dpi = 300, bg = "white")
}

# Short metro names: "Boulder, CO Metro Area" -> "Boulder"
short_name <- function(x) {
  x |>
    str_remove(" Metro Area$") |>
    str_remove(",.*$") |>
    str_remove("-.*$")
}

# 2025 values for the two comparison groups
groups_2025 <- metro_clean |>
  filter(year == 2025, group != "Middle") |>
  mutate(group = factor(as.character(group),
                        levels = c("Remote-heavy", "Office-heavy")))

n_remote <- sum(groups_2025$group == "Remote-heavy")
n_office <- sum(groups_2025$group == "Office-heavy")
group_tag <- glue::glue("n = {n_remote} remote-heavy, {n_office} office-heavy metros")

# x-axis labels with group sizes
group_labels <- c(
  "Remote-heavy" = glue::glue("Remote-heavy\n(n = {n_remote})"),
  "Office-heavy" = glue::glue("Office-heavy\n(n = {n_office})")
)


# Colors for the map and trend chart, which also show the middle group and
# the national line
part1_colors <- c(group_colors, "Middle" = "#CBD5E0", "United States" = "#1A202C")
metro_geo    <- readRDS(file.path(raw_dir, "acs1_metro_geometry_2025.Rds"))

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
  scale_fill_manual(values = part1_colors) +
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
  scale_color_manual(values = part1_colors) +
  scale_x_continuous(breaks = c(2019, 2021:2025)) +
  scale_y_continuous(labels = label_percent(accuracy = 1), limits = c(0, NA)) +
  labs(
    title    = "Remote-heavy metros fell furthest from the 2021 peak, but stayed far ahead",
    subtitle = "Share of workers who worked from home, weighted by number of workers.<br>The gap between groups was widest in 2021.",
    x = NULL, y = NULL,
    caption  = source_note
  ) +
  theme(legend.position = "top", legend.title = element_blank())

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
  theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank(),
        legend.position = "top", legend.title = element_blank())

save_fig(fig03, "fig03_density_2019_2025.png")


# -----------------------------------------------------------------------------
# Figure 4: Dumbbell — 2021 peak vs 2025, 15 largest remote-heavy metros
# Error bars show the 90% margin of error on the 2025 estimate.
# -----------------------------------------------------------------------------
top_remote <- metro_clean |>
  filter(year == 2025, group == "Remote-heavy") |>
  slice_max(total_pop, n = 15) |>
  pull(GEOID)

dumbbell <- metro_clean |>
  filter(GEOID %in% top_remote, year %in% c(2021, 2025)) |>
  mutate(metro = short_name(NAME)) |>
  select(GEOID, metro, year, wfh_share, wfh_share_moe) |>
  pivot_wider(names_from = year, values_from = c(wfh_share, wfh_share_moe)) |>
  mutate(metro = fct_reorder(metro, wfh_share_2025))

fig04 <- ggplot(dumbbell, aes(y = metro)) +
  geom_segment(aes(x = wfh_share_2021, xend = wfh_share_2025, yend = metro),
               color = "grey75", linewidth = 1.2) +
  geom_errorbar(aes(xmin = wfh_share_2025 - wfh_share_moe_2025,
                    xmax = wfh_share_2025 + wfh_share_moe_2025),
                width = 0.35, color = remote_col, alpha = 0.6) +
  geom_point(aes(x = wfh_share_2021), color = "grey50", size = 3) +
  geom_point(aes(x = wfh_share_2025), color = remote_col, size = 3) +
  scale_x_continuous(labels = label_percent(accuracy = 1)) +
  labs(
    title    = "Every large remote-heavy metro lost ground after 2021",
    subtitle = glue::glue("Work-from-home share in <b style='color:grey40'>2021</b> and <b style='color:{remote_col}'>2025</b>, the 15 largest {remote_txt} metros.<br>Bars show the 90% margin of error for 2025."),
    x = "Share of workers who worked from home", y = NULL,
    caption  = source_note
  ) +
  theme(panel.grid.major.y = element_blank())

save_fig(fig04, "fig04_dumbbell_2021_2025.png", height = 6)

# -----------------------------------------------------------------------------
# Figure 5: Heatmap — work-from-home share by year, 25 largest metros
# Rows are ordered from the biggest drop since 2021 (top) to the smallest.
# Metro names are colored by group.
# -----------------------------------------------------------------------------
largest <- metro_clean |>
  filter(year == 2025) |>
  slice_max(total_pop, n = 25) |>
  pull(GEOID)

label_color <- c("Remote-heavy" = remote_col, "Middle" = "grey40",
                 "Office-heavy" = office_col)

heat <- metro_clean |>
  filter(GEOID %in% largest) |>
  select(GEOID, NAME, group, year, wfh_share) |>
  # Add an empty 2020 column so the missing year is visible, not hidden
  complete(nesting(GEOID, NAME, group), year = 2019:2025) |>
  left_join(select(metro_groups, GEOID, wfh_change_peak_2025), by = "GEOID") |>
  mutate(
    metro_label = glue::glue("<span style='color:{label_color[as.character(group)]}'>{short_name(NAME)}</span>"),
    metro_label = fct_reorder(metro_label, -wfh_change_peak_2025),
    year        = factor(year),
    cell_label  = if_else(is.na(wfh_share), "—", percent(wfh_share, accuracy = 1)),
    dark_tile   = coalesce(wfh_share > 0.2, FALSE)
  )

fig05 <- ggplot(heat, aes(x = year, y = metro_label, fill = wfh_share)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = cell_label, color = dark_tile), size = 3) +
  scale_fill_distiller(palette = "Blues", direction = 1,
                       labels = label_percent(accuracy = 1),
                       na.value = "grey95") +
  scale_color_manual(values = c("TRUE" = "white", "FALSE" = "grey20"),
                     guide = "none") +
  labs(
    title    = "In the biggest metros, the drop since 2021 ranges from steep to almost none",
    subtitle = glue::glue("Work-from-home share, 25 largest metros. Rows ordered from biggest drop since 2021 (top) to smallest.<br>Names colored by group: {remote_txt} or <b style='color:grey40'>middle</b>. None of the 25 largest metros are office-heavy."),
    x = NULL, y = NULL,
    caption  = "Source: U.S. Census Bureau, ACS 1-year estimates. The 2020 column is blank: no standard 2020 release."
  ) +
  theme(
    axis.text.y.left = element_markdown(),
    panel.grid  = element_blank()
  )

save_fig(fig05, "fig05_heatmap_largest.png", width = 9, height = 8)


message("Saved Part 1 figures to ", fig_dir)
