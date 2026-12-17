# =============================================================================
# Script:  04_plots_part2_and_3.R
# Location: pages/project/src/04_plots_part2_and_3.R
# Author:  Josh Kim
# Purpose: Parts 2 and 3 of the page: how remote-heavy and office-heavy metros
#          compare in 2025, and how income relates to remote work across all metros.
#            fig06_income_box.png         geom_boxplot  household income
#            fig07_commute_mode.png       geom_col      how people get to work
#            fig08_commute_time.png       geom_violin   commute time
#            fig09_jobs_education.png     geom_col      office jobs and college degrees
#            fig11_rent_box.png           geom_boxplot  rent
#            fig12_age_density.png        geom_density  median age
#            fig10_income_scatter.png     geom_point    income vs work from home (Part 3)
# Input:   pages/project/data/cleaned/*.Rds
# Output:  pages/project/figs/*.png
# Run:     source("pages/project/src/04_plots_part2_and_3.R")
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


# -----------------------------------------------------------------------------
# Figure 6: Median household income by group (2025)
# -----------------------------------------------------------------------------
fig06 <- ggplot(groups_2025, aes(group, median_hh_income, fill = group)) +
  geom_boxplot(width = 0.5, alpha = 0.8, outlier.alpha = 0.6) +
  scale_fill_manual(values = group_colors) +
  scale_x_discrete(labels = group_labels) +
  scale_y_continuous(labels = label_dollar()) +
  labs(
    title    = glue::glue("Households in {remote_txt} metros earn more"),
    subtitle = "Median household income by metro, 2025.<br>Each box shows the middle half of metros; the line is the group median.",
    x = NULL, y = NULL,
    caption  = source_note, tag = group_tag
  )

save_fig(fig06, "fig06_income_box.png")

# -----------------------------------------------------------------------------
# Figure 7: How people get to work, by group (2025, stacked bars)
# Shares are averaged across metros, weighted by number of workers.
# -----------------------------------------------------------------------------
mode_levels <- c("Worked from home", "Drove alone", "Carpooled",
                 "Public transit", "Walked", "Other")
mode_colors <- c("Worked from home" = "#1A202C", "Drove alone" = "#718096",
                 "Carpooled" = "#A0AEC0", "Public transit" = "#CBD5E0",
                 "Walked" = "#E2E8F0", "Other" = "#EDF2F7")

modes <- groups_2025 |>
  group_by(group) |>
  summarise(
    across(c(wfh_share, drove_share, carpool_share, transit_share,
             walked_share, other_share),
           \(x) weighted.mean(x, workers_total, na.rm = TRUE)),
    .groups = "drop"
  ) |>
  pivot_longer(-group, names_to = "mode", values_to = "share") |>
  mutate(
    mode = recode(mode,
                  wfh_share = "Worked from home", drove_share = "Drove alone",
                  carpool_share = "Carpooled", transit_share = "Public transit",
                  walked_share = "Walked", other_share = "Other"),
    mode = factor(mode, levels = rev(mode_levels))
  )

fig07 <- ggplot(modes, aes(x = share, y = fct_rev(group), fill = mode)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = if_else(share >= 0.04, percent(share, accuracy = 1), "")),
            position = position_stack(vjust = 0.5),
            color = if_else(modes$mode %in% c("Worked from home", "Drove alone"),
                            "white", "grey20"),
            size = 3.5) +
  scale_fill_manual(values = mode_colors, breaks = mode_levels) +
  scale_x_continuous(labels = label_percent(accuracy = 1)) +
  labs(
    title    = "Most people in both groups still drive to work alone",
    subtitle = "How workers got to work, 2025. Averages weighted by number of workers.",
    x = NULL, y = NULL,
    caption  = source_note, tag = group_tag
  ) +
  theme(legend.position = "top", legend.title = element_blank(),
        panel.grid.major.y = element_blank())

save_fig(fig07, "fig07_commute_mode.png", width = 9.5, height = 4.2)

# -----------------------------------------------------------------------------
# Figure 8: Commute time by group (2025, violin)
# Mean travel time among people who do commute.
# -----------------------------------------------------------------------------
commute_medians <- groups_2025 |>
  group_by(group) |>
  summarise(med = median(mean_commute_min, na.rm = TRUE), .groups = "drop")

commute_labels <- set_names(
  glue::glue("{group_labels[as.character(commute_medians$group)]}\nmedian {round(commute_medians$med, 1)} min"),
  as.character(commute_medians$group)
)

fig08 <- ggplot(groups_2025, aes(group, mean_commute_min, fill = group)) +
  geom_violin(alpha = 0.75, color = NA) +
  # Black bar marks each group's median metro
  stat_summary(fun = median, fun.min = median, fun.max = median,
               geom = "crossbar", width = 0.35, color = "grey15",
               fill = NA, linewidth = 0.6) +
  scale_fill_manual(values = group_colors) +
  scale_x_discrete(labels = commute_labels) +
  scale_y_continuous(labels = \(x) paste(x, "min")) +
  labs(
    title    = glue::glue("Commutes run about 3 minutes longer in {remote_txt} metros"),
    subtitle = "Average one-way travel time to work among people who still commute, by metro, 2025.<br>The black bar marks each group's median. The two groups overlap heavily.",
    x = NULL, y = NULL,
    caption  = source_note
  )

save_fig(fig08, "fig08_commute_time.png")

# -----------------------------------------------------------------------------
# Figure 9: Professional jobs and college degrees, by group (2025)
# Values are the median metro in each group.
# -----------------------------------------------------------------------------
jobs_edu <- groups_2025 |>
  group_by(group) |>
  summarise(
    `Workers in management, business,\nscience, and arts jobs` = median(mbsa_share, na.rm = TRUE),
    `Adults 25+ with a bachelor's\ndegree or higher` = median(bachelors_plus_share, na.rm = TRUE),
    .groups = "drop"
  ) |>
  pivot_longer(-group, names_to = "measure", values_to = "share")

fig09 <- ggplot(jobs_edu, aes(x = measure, y = share, fill = group)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_label(aes(label = percent(share, accuracy = 1)),
             position = position_dodge(width = 0.75), vjust = -0.3,
             fill = "white", linewidth = 0, size = 3.8) +
  scale_fill_manual(values = group_colors) +
  scale_y_continuous(labels = label_percent(accuracy = 1),
                     expand = expansion(mult = c(0, 0.12))) +
  labs(
    title    = glue::glue("<b style='color:{remote_col}'>Remote-heavy</b> metros have more office jobs and more college graduates"),
    subtitle = glue::glue("Median metro in each group, 2025: {remote_txt} vs. {office_txt}.<br>The 2025 education question changed slightly from earlier years."),
    x = NULL, y = NULL,
    caption  = source_note,
    tag = group_tag
  ) +
  theme(panel.grid.major.x = element_blank())

save_fig(fig09, "fig09_jobs_education.png")


# -----------------------------------------------------------------------------
# Figure 11: Median rent by group (2025)
# -----------------------------------------------------------------------------
fig11 <- ggplot(groups_2025, aes(group, median_rent, fill = group)) +
  geom_boxplot(width = 0.5, alpha = 0.8, outlier.alpha = 0.6) +
  scale_fill_manual(values = group_colors) +
  scale_x_discrete(labels = group_labels) +
  scale_y_continuous(labels = label_dollar()) +
  labs(
    title    = glue::glue("Rent is higher in {remote_txt} metros"),
    subtitle = "Median monthly gross rent by metro, 2025.<br>Each box shows the middle half of metros; the line is the group median.",
    x = NULL, y = NULL,
    caption  = source_note, tag = group_tag
  )

save_fig(fig11, "fig11_rent_box.png")

# -----------------------------------------------------------------------------
# Figure 12: Median age by group (2025, overlapping densities)
# -----------------------------------------------------------------------------
fig12 <- ggplot(groups_2025, aes(median_age, fill = group)) +
  geom_density(alpha = 0.5, color = NA) +
  scale_fill_manual(values = group_colors) +
  labs(
    title    = "Most metros in both groups have a median age near 40",
    subtitle = glue::glue("Distribution of median age across metros, 2025: {remote_txt} vs. {office_txt}.<br>The long right tail is retirement areas in Florida, Arizona, and Cape Cod."),
    x = "Median age (years)", y = NULL,
    caption  = source_note, tag = group_tag
  ) +
  theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank())

save_fig(fig12, "fig12_age_density.png")

# =============================================================================
# PART 3
# =============================================================================

# -----------------------------------------------------------------------------
# Figure 10: Income vs work-from-home share, all metros (2025)
# -----------------------------------------------------------------------------
all_2025 <- metro_clean |>
  filter(year == 2025) |>
  mutate(metro = short_name(NAME))

income_r <- cor(all_2025$median_hh_income, all_2025$wfh_share, use = "complete.obs")

# Label the largest metros, the highest and lowest work-from-home metros,
# and the highest-income metro
to_label <- bind_rows(
  slice_max(all_2025, total_pop, n = 6),
  slice_max(all_2025, wfh_share, n = 3),
  slice_min(all_2025, wfh_share, n = 3),
  slice_max(all_2025, median_hh_income, n = 1)   # highest-income metro
) |>
  distinct(GEOID, .keep_all = TRUE)

point_colors <- c("Remote-heavy" = remote_col, "Middle" = middle_col,
                  "Office-heavy" = office_col)

fig10 <- ggplot(all_2025, aes(median_hh_income, wfh_share)) +
  geom_point(aes(color = group, size = workers_total), alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE, color = "grey30", linewidth = 0.7,
              formula = y ~ x) +
  geom_text_repel(data = to_label, aes(label = metro), size = 3.2,
                  min.segment.length = 0, seed = 1, max.overlaps = Inf) +
  scale_color_manual(values = point_colors) +
  scale_size_area(max_size = 9, guide = "none") +
  scale_x_continuous(labels = label_dollar()) +
  scale_y_continuous(labels = label_percent(accuracy = 1)) +
  labs(
    title    = "Richer metros tend to have more remote workers",
    subtitle = glue::glue("Each dot is a metro, sized by number of workers: {remote_txt}, <b style='color:{middle_col}'>middle</b>, {office_txt}.<br>Correlation r = {round(income_r, 2)}. The shaded band is the 95% confidence interval for the trend line."),
    x = "Median household income, 2025", y = "Worked from home, 2025",
    caption  = source_note,
    tag      = glue::glue("n = {nrow(all_2025)} metros")
  )

save_fig(fig10, "fig10_income_scatter.png", width = 9, height = 6)



message("Saved Part 2 and 3 figures to ", fig_dir)
