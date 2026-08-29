# TidyTuesday 2025-03-04 -- Long Beach Animal Shelter
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-03-04
# 29,787 intakes at the Long Beach Animal Care Services shelter.

library(tidyverse)
library(scales)
library(ggridges)

## ---- shared house style -----------------------------------------------------
theme_tt <- function(base_size = 13, grid = "xy", dark = FALSE) {
  ink   <- if (dark) "grey92" else "grey12"
  ink2  <- if (dark) "grey72" else "grey35"
  ink3  <- if (dark) "grey58" else "grey55"
  paper <- if (dark) "#14161C" else "white"
  line  <- if (dark) "grey27"  else "grey90"
  th <- theme_minimal(base_size = base_size) +
    theme(
      plot.title            = element_text(face = "bold", size = rel(1.45), colour = ink),
      plot.subtitle         = element_text(size = rel(0.95), colour = ink2,
                                           margin = margin(t = 4, b = 14)),
      plot.caption          = element_text(size = rel(0.7), colour = ink3, hjust = 0,
                                           margin = margin(t = 14)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      axis.title.x          = element_text(colour = ink2, margin = margin(t = 8)),
      axis.title.y          = element_text(colour = ink2, margin = margin(r = 8)),
      axis.text             = element_text(colour = ink2),
      strip.text            = element_text(colour = ink, face = "bold", size = rel(0.9)),
      legend.position       = "top",
      legend.justification  = "left",
      legend.box            = "vertical",
      legend.box.just       = "left",
      legend.title          = element_text(colour = ink2, size = rel(0.85)),
      legend.text           = element_text(colour = ink2),
      panel.grid.minor      = element_blank(),
      panel.grid.major      = element_line(colour = line, linewidth = 0.3),
      plot.background       = element_rect(fill = paper, colour = NA),
      panel.background      = element_rect(fill = paper, colour = NA),
      plot.margin           = margin(20, 24, 16, 20)
    )
  if (grid == "x")    th <- th + theme(panel.grid.major.y = element_blank())
  if (grid == "y")    th <- th + theme(panel.grid.major.x = element_blank())
  if (grid == "none") th <- th + theme(panel.grid.major = element_blank())
  th
}
theme_set(theme_tt())
cbar <- function(title = NULL, w = 11)
  guide_colourbar(title = title, barwidth = unit(w, "lines"), barheight = unit(0.5, "lines"),
                  title.position = "top")

src <- "Source: TidyTuesday 2025-03-04 - Long Beach Animal Shelter ({animalshelter})"
paw <- "#7F5539"; leaf <- "#4F772D"; sky <- "#3E7CB1"; heart <- "#C1436A"

lb <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-03-04/longbeach.csv",
  show_col_types = FALSE
) |>
  mutate(stay = as.numeric(outcome_date - intake_date),
         type = fct_lump_n(animal_type, 6, other_level = "other", ties.method = "first"))

# ---- Plot 1: who comes through the door --------------------------------------
p1 <- lb |>
  count(month = floor_date(intake_date, "month"), type) |>
  ggplot(aes(month, n, fill = fct_reorder(type, n, sum))) +
  geom_area(colour = "white", linewidth = 0.15) +
  scale_fill_viridis_d(option = "turbo", end = 0.92, name = NULL) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y", expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Animals taken in each month",
    subtitle = "Long Beach Animal Care Services intakes by species",
    x = NULL, y = "Intakes", caption = src
  )

ggsave("plot1.png", p1, width = 9.6, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 2: how the story ends -----------------------------------------------
p2_dat <- lb |>
  filter(!is.na(outcome_type)) |>
  count(type, outcome_type) |>
  mutate(share = n / sum(n), .by = type) |>
  mutate(outcome_type = fct_lump_n(outcome_type, 7, w = n,
                                   other_level = "other outcomes", ties.method = "first")) |>
  summarise(share = sum(share), .by = c(type, outcome_type)) |>
  mutate(outcome_type = fct_reorder(outcome_type, share, sum))

p2 <- ggplot(p2_dat, aes(share, fct_rev(type), fill = outcome_type)) +
  geom_col(width = 0.72) +
  scale_fill_viridis_d(option = "mako", direction = -1, end = 0.94, name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "What happens to each kind of animal",
    subtitle = "Share of recorded outcomes by species",
    x = "Share of outcomes", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot2.png", p2, width = 9.6, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 3: how long they stay ------------------------------------------------
p3_dat <- lb |>
  filter(!is.na(stay), stay >= 0, stay <= 120, !is.na(outcome_type)) |>
  mutate(outcome_type = fct_lump_n(outcome_type, 6, other_level = "other", ties.method = "first")) |>
  mutate(outcome_type = fct_reorder(outcome_type, stay, median))

p3 <- ggplot(p3_dat, aes(stay + 0.5, outcome_type, fill = after_stat(x))) +
  geom_density_ridges_gradient(scale = 1.6, colour = "white", linewidth = 0.4,
                               rel_min_height = 0.006) +
  scale_fill_viridis_c(option = "viridis", direction = -1, trans = "log10",
                       guide = cbar("Days in the shelter")) +
  scale_x_log10(breaks = c(1, 3, 10, 30, 120)) +
  labs(
    title    = "Days between intake and outcome",
    subtitle = "Stays of up to 120 days, log scale",
    x = "Days in the shelter", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.2, height = 6, dpi = 300, bg = "white")

# ---- Plot 4: the shape of the shelter year -------------------------------------
p4_dat <- lb |>
  mutate(month = month(intake_date, label = TRUE),
         yr = year(intake_date)) |>
  count(yr, month) |>
  filter(yr >= 2017)

p4 <- ggplot(p4_dat, aes(month, factor(yr), fill = n)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  scale_fill_viridis_c(option = "rocket", direction = -1,
                       guide = cbar("Intakes that month")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(limits = rev, expand = c(0, 0)) +
  labs(
    title    = "Kitten season is real",
    subtitle = "Intakes per month and year",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9, height = 5, dpi = 300, bg = "white")

# ---- Plot 5: the colours of a shelter animal -----------------------------------
p5_dat <- lb |>
  filter(animal_type %in% c("cat", "dog")) |>
  count(animal_type, primary_color) |>
  mutate(share = n / sum(n), .by = animal_type) |>
  mutate(tot = sum(n), .by = primary_color) |>
  filter(primary_color %in% head(unique(primary_color[order(-tot)]), 16)) |>
  mutate(primary_color = fct_reorder(str_squish(primary_color), tot))

p5 <- ggplot(p5_dat, aes(share, primary_color, fill = animal_type)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.7) +
  scale_fill_manual(values = c(cat = heart, dog = paw), name = NULL) +
  scale_x_continuous(labels = percent, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "The colours that arrive at the shelter",
    subtitle = "Share of cats and of dogs with each primary colour",
    x = "Share of the species' intakes", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.8, height = 6.2, dpi = 300, bg = "white")
