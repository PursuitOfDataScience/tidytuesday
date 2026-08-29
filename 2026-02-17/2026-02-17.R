# TidyTuesday 2026-02-17 -- Ninety Years of New Zealand Agriculture
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-02-17
# 4,739 annual agricultural statistics for years ending June 1935-2024.

library(tidyverse)
library(scales)
library(ggrepel)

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

src <- "Source: TidyTuesday 2026-02-17 - Stats NZ agricultural production statistics"
pasture <- "#4F772D"; wool <- "#C8963E"; milk <- "#3E7CB1"; soil <- "#7F5539"

ag <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-02-17/dataset.csv",
  show_col_types = FALSE
) |>
  rename(year = year_ended_june)

# ---- Plot 1: the livestock story --------------------------------------------------
stock <- c("Total Sheep", "Total Beef Cattle",
           "Total Dairy Cattle (including Bobby Calves)", "Total Deer",
           "Total Pigs")

p1 <- ag |>
  filter(measure %in% stock) |>
  mutate(measure = str_remove(measure, " \\(including Bobby Calves\\)")) |>
  ggplot(aes(year, value, colour = measure)) +
  geom_line(linewidth = 1.1) +
  scale_colour_manual(values = c(`Total Sheep` = wool,
                                 `Total Beef Cattle` = soil,
                                 `Total Dairy Cattle` = milk,
                                 `Total Deer` = pasture,
                                 `Total Pigs` = "#C1436A"), name = NULL) +
  scale_x_continuous(breaks = seq(1935, 2025, 15)) +
  scale_y_log10(labels = label_number(scale_cut = cut_short_scale())) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "Ninety years of New Zealand livestock",
    subtitle = "Animals on farms at 30 June, log scale",
    x = NULL, y = "Animals", caption = src
  )

ggsave("plot1.png", p1, width = 9.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 2: what the statistics measure --------------------------------------------
p2_dat <- ag |>
  count(value_label) |>
  mutate(value_label = fct_reorder(str_trunc(value_label, 36), n))

p2 <- ggplot(p2_dat, aes(n, value_label, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#CBE0BF", pasture, "#22371A"), guide = "none") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "What Stats NZ has counted",
    subtitle = "Observations per unit of measurement",
    x = "Observations", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8.8, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 3: the crops ---------------------------------------------------------------
p3_dat <- ag |>
  filter(str_detect(measure, "\\(yield\\)")) |>
  mutate(crop = str_remove(measure, " \\(yield\\)"))

p3 <- ggplot(p3_dat, aes(year, value, colour = crop)) +
  geom_line(linewidth = 0.9) +
  facet_wrap(~crop, scales = "free_y") +
  scale_colour_viridis_d(option = "turbo", end = 0.92, guide = "none") +
  scale_x_continuous(breaks = seq(1940, 2020, 30)) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "Crop yields since 1935",
    subtitle = "Reported yield for each crop; note the free vertical scales",
    x = NULL, y = "Yield", caption = src
  )

ggsave("plot3.png", p3, width = 9.8, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 4: the longest-running series -----------------------------------------------
p4_dat <- ag |>
  summarise(first = min(year), last = max(year), n = n(),
            label = value_label[1], .by = measure) |>
  filter(n >= 60) |>
  mutate(measure = fct_reorder(str_trunc(measure, 38), first))

p4 <- ggplot(p4_dat, aes(y = measure)) +
  geom_segment(aes(x = first, xend = last, yend = measure, colour = n),
               linewidth = 2.2, lineend = "round") +
  scale_colour_viridis_c(option = "mako", direction = -1,
                         guide = cbar("Years of data")) +
  scale_x_continuous(breaks = seq(1935, 2025, 15)) +
  labs(
    title    = "The long-running agricultural series",
    subtitle = "Measures with at least 60 years of observations",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(size = rel(0.66)))

ggsave("plot4.png", p4, width = 9.4, height = 7.6, dpi = 300, bg = "white")

# ---- Plot 5: sheep against dairy -------------------------------------------------------
p5_dat <- ag |>
  filter(measure %in% c("Total Sheep",
                        "Total Dairy Cattle (including Bobby Calves)")) |>
  mutate(measure = str_remove(measure, " \\(including Bobby Calves\\)")) |>
  select(year, measure, value) |>
  pivot_wider(names_from = measure, values_from = value) |>
  drop_na()

p5 <- ggplot(p5_dat, aes(`Total Dairy Cattle`, `Total Sheep`)) +
  geom_path(colour = "grey82", linewidth = 0.6) +
  geom_point(aes(colour = year), size = 2.6) +
  geom_text_repel(data = filter(p5_dat, year %% 10 == 5),
                  aes(label = year), size = 3, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.5, force = 5,
                  seed = 3, max.overlaps = Inf, segment.colour = "grey65") +
  scale_colour_viridis_c(option = "inferno", direction = -1, end = 0.9,
                         guide = cbar("Year ending June")) +
  scale_x_continuous(labels = label_number(scale_cut = cut_short_scale())) +
  scale_y_continuous(labels = label_number(scale_cut = cut_short_scale())) +
  labs(
    title    = "The great swap: sheep out, dairy in",
    subtitle = "New Zealand sheep against dairy cattle, one point per year",
    x = "Dairy cattle", y = "Sheep", caption = src
  )

ggsave("plot5.png", p5, width = 9.2, height = 6.2, dpi = 300, bg = "white")
