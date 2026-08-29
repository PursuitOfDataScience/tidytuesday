# TidyTuesday 2025-12-16 -- Roundabouts of the World
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-12-16
# 27,887 roundabouts and traffic circles catalogued worldwide.

library(tidyverse)
library(scales)
library(maps)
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

src <- "Source: TidyTuesday 2025-12-16 - Kittelson roundabout inventory"
tar <- "#22333B"; paint <- "#E9C46A"; kerb <- "#4F772D"; cone <- "#E76F51"

rb <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-12-16/roundabouts_clean.csv",
  show_col_types = FALSE
) |>
  # the file stores longitude in `lat` and latitude in `long`
  rename(lon = lat, latitude = long) |>
  rename(lat = latitude)

# ---- Plot 1: the world's roundabouts ---------------------------------------------
world <- map_data("world") |> filter(region != "Antarctica")

p1 <- ggplot() +
  geom_polygon(data = world, aes(long, lat, group = group), fill = "grey94",
               colour = "white", linewidth = 0.15) +
  geom_point(data = rb, aes(lon, lat, colour = lane_type), size = 0.25,
             alpha = 0.4) +
  coord_map("mollweide", xlim = c(-180, 180), ylim = c(-58, 78)) +
  scale_colour_viridis_d(option = "turbo", end = 0.92, name = NULL,
                         labels = function(x) str_trunc(x, 26)) +
  guides(colour = guide_legend(nrow = 3, override.aes = list(size = 3.5,
                                                             alpha = 1))) +
  labs(
    title    = "Every roundabout in the inventory",
    subtitle = "Coloured by number of lanes",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot1.png", p1, width = 10.4, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 2: which countries build them ------------------------------------------
p2_dat <- rb |>
  count(country, lane_type) |>
  mutate(total = sum(n), .by = country) |>
  filter(country %in% head(unique(country[order(-total)]), 20)) |>
  mutate(country = fct_reorder(str_trunc(country, 26), total),
         lane_type = fct_lump_n(lane_type, 5, w = n, other_level = "Other", ties.method = "first"))

p2 <- ggplot(p2_dat, aes(n, country, fill = lane_type)) +
  geom_col(width = 0.72) +
  scale_fill_viridis_d(option = "turbo", end = 0.9, name = NULL,
                       labels = function(x) str_trunc(x, 26)) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "The countries with the most roundabouts on record",
    subtitle = "Entries in the inventory by country and lane type",
    x = "Roundabouts", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 3: a construction boom ---------------------------------------------------
p3 <- rb |>
  filter(year_completed >= 1950, year_completed <= 2023) |>
  count(year_completed, functional_class) |>
  ggplot(aes(year_completed, n, fill = functional_class)) +
  geom_col(width = 0.9) +
  scale_fill_manual(values = c(`Other (At-Grade)` = tar,
                               `Freeway Ramps (Grade-Separated)` = cone,
                               Unknown = "grey72"), name = NULL,
                    labels = function(x) str_trunc(x, 34)) +
  scale_x_continuous(breaks = seq(1950, 2020, 10)) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "When the roundabouts were built",
    subtitle = "Completions per year in the inventory",
    x = NULL, y = "Roundabouts completed", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot3.png", p3, width = 9.6, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 4: approaches and driveways ------------------------------------------------
p4_dat <- rb |>
  filter(approaches > 0, approaches <= 8, driveways <= 14) |>
  count(approaches, driveways)

p4 <- ggplot(p4_dat, aes(approaches, driveways, fill = n)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  scale_fill_viridis_c(option = "mako", direction = -1, trans = "log10",
                       labels = comma, guide = cbar("Roundabouts")) +
  scale_x_continuous(breaks = 1:8, expand = c(0, 0)) +
  scale_y_continuous(breaks = seq(0, 14, 2), expand = c(0, 0)) +
  labs(
    title    = "How many roads meet at a roundabout",
    subtitle = "Approaches against driveways entering the circle",
    x = "Approaches", y = "Driveways", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 8.8, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 5: what was there before ------------------------------------------------------
p5 <- rb |>
  filter(year_completed >= 1990, year_completed <= 2023,
         previous_control_type != "Unknown") |>
  count(year_completed, previous_control_type) |>
  mutate(share = n / sum(n), .by = year_completed) |>
  mutate(previous_control_type = fct_reorder(previous_control_type, n, sum)) |>
  ggplot(aes(year_completed, share, fill = previous_control_type)) +
  geom_area(colour = "white", linewidth = 0.25) +
  scale_fill_viridis_d(option = "rocket", direction = -1, end = 0.92, name = NULL) +
  scale_x_continuous(breaks = seq(1990, 2020, 5), expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "What the roundabout replaced",
    subtitle = "Previous traffic control at the junction, where recorded",
    x = NULL, y = "Share of completions", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot5.png", p5, width = 9.6, height = 5.6, dpi = 300, bg = "white")
