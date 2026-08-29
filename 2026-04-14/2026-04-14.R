# TidyTuesday 2026-04-14 -- Southern Ocean Seabird Observations
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-04-14
# 49,019 seabird sightings from 12,310 ship records in the Southern Ocean.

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

src  <- "Source: TidyTuesday 2026-04-14 - Southern Ocean seabird surveys"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-04-14/"
ocean <- "#0B2545"; foam <- "#8DA9C4"; wing <- "#E9C46A"; storm <- "#A4243B"

birds  <- read_csv(paste0(base, "birds.csv"),          show_col_types = FALSE)
ships  <- read_csv(paste0(base, "ships.csv"),          show_col_types = FALSE)
bft    <- read_csv(paste0(base, "beaufort_scale.csv"), show_col_types = FALSE)
sea    <- read_csv(paste0(base, "sea_states.csv"),     show_col_types = FALSE)

obs <- birds |> left_join(ships, by = "record_id")

# ---- Plot 1: where the ships went ------------------------------------------------
world <- map_data("world")

p1_dat <- ships |>
  filter(!is.na(latitude), !is.na(longitude), longitude > 40)

p1 <- ggplot() +
  geom_polygon(data = world, aes(long, lat, group = group), fill = "grey92",
               colour = "white", linewidth = 0.15) +
  geom_point(data = p1_dat, aes(longitude, latitude, colour = season),
             size = 0.5, alpha = 0.5) +
  coord_map("albers", lat0 = -60, lat1 = -30, xlim = c(45, 180),
            ylim = c(-70, -18)) +
  scale_colour_manual(values = c(summer = wing, autumn = storm,
                                 winter = ocean, spring = "#4F772D"),
                      name = NULL, labels = str_to_sentence) +
  guides(colour = guide_legend(nrow = 1,
                               override.aes = list(size = 4, alpha = 1))) +
  labs(
    title    = "Where the seabird surveys were made",
    subtitle = "Ship positions in the Southern Ocean, coloured by season",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot1.png", p1, width = 10.4, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 2: the birds most often seen ------------------------------------------
p2_dat <- birds |>
  filter(!is.na(species_common_name), !is.na(count)) |>
  summarise(records = n(), birds = sum(pmin(count, 5000)),
            .by = species_common_name) |>
  slice_max(records, n = 24, with_ties = FALSE) |>
  mutate(species_common_name = fct_reorder(str_trunc(species_common_name, 34),
                                           records))

p2 <- ggplot(p2_dat, aes(records, species_common_name)) +
  geom_segment(aes(x = 0, xend = records, yend = species_common_name),
               colour = "grey85", linewidth = 0.9) +
  geom_point(aes(size = birds, colour = birds)) +
  scale_colour_viridis_c(option = "mako", direction = -1, trans = "log10",
                         labels = comma,
                         guide = cbar("Birds counted (capped at 5,000 per record)")) +
  scale_size_area(max_size = 8, guide = "none") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.07))) +
  labs(
    title    = "The seabirds of the Southern Ocean",
    subtitle = "Observation records per species",
    x = "Observation records", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.8, height = 7, dpi = 300, bg = "white")

# ---- Plot 3: birds and the weather ------------------------------------------------
p3_dat <- obs |>
  filter(!is.na(wind_speed_class), !is.na(count), count < 5000) |>
  left_join(bft, by = "wind_speed_class") |>
  mutate(wind = fct_reorder(wind_description, wind_speed_class))

p3 <- ggplot(p3_dat, aes(count, wind, fill = wind_speed_class)) +
  geom_boxplot(width = 0.6, outlier.shape = NA, alpha = 0.65, linewidth = 0.35,
               colour = "grey30") +
  scale_fill_viridis_c(option = "mako", direction = -1,
                       guide = cbar("Beaufort force")) +
  scale_x_log10(labels = comma) +
  labs(
    title    = "Do birds follow the wind?",
    subtitle = "Birds counted per observation, by Beaufort force; log scale",
    x = "Birds counted", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.4, height = 6, dpi = 300, bg = "white")

# ---- Plot 4: what the birds were doing ---------------------------------------------
behaviours <- c(feeding = "Feeding", sitting_on_water = "Sitting on water",
                flying_past = "Flying past", following_ship = "Following the ship",
                accompanying = "Accompanying", sitting_on_ice = "Sitting on ice",
                sitting_on_ship = "Sitting on the ship",
                naturally_feeding = "Naturally feeding")

p4_dat <- birds |>
  filter(!is.na(species_common_name)) |>
  mutate(sp = fct_lump_n(species_common_name, 12, other_level = "Other species", ties.method = "first")) |>
  select(sp, all_of(names(behaviours))) |>
  pivot_longer(-sp, names_to = "behaviour", values_to = "yes") |>
  filter(!is.na(yes)) |>
  summarise(share = mean(yes), .by = c(sp, behaviour)) |>
  mutate(behaviour = factor(behaviours[behaviour], behaviours),
         sp = fct_reorder(str_trunc(sp, 30), share, sum))

p4 <- ggplot(p4_dat, aes(behaviour, sp, fill = share)) +
  geom_tile(colour = "white", linewidth = 0.7) +
  scale_fill_viridis_c(option = "rocket", direction = -1, labels = percent,
                       guide = cbar("Share of records showing the behaviour")) +
  scale_x_discrete(expand = c(0, 0), labels = function(x) str_wrap(x, 12)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "What the birds were doing",
    subtitle = "Share of each species' records flagged with each behaviour",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9.6, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 5: forty years of surveying -----------------------------------------------
p5_dat <- ships |>
  mutate(year = year(date)) |>
  count(year, observer) |>
  mutate(total = sum(n), .by = observer) |>
  mutate(observer = fct_lump_n(observer, 8, w = n, other_level = "Other observers", ties.method = "first")) |>
  summarise(n = sum(n), .by = c(year, observer))

p5 <- ggplot(p5_dat, aes(year, n, fill = fct_reorder(observer, n, sum))) +
  geom_col(width = 0.9) +
  scale_fill_viridis_d(option = "turbo", end = 0.94, name = NULL) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 3)) +
  labs(
    title    = "Who did the counting",
    subtitle = "Ship records per year by observer",
    x = NULL, y = "Ship records", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 9.6, height = 6, dpi = 300, bg = "white")
