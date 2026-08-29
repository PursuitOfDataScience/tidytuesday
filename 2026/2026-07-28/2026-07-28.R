# TidyTuesday 2026-07-28 -- Australian Nature Tourism
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-07-28
# 40,051 species occurrences, regional tourism trips and station weather.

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

src  <- "Source: TidyTuesday 2026-07-28 - Atlas of Living Australia, Tourism Research Australia"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-07-28/"
opal <- c(Orchid = "#B5179E", `Gouldian finch` = "#E9A03C",
          `Manta ray` = "#2A6F97", Glowworm = "#4F772D")

occ  <- read_csv(paste0(base, "occurrences.csv"), show_col_types = FALSE)
tour <- read_csv(paste0(base, "tourism.csv"),     show_col_types = FALSE)
wx   <- read_csv(paste0(base, "weather.csv"),     show_col_types = FALSE)

occ <- occ |> mutate(organism_name = factor(organism_name, names(opal)))

# ---- Plot 1: the map of sightings ---------------------------------------------------
aus <- map_data("world", region = "Australia") |>
  filter(long > 110, long < 156, lat > -45, lat < -9)

p1 <- ggplot() +
  geom_polygon(data = aus, aes(long, lat, group = group), fill = "grey93",
               colour = "white", linewidth = 0.3) +
  geom_point(data = occ, aes(obs_lon, obs_lat, colour = organism_name),
             size = 0.4, alpha = 0.4) +
  coord_map("albers", lat0 = -18, lat1 = -36, xlim = c(112, 155),
            ylim = c(-44, -9.5)) +
  scale_colour_manual(values = opal, name = NULL) +
  guides(colour = guide_legend(nrow = 1,
                               override.aes = list(size = 4, alpha = 1))) +
  labs(
    title    = "Four things people travel to see",
    subtitle = "Recorded occurrences of orchids, Gouldian finches, manta rays and glowworms",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot1.png", p1, width = 9, height = 8.2, dpi = 300, bg = "white")

# ---- Plot 2: the season of each species -----------------------------------------------
p2_dat <- occ |>
  filter(!is.na(month)) |>
  count(organism_name, month) |>
  mutate(share = n / sum(n), .by = organism_name)

p2 <- ggplot(p2_dat, aes(month(month, label = TRUE), share,
                         colour = organism_name, group = organism_name)) +
  geom_hline(yintercept = 1 / 12, colour = "grey78", linetype = "22") +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2) +
  scale_colour_manual(values = opal, name = NULL) +
  scale_y_continuous(labels = percent) +
  guides(colour = guide_legend(nrow = 1)) +
  labs(
    title    = "Each species has its month",
    subtitle = "Share of a species' records falling in each calendar month",
    x = NULL, y = "Share of the species' records", caption = src
  )

ggsave("plot2.png", p2, width = 9.6, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 3: the hour of the sighting ---------------------------------------------------
p3_dat <- occ |>
  filter(time != "00:00:00") |>
  count(organism_name, hour) |>
  mutate(share = n / sum(n), .by = organism_name)

p3 <- ggplot(p3_dat, aes(hour, share, fill = organism_name)) +
  geom_col(width = 0.9) +
  facet_wrap(~organism_name, ncol = 2, scales = "free_y") +
  scale_fill_manual(values = opal, guide = "none") +
  scale_x_continuous(breaks = seq(0, 21, 3),
                     labels = function(x) sprintf("%02d:00", x)) +
  scale_y_continuous(labels = percent, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "When people record each species",
    subtitle = "Share of records by hour of day, excluding records timed at midnight",
    x = NULL, y = "Share of the species' records", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot3.png", p3, width = 9.6, height = 6, dpi = 300, bg = "white")

# ---- Plot 4: tourism through the pandemic -------------------------------------------------
p4_dat <- tour |>
  summarise(trips = sum(trips), .by = c(year, quarter, purpose)) |>
  mutate(period = year + (quarter - 1) / 4)

p4 <- ggplot(p4_dat, aes(period, trips, colour = purpose)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 1.8) +
  scale_colour_manual(values = c(Holiday = "#E9A03C", Business = "#2A6F97"),
                      name = NULL) +
  scale_x_continuous(breaks = 2014:2022) +
  scale_y_continuous(labels = label_number(scale_cut = cut_short_scale())) +
  labs(
    title    = "Australian domestic trips by quarter",
    subtitle = "Thousands of trips summed across all tourism regions",
    x = NULL, y = "Trips (thousands)", caption = src
  )

ggsave("plot4.png", p4, width = 9.4, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: the weather people travel in --------------------------------------------------
p5_dat <- wx |>
  filter(!is.na(max), !is.na(min)) |>
  mutate(month = month(month, label = TRUE))

p5 <- ggplot(p5_dat, aes(month, fill = ws_id)) +
  geom_boxplot(aes(y = max), width = 0.6, outlier.shape = NA, alpha = 0.5,
               linewidth = 0.3, colour = "grey30", show.legend = FALSE) +
  stat_summary(aes(y = min, colour = "Daily minimum"), fun = median,
               geom = "line", group = 1, linewidth = 1.1) +
  stat_summary(aes(y = max, colour = "Daily maximum"), fun = median,
               geom = "line", group = 1, linewidth = 1.1) +
  scale_fill_viridis_d(option = "mako", direction = -1, end = 0.9) +
  scale_colour_manual(values = c(`Daily maximum` = "#E4572E",
                                 `Daily minimum` = "#2A6F97"), name = NULL) +
  scale_y_continuous(labels = label_number(suffix = "°C")) +
  labs(
    title    = "The Australian weather year",
    subtitle = "Daily maxima at eleven stations, with the national median max and min",
    x = NULL, y = "Temperature", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 9.6, height = 5.6, dpi = 300, bg = "white")
