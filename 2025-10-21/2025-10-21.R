# TidyTuesday 2025-10-21 -- UK Historic Weather Stations
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-10-21
# 39,148 monthly observations from 37 Met Office stations, 1853-2024.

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

src  <- "Source: TidyTuesday 2025-10-21 - UK Met Office historic station data"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-10-21/"
warm <- "#E4572E"; cold <- "#2A6F97"; rain <- "#3E7CB1"; sun <- "#E9C46A"

met  <- read_csv(paste0(base, "historic_station_met.csv"), show_col_types = FALSE)
meta <- read_csv(paste0(base, "station_meta.csv"),         show_col_types = FALSE)

met <- met |> left_join(meta, by = "station")

# ---- Plot 1: a century and a half of warming ------------------------------------
p1_dat <- met |>
  filter(!is.na(tmax), !is.na(tmin)) |>
  mutate(tmean = (tmax + tmin) / 2) |>
  summarise(tmean = mean(tmean), n = n(), .by = c(station_name, year)) |>
  filter(n == 12)

p1 <- ggplot(p1_dat, aes(year, tmean, group = station_name)) +
  geom_line(colour = "grey85", linewidth = 0.35) +
  geom_smooth(aes(group = 1), method = "loess", formula = y ~ x, span = 0.25,
              colour = warm, fill = "#F6D3C6", linewidth = 1.2) +
  scale_x_continuous(breaks = seq(1860, 2020, 20)) +
  scale_y_continuous(labels = label_number(suffix = "°C")) +
  labs(
    title    = "Mean annual temperature at 37 UK stations",
    subtitle = "Thin lines are stations; the thick line is a smoothed average across all of them",
    x = NULL, y = "Mean of daily max and min", caption = src
  )

ggsave("plot1.png", p1, width = 9.6, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 2: the map of the network ------------------------------------------------
uk <- map_data("world", region = c("UK", "Ireland")) |>
  filter(long > -11, long < 3, lat > 49, lat < 61)

p2_dat <- met |>
  filter(!is.na(tmax)) |>
  summarise(tmax = mean(tmax), rain = mean(rain, na.rm = TRUE),
            first = min(year), .by = c(station_name, lng, lat))

p2 <- ggplot() +
  geom_polygon(data = uk, aes(long, lat, group = group), fill = "grey94",
               colour = "white", linewidth = 0.3) +
  geom_point(data = p2_dat, aes(lng, lat, colour = tmax, size = rain)) +
  geom_text_repel(data = p2_dat, aes(lng, lat, label = str_trunc(station_name, 18)),
                  size = 2.7, colour = "grey20", bg.color = "white", bg.r = 0.14,
                  box.padding = 0.6, point.padding = 0.2, force = 18,
                  max.iter = 60000, seed = 11, max.overlaps = Inf,
                  segment.colour = "grey65", segment.size = 0.25,
                  min.segment.length = 0.1) +
  coord_map("albers", lat0 = 50, lat1 = 60, xlim = c(-11, 3), ylim = c(49.5, 61)) +
  scale_colour_gradientn(colours = c(cold, "#A8C6E8", sun, warm),
                         labels = label_number(suffix = "°C"),
                         guide = cbar("Mean monthly maximum")) +
  scale_size_area(max_size = 6, labels = label_number(suffix = " mm"),
                  name = "Mean monthly rainfall") +
  labs(
    title    = "The Met Office historic station network",
    subtitle = "Long-running UK stations, warmest to coldest",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot2.png", p2, width = 7.8, height = 10.4, dpi = 300, bg = "white")

# ---- Plot 3: the seasonal cycle, station by station --------------------------------
p3_dat <- met |>
  filter(!is.na(tmax), !is.na(tmin)) |>
  summarise(tmax = mean(tmax), tmin = mean(tmin), .by = c(station_name, month)) |>
  mutate(station_name = fct_reorder(station_name, tmax, mean))

p3 <- ggplot(p3_dat, aes(month(month, label = TRUE), station_name)) +
  geom_tile(aes(fill = tmax), colour = "white", linewidth = 0.5) +
  scale_fill_gradientn(colours = c(cold, "#A8C6E8", "#F6EAC2", sun, warm),
                       labels = label_number(suffix = "°C"),
                       guide = cbar("Mean monthly maximum temperature")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "The shape of the British year",
    subtitle = "Mean monthly maximum temperature at each station",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text.y = element_text(size = rel(0.7)))

ggsave("plot3.png", p3, width = 9.2, height = 7, dpi = 300, bg = "white")

# ---- Plot 4: rain and sun ------------------------------------------------------------
p4_dat <- met |>
  filter(!is.na(rain), !is.na(sun)) |>
  summarise(rain = sum(rain), sun = sum(sun), n = n(),
            .by = c(station_name, year)) |>
  filter(n == 12)

p4 <- ggplot(p4_dat, aes(rain, sun)) +
  geom_point(aes(colour = year), size = 1.4, alpha = 0.5) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey25", fill = "grey88",
              linewidth = 0.9) +
  scale_colour_viridis_c(option = "mako", direction = -1, guide = cbar("Year")) +
  scale_x_continuous(labels = label_number(suffix = " mm")) +
  scale_y_continuous(labels = label_number(suffix = " h")) +
  labs(
    title    = "Wet years are dull years",
    subtitle = "Annual rainfall against annual sunshine, station-years with a full record",
    x = "Annual rainfall", y = "Annual sunshine", caption = src
  )

ggsave("plot4.png", p4, width = 9.2, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 5: frost is disappearing -----------------------------------------------------
p5_dat <- met |>
  filter(!is.na(af)) |>
  summarise(af = sum(af), n = n(), .by = c(station_name, year)) |>
  filter(n == 12, year >= 1900) |>
  summarise(af = mean(af), stations = n(), .by = year)

p5 <- ggplot(p5_dat, aes(year, af)) +
  geom_col(aes(fill = af), width = 0.85) +
  geom_smooth(method = "loess", formula = y ~ x, span = 0.3, se = FALSE,
              colour = "grey20", linewidth = 1) +
  scale_fill_gradientn(colours = c("#DCEBF5", "#7FB2D6", cold), guide = "none") +
  scale_x_continuous(breaks = seq(1900, 2020, 20)) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Days of air frost per year",
    subtitle = "Mean across stations with a complete twelve-month record",
    x = NULL, y = "Air frost days", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 9.4, height = 5.2, dpi = 300, bg = "white")
