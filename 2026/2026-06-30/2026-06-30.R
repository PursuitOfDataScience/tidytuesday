# TidyTuesday 2026-06-30 -- Irish Shipwrecks
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-06-30
# 17,981 wrecks in the Irish Wreck Inventory, 1306 to 2017.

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

src <- "Source: TidyTuesday 2026-06-30 - Irish National Monuments Service Wreck Inventory"
sea <- "#0B2545"; hull <- "#7F5539"; foam <- "#8DA9C4"; rust <- "#A4243B"

wrecks <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-06-30/wreck_inventory.csv",
  show_col_types = FALSE
)

# ---- Plot 1: seven centuries of wrecks ---------------------------------------------
p1 <- wrecks |>
  filter(!is.na(year), year >= 1700, year <= 2017) |>
  mutate(cls = fct_lump_n(classification, 7, other_level = "Other or unknown", ties.method = "first")) |>
  count(decade = 10 * (year %/% 10), cls) |>
  ggplot(aes(decade, n, fill = fct_reorder(cls, n, sum))) +
  geom_col(width = 9) +
  scale_fill_viridis_d(option = "mako", direction = -1, end = 0.94, name = NULL) +
  scale_x_continuous(breaks = seq(1700, 2010, 40)) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Wrecks recorded on the Irish coast",
    subtitle = "Wrecks per decade by vessel type",
    x = NULL, y = "Wrecks", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 2: the map of the graveyard --------------------------------------------------
coast <- map_data("world", region = c("Ireland", "UK")) |>
  filter(long > -26, long < -3, lat > 46, lat < 58)

p2_dat <- wrecks |>
  filter(!is.na(latitude), !is.na(longitude)) |>
  mutate(cls = fct_lump_n(classification, 6, other_level = "Other or unknown", ties.method = "first"))

p2 <- ggplot() +
  geom_polygon(data = coast, aes(long, lat, group = group), fill = "grey92",
               colour = "white", linewidth = 0.25) +
  geom_point(data = p2_dat, aes(longitude, latitude, colour = cls), size = 0.5,
             alpha = 0.55) +
  coord_map("albers", lat0 = 48, lat1 = 56, xlim = c(-25, -4), ylim = c(46.5, 57.5)) +
  scale_colour_viridis_d(option = "turbo", end = 0.94, name = NULL) +
  guides(colour = guide_legend(nrow = 3,
                               override.aes = list(size = 3.5, alpha = 1))) +
  labs(
    title    = "Where the ships went down",
    subtitle = "The 3,564 wrecks with recorded coordinates",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot2.png", p2, width = 9, height = 8.4, dpi = 300, bg = "white")

# ---- Plot 3: the deadliest days ---------------------------------------------------------
p3_dat <- wrecks |>
  filter(!is.na(date)) |>
  count(date) |>
  slice_max(n, n = 20, with_ties = FALSE) |>
  mutate(lab = fct_reorder(format(date, "%d %B %Y"), n))

p3 <- ggplot(p3_dat, aes(n, lab, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#C6D3E0", sea, "#03101F"), guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "The worst days on the Irish coast",
    subtitle = "Wrecks recorded on a single date",
    x = "Wrecks", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.8, height = 6, dpi = 300, bg = "white")

# ---- Plot 4: the season of shipwreck ------------------------------------------------------
p4_dat <- wrecks |>
  filter(!is.na(date)) |>
  mutate(month = month(date, label = TRUE),
         century = 100 * (year(date) %/% 100) + 1) |>
  filter(century >= 1701) |>
  count(century, month) |>
  mutate(share = n / sum(n), .by = century)

p4 <- ggplot(p4_dat, aes(month, share, fill = factor(century))) +
  geom_col(position = position_dodge(width = 0.8), width = 0.72) +
  geom_hline(yintercept = 1 / 12, colour = "grey45", linetype = "22") +
  scale_fill_viridis_d(option = "rocket", direction = -1, end = 0.85,
                       name = NULL,
                       labels = function(x) paste0(as.integer(x) %/% 100 + 1, "th c.")) +
  scale_y_continuous(labels = percent, expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Winter storms wreck ships",
    subtitle = "Share of each century's dated wrecks by month",
    x = NULL, y = "Share of the century's wrecks", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot4.png", p4, width = 9.6, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: the names of lost ships ------------------------------------------------------
p5_dat <- wrecks |>
  filter(wreck_name != "Unknown") |>
  count(wreck_name) |>
  slice_max(n, n = 26, with_ties = FALSE) |>
  mutate(wreck_name = fct_reorder(wreck_name, n))

p5 <- ggplot(p5_dat, aes(n, wreck_name)) +
  geom_segment(aes(x = 0, xend = n, yend = wreck_name), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.4) +
  scale_colour_gradientn(colours = c("#D8C0A8", hull, "#3D2A16"),
                         guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  labs(
    title    = "The most common names of wrecked ships",
    subtitle = "Vessels sharing a name in the inventory",
    x = "Wrecks", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.6, height = 6.8, dpi = 300, bg = "white")
