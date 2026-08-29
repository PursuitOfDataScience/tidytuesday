# TidyTuesday 2026-05-05 -- A Century of Italian Industry
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-05-05
# Historical production series for food, textiles and transport, 1861-1985.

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

src  <- "Source: TidyTuesday 2026-05-05 - historical industrial production series"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-05-05/"
wheat <- "#C8963E"; loom <- "#7B4B94"; steel <- "#4A5759"; vine <- "#A4243B"

food   <- read_csv(paste0(base, "food_beverages.csv"), show_col_types = FALSE)
tex    <- read_csv(paste0(base, "textiles.csv"),       show_col_types = FALSE)
trans  <- read_csv(paste0(base, "transport.csv"),      show_col_types = FALSE)

tidy_long <- function(d, sector) d |>
  pivot_longer(-Year, names_to = "series", values_to = "value") |>
  filter(!is.na(value)) |>
  mutate(series = str_replace_all(series, "_", " "), sector = sector)

all_series <- bind_rows(tidy_long(food, "Food and drink"),
                        tidy_long(tex, "Textiles"),
                        tidy_long(trans, "Transport"))

# ---- Plot 1: food and drink over a century ---------------------------------------
p1 <- tidy_long(food, "Food and drink") |>
  ggplot(aes(Year, value, colour = series)) +
  geom_line(linewidth = 0.9) +
  facet_wrap(~series, scales = "free_y") +
  scale_colour_viridis_d(option = "turbo", end = 0.92, guide = "none") +
  scale_x_continuous(breaks = seq(1880, 1980, 40)) +
  scale_y_continuous(labels = label_number(scale_cut = cut_short_scale())) +
  labs(
    title    = "A century of Italian food and drink production",
    subtitle = "Each series on its own vertical scale",
    x = NULL, y = "Production", caption = src
  )

ggsave("plot1.png", p1, width = 9.8, height = 6, dpi = 300, bg = "white")

# ---- Plot 2: the textile mills ------------------------------------------------------
p2 <- tidy_long(tex, "Textiles") |>
  filter(!str_starts(series, "Total")) |>
  ggplot(aes(Year, value, fill = series)) +
  geom_area(colour = "white", linewidth = 0.2) +
  scale_fill_viridis_d(option = "mako", direction = -1, end = 0.94, name = NULL) +
  scale_x_continuous(breaks = seq(1870, 1980, 20), expand = c(0, 0)) +
  scale_y_continuous(labels = label_number(scale_cut = cut_short_scale()),
                     expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Yarn and cloth",
    subtitle = "Italian textile production by material",
    x = NULL, y = "Production", caption = src
  )

ggsave("plot2.png", p2, width = 9.6, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 3: ships and cars ------------------------------------------------------------
p3 <- trans |>
  select(Year, `Ships launched` = Ships_launched,
         `Passenger cars` = Passenger_cars,
         `Carriages and trailers` = Carriages_and_trailers,
         `Rail cars and locomotives` = Rail_cars_and_electric_locomotives) |>
  pivot_longer(-Year) |>
  filter(!is.na(value), value > 0) |>
  ggplot(aes(Year, value, colour = name)) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = c(`Ships launched` = steel,
                                 `Passenger cars` = vine,
                                 `Carriages and trailers` = wheat,
                                 `Rail cars and locomotives` = loom), name = NULL) +
  scale_x_continuous(breaks = seq(1860, 1980, 20)) +
  scale_y_log10(labels = label_number(scale_cut = cut_short_scale())) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "From shipyards to car factories",
    subtitle = "Units produced per year, log scale",
    x = NULL, y = "Units produced", caption = src
  )

ggsave("plot3.png", p3, width = 9.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 4: how complete the record is ---------------------------------------------
p4_dat <- all_series |>
  summarise(first = min(Year), last = max(Year), n = n(),
            .by = c(sector, series)) |>
  mutate(series = fct_reorder(series, first))

p4 <- ggplot(p4_dat, aes(y = series)) +
  geom_segment(aes(x = first, xend = last, yend = series, colour = sector),
               linewidth = 2.4, lineend = "round") +
  geom_point(aes(x = first, size = n), colour = "grey25", alpha = 0.7) +
  scale_colour_manual(values = c(`Food and drink` = wheat, Textiles = loom,
                                 Transport = steel), name = NULL) +
  scale_size_area(max_size = 4, name = "Years of data") +
  scale_x_continuous(breaks = seq(1860, 1980, 20)) +
  labs(
    title    = "What the statisticians recorded, and when",
    subtitle = "First to last year of each production series",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(size = rel(0.72)))

ggsave("plot4.png", p4, width = 9.4, height = 7, dpi = 300, bg = "white")

# ---- Plot 5: everything, indexed to 1900 ---------------------------------------------
p5_dat <- all_series |>
  mutate(base = value[which.min(abs(Year - 1900))], .by = series) |>
  filter(!is.na(base), base > 0, Year >= 1880, Year <= 1985) |>
  mutate(index = value / base)

p5 <- ggplot(p5_dat, aes(Year, index, group = series, colour = sector)) +
  geom_hline(yintercept = 1, colour = "grey70", linetype = "22") +
  geom_line(linewidth = 0.7, alpha = 0.8) +
  facet_wrap(~sector, ncol = 1) +
  scale_colour_manual(values = c(`Food and drink` = wheat, Textiles = loom,
                                 Transport = steel), guide = "none") +
  scale_x_continuous(breaks = seq(1880, 1980, 20)) +
  scale_y_log10(labels = label_number()) +
  labs(
    title    = "Everything, indexed to its 1900 level",
    subtitle = "Each series relative to its own value around 1900, log scale",
    x = NULL, y = "Index (1900 = 1)", caption = src
  )

ggsave("plot5.png", p5, width = 9.4, height = 7, dpi = 300, bg = "white")
