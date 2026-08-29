# TidyTuesday 2025-05-20 -- Water Quality at Sydney Beaches
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-05-20
# 123,530 enterococci readings at 79 Sydney swim sites, plus daily weather.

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

src  <- "Source: TidyTuesday 2025-05-20 - NSW Beachwatch and Bureau of Meteorology"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-05-20/"
sea <- "#1B7A8C"; sand <- "#E9C46A"; warn <- "#E76F51"; deep <- "#264653"

wq <- read_csv(paste0(base, "water_quality.csv"), show_col_types = FALSE)
wx <- read_csv(paste0(base, "weather.csv"),       show_col_types = FALSE)

# NSW guideline: enterococci above 200 cfu/100 mL is a swim-quality exceedance.
wq <- wq |> mutate(exceed = enterococci_cfu_100ml > 200)

# ---- Plot 1: thirty years of readings ------------------------------------------
p1 <- wq |>
  filter(!is.na(exceed)) |>
  mutate(year = year(date)) |>
  summarise(rate = mean(exceed), n = n(), .by = c(year, region)) |>
  filter(n >= 100) |>
  ggplot(aes(year, rate, colour = region)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.5) +
  scale_colour_viridis_d(option = "mako", end = 0.9, name = NULL) +
  scale_y_continuous(labels = percent) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "How often Sydney's water fails the guideline",
    subtitle = "Share of samples above 200 enterococci per 100 mL, by region",
    x = NULL, y = "Share of samples above the guideline", caption = src
  )

ggsave("plot1.png", p1, width = 9.4, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 2: the dirtiest and cleanest sites -----------------------------------
p2_dat <- wq |>
  filter(!is.na(exceed)) |>
  summarise(rate = mean(exceed), n = n(), region = first(region), .by = swim_site) |>
  filter(n >= 300) |>
  slice_max(rate, n = 26, with_ties = FALSE) |>
  mutate(swim_site = fct_reorder(swim_site, rate))

p2 <- ggplot(p2_dat, aes(rate, swim_site)) +
  geom_segment(aes(x = 0, xend = rate, yend = swim_site), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = region, size = n)) +
  scale_colour_viridis_d(option = "mako", end = 0.9, name = NULL) +
  scale_size_area(max_size = 6, labels = comma, name = "Samples taken") +
  scale_x_continuous(labels = percent, expand = expansion(c(0, 0.07))) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "The sites that fail most often",
    subtitle = "Share of samples above the guideline, sites with at least 300 samples",
    x = "Share of samples above the guideline", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.4, height = 7.4, dpi = 300, bg = "white")

# ---- Plot 3: rain and bacteria --------------------------------------------------
p3_dat <- wq |>
  filter(!is.na(exceed)) |>
  summarise(rate = mean(exceed), n = n(), .by = date) |>
  inner_join(wx, by = "date") |>
  filter(n >= 5) |>
  mutate(band = cut(precipitation_mm, c(-1, 0.5, 2, 5, 10, 25, 1000),
                    labels = c("0 mm", "0-2 mm", "2-5 mm", "5-10 mm",
                               "10-25 mm", "25 mm+")))

p3 <- ggplot(p3_dat, aes(band, rate, fill = band)) +
  geom_violin(colour = NA, alpha = 0.55, scale = "width") +
  geom_boxplot(width = 0.16, outlier.shape = NA, fill = "white", linewidth = 0.4) +
  scale_fill_viridis_d(option = "mako", direction = -1, end = 0.9, guide = "none") +
  scale_y_continuous(labels = percent) +
  labs(
    title    = "Rain washes bacteria into the harbour",
    subtitle = "Share of that day's samples above the guideline, by daily rainfall",
    x = "Rainfall that day", y = "Share of samples above the guideline",
    caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot3.png", p3, width = 9.2, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 4: the swimming season ------------------------------------------------
p4_dat <- wq |>
  filter(!is.na(exceed)) |>
  mutate(month = month(date, label = TRUE), decade = 10 * (year(date) %/% 10)) |>
  summarise(rate = mean(exceed), n = n(), .by = c(month, decade)) |>
  filter(n >= 50)

p4 <- ggplot(p4_dat, aes(month, factor(decade), fill = rate)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  scale_fill_viridis_c(option = "rocket", direction = -1, labels = percent,
                       guide = cbar("Share of samples above the guideline")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(limits = rev, expand = c(0, 0),
                   labels = function(x) paste0(x, "s")) +
  labs(
    title    = "Season and decade",
    subtitle = "Share of samples above the guideline",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9, height = 4.6, dpi = 300, bg = "white")

# ---- Plot 5: how warm was the water ---------------------------------------------
p5_dat <- wq |>
  filter(!is.na(water_temperature_c), water_temperature_c > 5,
         water_temperature_c < 35, !is.na(enterococci_cfu_100ml),
         enterococci_cfu_100ml > 0)

p5 <- ggplot(p5_dat, aes(water_temperature_c, enterococci_cfu_100ml)) +
  geom_hex(bins = 34) +
  geom_hline(yintercept = 200, colour = warn, linetype = "22", linewidth = 0.7) +
  scale_fill_viridis_c(option = "mako", direction = -1, trans = "log10",
                       labels = comma, guide = cbar("Samples per cell")) +
  scale_y_log10(labels = comma) +
  labs(
    title    = "Water temperature against bacteria",
    subtitle = "The dashed line is the 200 cfu guideline; counts on a log scale",
    x = "Water temperature (°C)", y = "Enterococci per 100 mL", caption = src
  )

ggsave("plot5.png", p5, width = 9.2, height = 5.8, dpi = 300, bg = "white")
