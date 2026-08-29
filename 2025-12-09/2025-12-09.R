# TidyTuesday 2025-12-09 -- Cars on Sale in Qatar
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-12-09
# 105 new cars on the Qatari market with price, power and dimensions.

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

src <- "Source: TidyTuesday 2025-12-09 - Qatar new car market ({qatarcars})"
sand <- "#C8963E"; night <- "#22333B"; jade <- "#2A9D8F"; ruby <- "#A4243B"
epal <- c(Petrol = "#22333B", Hybrid = "#2A9D8F", Electric = "#3E7CB1")

cars <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-12-09/qatarcars.csv",
  show_col_types = FALSE
)

# ---- Plot 1: power against price ------------------------------------------------------
p1_lab <- bind_rows(slice_max(cars, price, n = 6, with_ties = FALSE),
                    slice_max(cars, horsepower, n = 4, with_ties = FALSE),
                    slice_min(cars, price, n = 3, with_ties = FALSE)) |>
  distinct(model, .keep_all = TRUE)

p1 <- ggplot(cars, aes(horsepower, price)) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey35", fill = "grey88",
              linewidth = 0.8) +
  geom_point(aes(colour = enginetype, size = mass), alpha = 0.85) +
  geom_text_repel(data = p1_lab, aes(label = paste(make, model)), size = 2.9,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 6, seed = 3, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_colour_manual(values = epal, name = NULL) +
  scale_size_area(max_size = 7, labels = label_number(suffix = " kg"),
                  name = "Kerb mass") +
  scale_x_log10(labels = comma) +
  scale_y_log10(labels = label_number(prefix = "QR ", scale_cut = cut_short_scale())) +
  labs(
    title    = "What horsepower costs in Qatar",
    subtitle = "List price against engine power, both axes log",
    x = "Horsepower", y = "Price", caption = src
  )

ggsave("plot1.png", p1, width = 9.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 2: who sells what ---------------------------------------------------------
p2_dat <- cars |>
  count(origin, type) |>
  mutate(total = sum(n), .by = origin) |>
  mutate(origin = fct_reorder(origin, total))

p2 <- ggplot(p2_dat, aes(n, origin, fill = type)) +
  geom_col(width = 0.72) +
  scale_fill_viridis_d(option = "turbo", end = 0.9, name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Where the cars come from",
    subtitle = "Models on sale by country of origin and body type",
    x = "Models", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8.8, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 3: the size of a car ---------------------------------------------------------
p3_dat <- cars |> filter(width < 3)

p3 <- ggplot(p3_dat, aes(length, height)) +
  geom_point(aes(colour = type, size = seating), alpha = 0.85) +
  geom_text_repel(data = slice_max(p3_dat, length, n = 8, with_ties = FALSE),
                  aes(label = paste(make, model)), size = 2.9, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.55, force = 6,
                  seed = 4, max.overlaps = Inf, segment.colour = "grey65") +
  scale_colour_viridis_d(option = "turbo", end = 0.9, name = NULL) +
  scale_size_area(max_size = 7, breaks = c(2, 5, 7), name = "Seats") +
  scale_x_continuous(labels = label_number(suffix = " m")) +
  scale_y_continuous(labels = label_number(suffix = " m")) +
  labs(
    title    = "Length against height",
    subtitle = "One point per model; the widest outlier is excluded",
    x = "Length", y = "Height", caption = src
  )

ggsave("plot3.png", p3, width = 9.4, height = 6, dpi = 300, bg = "white")

# ---- Plot 4: how thirsty ------------------------------------------------------------------
p4_dat <- cars |> filter(!is.na(economy))

p4 <- ggplot(p4_dat, aes(mass, economy)) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey35", fill = "grey88",
              linewidth = 0.8) +
  geom_point(aes(colour = enginetype, size = horsepower), alpha = 0.85) +
  geom_text_repel(data = slice_max(p4_dat, economy, n = 6, with_ties = FALSE),
                  aes(label = paste(make, model)), size = 2.9, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.55, force = 6,
                  seed = 5, max.overlaps = Inf, segment.colour = "grey65") +
  scale_colour_manual(values = epal, name = NULL) +
  scale_size_area(max_size = 7, name = "Horsepower") +
  scale_x_continuous(labels = label_number(suffix = " kg")) +
  scale_y_continuous(labels = label_number(suffix = " L")) +
  labs(
    title    = "Heavier cars drink more",
    subtitle = "Fuel economy in litres per 100 km against kerb mass",
    x = "Kerb mass", y = "Litres per 100 km", caption = src
  )

ggsave("plot4.png", p4, width = 9.4, height = 6, dpi = 300, bg = "white")

# ---- Plot 5: the price ladder --------------------------------------------------------
p5_dat <- cars |>
  summarise(median = median(price), n = n(), lo = min(price), hi = max(price),
            .by = make) |>
  filter(n >= 2) |>
  mutate(make = fct_reorder(make, median))

p5 <- ggplot(p5_dat, aes(y = make)) +
  geom_segment(aes(x = lo, xend = hi, yend = make), colour = "grey85",
               linewidth = 1.1) +
  geom_point(aes(x = median, size = n), colour = sand) +
  scale_size_area(max_size = 6, name = "Models on sale") +
  scale_x_log10(labels = label_number(prefix = "QR ",
                                      scale_cut = cut_short_scale())) +
  labs(
    title    = "The price range of each marque",
    subtitle = "Cheapest to dearest model, with the median marked; log scale",
    x = "Price", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9, height = 7.8, dpi = 300, bg = "white")
