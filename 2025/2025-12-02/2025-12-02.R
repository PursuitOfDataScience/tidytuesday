# TidyTuesday 2025-12-02 -- Sechselaeuten: Burning the Boeoegg
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-12-02
# How long the Zurich snowman took to explode, and the summer that followed.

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

src <- "Source: TidyTuesday 2025-12-02 - MeteoSwiss and the Sechselaeuten records"
fire <- "#E4572E"; snow <- "#A8C6E8"; sun <- "#E9A03C"; alp <- "#2A6F97"

s <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-12-02/sechselaeuten.csv",
  show_col_types = FALSE
)

# ---- Plot 1: a century of burning snowmen -----------------------------------------
p1_lab <- bind_rows(slice_max(filter(s, !is.na(duration)), duration, n = 4,
                              with_ties = FALSE),
                    slice_min(filter(s, !is.na(duration)), duration, n = 4,
                              with_ties = FALSE))

p1 <- s |>
  filter(!is.na(duration)) |>
  ggplot(aes(year, duration)) +
  geom_segment(aes(xend = year, yend = 0), colour = "grey87", linewidth = 0.5) +
  geom_point(aes(colour = duration), size = 3) +
  geom_text_repel(data = p1_lab, aes(label = year), size = 3, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.5, force = 5,
                  seed = 3, max.overlaps = Inf, segment.colour = "grey65") +
  scale_colour_gradientn(colours = c(snow, sun, fire), guide = "none") +
  scale_x_continuous(breaks = seq(1930, 2020, 15)) +
  scale_y_continuous(labels = label_number(suffix = " min"),
                     expand = expansion(c(0, 0.08))) +
  labs(
    title    = "How long the Boeoegg took to explode",
    subtitle = "Minutes from lighting the pyre to the head bursting",
    x = NULL, y = "Minutes", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.4, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 2: does the snowman predict the summer? ------------------------------------
p2_dat <- s |> filter(!is.na(duration))
p2_lab <- p2_dat |>
  filter(rank(-duration, ties.method = "first") <= 4 |
         rank( duration, ties.method = "first") <= 4 |
         rank(-tre200m0, ties.method = "first") <= 3 |
         rank( tre200m0, ties.method = "first") <= 3)

p2 <- ggplot(p2_dat, aes(duration, tre200m0)) +
  geom_smooth(method = "lm", formula = y ~ x, colour = alp, fill = "grey88",
              linewidth = 0.9) +
  geom_point(aes(colour = year, size = sre000m0), alpha = 0.9) +
  geom_text_repel(data = p2_lab, aes(label = year), size = 3.1, colour = "grey20",
                  bg.color = "white", bg.r = 0.14, box.padding = 0.6, force = 12,
                  seed = 4, max.overlaps = Inf, min.segment.length = 0.1,
                  segment.colour = "grey70") +
  scale_colour_viridis_c(option = "inferno", direction = -1, end = 0.9,
                         guide = cbar("Year")) +
  scale_size_area(max_size = 6, labels = label_number(suffix = " h"),
                  name = "Summer sunshine") +
  scale_x_continuous(labels = label_number(suffix = " min")) +
  scale_y_continuous(labels = label_number(suffix = "°C")) +
  labs(
    title    = "The Boeoegg is a poor forecaster",
    subtitle = "Mean summer temperature in Zurich against the burning time;\nonly the extreme years are named",
    x = "Minutes to explode", y = "Mean summer temperature", caption = src
  )

ggsave("plot2.png", p2, width = 9.4, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 3: a warming Swiss summer ---------------------------------------------------
p3_dat <- s |>
  select(year, Mean = tre200m0, Minimum = tre200mn, Maximum = tre200mx) |>
  pivot_longer(-year, names_to = "stat", values_to = "temp") |>
  mutate(stat = factor(stat, c("Maximum", "Mean", "Minimum")))

p3 <- ggplot(p3_dat, aes(year, temp, colour = stat)) +
  geom_point(size = 1.6, alpha = 0.7) +
  geom_smooth(method = "loess", formula = y ~ x, span = 0.6, se = TRUE,
              linewidth = 1, fill = "grey88") +
  scale_colour_manual(values = c(Maximum = fire, Mean = sun, Minimum = alp),
                      name = NULL) +
  scale_x_continuous(breaks = seq(1930, 2020, 15)) +
  scale_y_continuous(labels = label_number(suffix = "°C")) +
  labs(
    title    = "Zurich summers are getting hotter",
    subtitle = "Summer temperature statistics for each year of the festival",
    x = NULL, y = "Temperature", caption = src
  )

ggsave("plot3.png", p3, width = 9.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 4: sun and rain ----------------------------------------------------------------
p4 <- ggplot(s, aes(sre000m0, rre150m0)) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey35", fill = "grey88",
              linewidth = 0.8) +
  geom_point(aes(colour = tre200m0, size = duration), alpha = 0.9) +
  scale_colour_gradientn(colours = c(alp, sun, fire),
                         labels = label_number(suffix = "°C"),
                         guide = cbar("Mean summer temperature")) +
  scale_size_area(max_size = 7, labels = label_number(suffix = " min"),
                  name = "Minutes to explode") +
  scale_x_continuous(labels = label_number(suffix = " h")) +
  scale_y_continuous(labels = label_number(suffix = " mm")) +
  labs(
    title    = "Sunshine against rainfall in the Zurich summer",
    subtitle = "One point per year of the festival",
    x = "Summer sunshine", y = "Summer rainfall", caption = src
  )

ggsave("plot4.png", p4, width = 9.4, height = 6, dpi = 300, bg = "white")

# ---- Plot 5: the record years --------------------------------------------------------
p5_dat <- s |>
  filter(!is.na(duration)) |>
  mutate(decade = 10 * (year %/% 10))

p5 <- ggplot(p5_dat, aes(factor(decade), duration)) +
  geom_violin(aes(fill = decade), colour = NA, alpha = 0.5, scale = "width") +
  geom_jitter(aes(colour = record), width = 0.14, size = 2.4) +
  scale_fill_gradientn(colours = c(snow, sun, fire), guide = "none") +
  scale_colour_manual(values = c(`TRUE` = fire, `FALSE` = "grey35"), name = NULL,
                      labels = c(`TRUE` = "Record year", `FALSE` = "Other years")) +
  scale_x_discrete(labels = function(x) paste0(x, "s")) +
  scale_y_continuous(labels = label_number(suffix = " min")) +
  labs(
    title    = "Burning times by decade",
    subtitle = "Each point is one Sechselaeuten",
    x = NULL, y = "Minutes to explode", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 9.2, height = 5.4, dpi = 300, bg = "white")
