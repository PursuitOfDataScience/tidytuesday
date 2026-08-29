# TidyTuesday 2024-01-30 -- Groundhog Day Predictions
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-01-30
# 75 North American prognosticators and 1,462 recorded Groundhog Day predictions.

library(tidyverse)
library(scales)
library(maps)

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

src  <- "Source: TidyTuesday 2024-01-30 - groundhog-day.com"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-01-30/"

hogs  <- read_csv(paste0(base, "groundhogs.csv"),   show_col_types = FALSE)
preds <- read_csv(paste0(base, "predictions.csv"),  show_col_types = FALSE)

brown <- "#6F4E37"; frost <- "#4C8BB8"; spring <- "#7FA650"; sun <- "#E8A33D"

# ---- Plot 1: a growing chorus of forecasters ---------------------------------
p1 <- preds |>
  filter(!is.na(shadow)) |>
  mutate(call = if_else(shadow, "Saw its shadow: six more weeks of winter",
                                "No shadow: an early spring")) |>
  count(year, call) |>
  ggplot(aes(year, n, fill = call)) +
  geom_col(width = 1) +
  scale_fill_manual(values = c(`Saw its shadow: six more weeks of winter` = frost,
                               `No shadow: an early spring` = spring), name = NULL) +
  scale_x_continuous(breaks = seq(1890, 2020, 20)) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "A century and a half of shadow-watching",
    subtitle = "Recorded predictions per year, split by what the prognosticator saw",
    x = NULL, y = "Predictions recorded", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.2, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 2: the verdict, decade by decade -----------------------------------
p2 <- preds |>
  filter(!is.na(shadow), year >= 1890) |>
  mutate(decade = 10 * (year %/% 10)) |>
  summarise(shadow = mean(shadow), n = n(), .by = decade) |>
  ggplot(aes(decade, shadow)) +
  geom_hline(yintercept = 0.5, colour = "grey60", linetype = "22") +
  geom_line(colour = brown, linewidth = 0.9) +
  geom_point(aes(size = n), colour = brown) +
  scale_size_area(max_size = 8, name = "Predictions in the decade") +
  scale_x_continuous(breaks = seq(1890, 2020, 20)) +
  scale_y_continuous(labels = percent, limits = c(0, 1)) +
  labs(
    title    = "How often the groundhog forecasts more winter",
    subtitle = "Share of predictions in which a shadow was seen; the dashed line is a coin flip",
    x = NULL, y = "Share seeing a shadow", caption = src
  )

ggsave("plot2.png", p2, width = 9, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 3: where the prognosticators live ----------------------------------
na_map <- map_data("world", region = c("USA", "Canada")) |>
  filter(long > -130, long < -52, lat > 24, lat < 56)

p3 <- ggplot() +
  geom_polygon(data = na_map, aes(long, lat, group = group),
               fill = "grey93", colour = "white", linewidth = 0.3) +
  geom_point(data = hogs, aes(longitude, latitude, size = predictions_count,
                              colour = is_groundhog), alpha = 0.85) +
  coord_map("albers", lat0 = 30, lat1 = 50, xlim = c(-128, -54), ylim = c(25, 55)) +
  scale_size_area(max_size = 9, name = "Predictions on record") +
  scale_colour_manual(values = c(`TRUE` = brown, `FALSE` = sun),
                      labels = c(`TRUE` = "An actual groundhog",
                                 `FALSE` = "Something else entirely"), name = NULL) +
  labs(
    title    = "Seventy-five weather-forecasting animals",
    subtitle = "Every prognosticator in the database, sized by how many predictions it has on record",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank(), legend.box = "vertical",
        legend.box.just = "left", legend.spacing.y = unit(2, "pt"))

ggsave("plot3.png", p3, width = 9.4, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 4: not all of them are groundhogs ----------------------------------
p4_dat <- hogs |>
  count(type) |>
  mutate(type = fct_reorder(type, n))

p4 <- ggplot(p4_dat, aes(n, type)) +
  geom_col(aes(fill = str_detect(type, regex("groundhog", ignore_case = TRUE))),
           width = 0.7) +
  scale_fill_manual(values = c(`TRUE` = brown, `FALSE` = sun), guide = "none") +
  scale_x_continuous(breaks = pretty_breaks(6), expand = expansion(c(0, 0.06))) +
  labs(
    title    = "What is doing the forecasting",
    subtitle = "Kinds of prognosticator; brown bars are groundhogs of some description",
    x = "Prognosticators", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 8.8, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 5: the record of the most prolific forecasters ---------------------
top10 <- hogs |> slice_max(predictions_count, n = 10, with_ties = FALSE)

p5_dat <- preds |>
  inner_join(select(top10, id, name, predictions_count), by = "id") |>
  filter(!is.na(shadow)) |>
  mutate(name = fct_reorder(name, predictions_count),
         call = if_else(shadow, "Shadow", "No shadow"))

p5 <- ggplot(p5_dat, aes(year, name, fill = call)) +
  geom_tile(height = 0.72, width = 1) +
  scale_fill_manual(values = c(Shadow = frost, `No shadow` = spring), name = NULL) +
  scale_x_continuous(breaks = seq(1890, 2020, 20)) +
  labs(
    title    = "The ten longest-running records, year by year",
    subtitle = "Each tile is one Groundhog Day; gaps are years with no recorded prediction",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot5.png", p5, width = 9.8, height = 5.6, dpi = 300, bg = "white")
