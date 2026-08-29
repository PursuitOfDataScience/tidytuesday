# TidyTuesday 2023-12-19 -- Holiday Episodes
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2023/2023-12-19
# 2,288 IMDb television episodes with a holiday title, paired with their parent series.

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

src  <- "Source: TidyTuesday 2023-12-19 - IMDb holiday episodes"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2023/2023-12-19/"

eps    <- read_csv(paste0(base, "holiday_episodes.csv"),       show_col_types = FALSE)
egenre <- read_csv(paste0(base, "holiday_episode_genres.csv"), show_col_types = FALSE) |>
  filter(!is.na(genres))

green <- "#0B6E4F"; red <- "#C1121F"; gold <- "#E0A458"

# ---- Plot 1: does the holiday episode beat the show? -------------------------
p1_dat <- eps |>
  mutate(delta = average_rating - parent_average_rating)

p1 <- ggplot(p1_dat, aes(parent_average_rating, average_rating)) +
  geom_abline(slope = 1, intercept = 0, colour = "grey45", linetype = "22") +
  geom_point(aes(colour = delta), alpha = 0.6, size = 1.8) +
  geom_density_2d(colour = "grey35", linewidth = 0.3, bins = 7) +
  scale_colour_gradient2(low = red, mid = "grey85", high = green, midpoint = 0,
                         guide = cbar("Holiday episode rating minus series rating")) +
  coord_equal(xlim = c(2, 10), ylim = c(1, 10)) +
  labs(
    title    = "Holiday episodes mostly rate like the show around them",
    subtitle = "Each point is one episode; the dashed line is parity with its parent series",
    x = "Parent series average rating", y = "Holiday episode rating", caption = src
  )

ggsave("plot1.png", p1, width = 9.2, height = 7.4, dpi = 300, bg = "white")

# ---- Plot 2: the series that keep coming back --------------------------------
p2_dat <- eps |>
  count(parent_primary_title) |>
  slice_max(n, n = 20, with_ties = FALSE) |>
  mutate(parent_primary_title = fct_reorder(str_trunc(parent_primary_title, 38), n))

p2 <- ggplot(p2_dat, aes(n, parent_primary_title)) +
  geom_col(aes(fill = n), width = 0.7) +
  scale_fill_gradientn(colours = c(green, gold, red), guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Series with the most holiday episodes",
    subtitle = "Counted across the whole IMDb television catalogue",
    x = "Holiday episodes", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8.8, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 3: a genre of its own ----------------------------------------------
p3_dat <- egenre |>
  count(genres) |>
  slice_max(n, n = 18, with_ties = FALSE) |>
  mutate(genres = fct_reorder(genres, n))

p3 <- ggplot(p3_dat, aes(n, genres)) +
  geom_segment(aes(x = 0, xend = n, yend = genres), colour = "grey85", linewidth = 0.9) +
  geom_point(colour = green, size = 4.4) +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  labs(
    title    = "What a holiday episode is made of",
    subtitle = "IMDb genre tags across 2,288 episodes; each episode carries up to three",
    x = "Episodes tagged", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.2, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: seventy years of festive television -----------------------------
p4_dat <- eps |>
  filter(!is.na(year)) |>
  summarise(episodes = n(), rating = median(average_rating), .by = year)

p4 <- ggplot(p4_dat, aes(year, episodes)) +
  geom_col(aes(fill = rating), width = 0.9) +
  scale_fill_viridis_c(option = "viridis", guide = cbar("Median IMDb rating that year")) +
  scale_x_continuous(breaks = seq(1950, 2020, 10)) +
  scale_y_continuous(expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Festive television arrives in bulk after 1990",
    subtitle = "Holiday episodes first aired each year, shaded by the median rating of that year's crop",
    x = NULL, y = "Episodes first aired", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot4.png", p4, width = 9.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 5: the series that lift, and the ones that sag ---------------------
p5_dat <- eps |>
  summarise(n = n(), ep = mean(average_rating), parent = first(parent_average_rating),
            .by = parent_primary_title) |>
  filter(n >= 4) |>
  mutate(delta = ep - parent) |>
  slice_max(abs(delta), n = 20, with_ties = FALSE) |>
  mutate(parent_primary_title = fct_reorder(str_trunc(parent_primary_title, 34), delta))

p5 <- ggplot(p5_dat, aes(y = parent_primary_title)) +
  geom_segment(aes(x = parent, xend = ep, yend = parent_primary_title,
                   colour = delta > 0),
               linewidth = 1.1,
               arrow = arrow(length = unit(0.16, "cm"), type = "closed")) +
  geom_point(aes(x = parent), colour = "grey55", size = 2.6) +
  scale_colour_manual(values = c(`TRUE` = green, `FALSE` = red), name = NULL,
                      labels = c(`TRUE` = "Holiday episodes rate higher",
                                 `FALSE` = "Holiday episodes rate lower")) +
  labs(
    title    = "Where the holiday special changes the verdict",
    subtitle = "Series with four or more holiday episodes; arrows run from the series rating to the holiday mean",
    x = "IMDb rating", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.4, height = 6.8, dpi = 300, bg = "white")
