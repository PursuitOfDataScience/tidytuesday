# TidyTuesday 2024-07-30 -- Summer Movies
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-07-30
# 905 IMDb titles with "summer" in the name.

library(tidyverse)
library(scales)
library(ggrepel)
library(ggridges)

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

src  <- "Source: TidyTuesday 2024-07-30 - IMDb summer movies"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-07-30/"
sun <- "#F4A261"; sea <- "#2A9D8F"; dusk <- "#E76F51"; night <- "#264653"

movies <- read_csv(paste0(base, "summer_movies.csv"),       show_col_types = FALSE)
mgenre <- read_csv(paste0(base, "summer_movie_genres.csv"), show_col_types = FALSE) |>
  filter(!is.na(genres))

tpal <- c(movie = dusk, tvMovie = sea, video = sun)
tlab <- c(movie = "Cinema release", tvMovie = "TV movie", video = "Direct to video")

# ---- Plot 1: a century of summer ---------------------------------------------
p1 <- movies |>
  filter(!is.na(year)) |>
  count(year, title_type) |>
  ggplot(aes(year, n, fill = title_type)) +
  geom_col(width = 1) +
  scale_fill_manual(values = tpal, labels = tlab, name = NULL) +
  scale_x_continuous(breaks = seq(1920, 2020, 20)) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Titles with summer in the name, by year",
    subtitle = "Every IMDb film, TV movie and video the search turns up",
    x = NULL, y = "Titles released", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.2, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 2: the genres of summer --------------------------------------------
p2_dat <- mgenre |>
  count(genres) |>
  slice_max(n, n = 18, with_ties = FALSE) |>
  mutate(genres = fct_reorder(genres, n))

p2 <- ggplot(p2_dat, aes(n, genres)) +
  geom_segment(aes(x = 0, xend = n, yend = genres), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.4) +
  scale_colour_gradientn(colours = c(sea, sun, dusk), guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  labs(
    title    = "What a summer movie is about",
    subtitle = "IMDb genre tags; each title carries up to three",
    x = "Titles tagged", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8.4, height = 6, dpi = 300, bg = "white")

# ---- Plot 3: seen, and liked ---------------------------------------------------
p3_lab <- bind_rows(slice_max(movies, num_votes, n = 8, with_ties = FALSE),
                    filter(movies, num_votes > 2000) |>
                      slice_max(average_rating, n = 5, with_ties = FALSE),
                    filter(movies, num_votes > 2000) |>
                      slice_min(average_rating, n = 4, with_ties = FALSE)) |>
  distinct(tconst, .keep_all = TRUE)

p3 <- ggplot(movies, aes(num_votes, average_rating)) +
  geom_point(aes(colour = title_type), size = 1.9, alpha = 0.55) +
  geom_text_repel(data = p3_lab, aes(label = str_trunc(primary_title, 28)), size = 2.9,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 6, seed = 5, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_x_log10(labels = comma) +
  scale_colour_manual(values = tpal, labels = tlab, name = NULL) +
  labs(
    title    = "Votes against rating",
    subtitle = "Every summer title on IMDb, votes on a log scale",
    x = "IMDb votes", y = "Average IMDb rating", caption = src
  )

ggsave("plot3.png", p3, width = 9.4, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 4: how long a summer lasts ------------------------------------------
p4_dat <- movies |>
  filter(!is.na(runtime_minutes), runtime_minutes >= 20, runtime_minutes <= 200) |>
  mutate(title_type = factor(title_type, rev(names(tpal))))

p4 <- ggplot(p4_dat, aes(runtime_minutes, title_type, fill = title_type)) +
  geom_density_ridges(scale = 1.4, colour = "white", linewidth = 0.5, alpha = 0.9,
                      quantile_lines = TRUE, quantiles = 2) +
  scale_fill_manual(values = tpal, guide = "none") +
  scale_y_discrete(labels = tlab, expand = expansion(c(0.05, 0.5))) +
  scale_x_continuous(breaks = seq(20, 200, 30)) +
  labs(
    title    = "Runtime by kind of release",
    subtitle = "Vertical lines mark the medians",
    x = "Runtime (minutes)", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 8.8, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 5: has summer got better? -------------------------------------------
p5_dat <- movies |>
  filter(!is.na(year), year >= 1940) |>
  mutate(decade = 10 * (year %/% 10))

p5 <- ggplot(p5_dat, aes(factor(decade), average_rating)) +
  geom_violin(aes(fill = decade), colour = NA, alpha = 0.55, scale = "width") +
  geom_boxplot(width = 0.16, outlier.shape = NA, fill = "white", linewidth = 0.4) +
  scale_fill_gradientn(colours = c(night, sea, sun, dusk), guide = "none") +
  scale_x_discrete(labels = function(x) paste0(x, "s")) +
  labs(
    title    = "IMDb ratings by decade of release",
    subtitle = "Every summer title with a rating",
    x = NULL, y = "Average IMDb rating", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 9, height = 5.4, dpi = 300, bg = "white")
