# TidyTuesday 2024-10-29 -- Monster Movies
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-10-29
# 630 IMDb titles with "monster" in the name.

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

theme_set(theme_tt(dark = TRUE))
src   <- "Source: TidyTuesday 2024-10-29 - IMDb monster movies"
base  <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-10-29/"
night <- "#14161C"
tpal  <- c(movie = "#7BE495", video = "#E4572E", tvMovie = "#8367C7")
tlab  <- c(movie = "Cinema release", video = "Direct to video", tvMovie = "TV movie")

movies <- read_csv(paste0(base, "monster_movies.csv"),       show_col_types = FALSE)
mgenre <- read_csv(paste0(base, "monster_movie_genres.csv"), show_col_types = FALSE) |>
  filter(!is.na(genres))

# ---- Plot 1: a century of monsters -------------------------------------------
p1 <- movies |>
  count(year, title_type) |>
  ggplot(aes(year, n, fill = title_type)) +
  geom_col(width = 1) +
  scale_fill_manual(values = tpal, labels = tlab, name = NULL) +
  scale_x_continuous(breaks = seq(1920, 2020, 20)) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Monster titles released each year",
    subtitle = "Every IMDb title with monster in the name",
    x = NULL, y = "Titles released", caption = src
  ) +
  theme_tt(grid = "y", dark = TRUE)

ggsave("plot1.png", p1, width = 9.2, height = 5.2, dpi = 300, bg = night)

# ---- Plot 2: what genre is a monster movie -----------------------------------
p2_dat <- mgenre |>
  count(genres) |>
  slice_max(n, n = 18, with_ties = FALSE) |>
  mutate(genres = fct_reorder(genres, n))

p2 <- ggplot(p2_dat, aes(n, genres)) +
  geom_segment(aes(x = 0, xend = n, yend = genres), colour = "grey32",
               linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.6) +
  scale_colour_gradientn(colours = c("#8367C7", "#E4572E", "#7BE495"),
                         guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  labs(
    title    = "The genres monsters live in",
    subtitle = "IMDb genre tags; each title carries up to three",
    x = "Titles tagged", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot2.png", p2, width = 8.4, height = 6, dpi = 300, bg = night)

# ---- Plot 3: the famous and the forgotten ------------------------------------
p3_lab <- bind_rows(slice_max(movies, num_votes, n = 10, with_ties = FALSE),
                    filter(movies, num_votes > 1500) |>
                      slice_max(average_rating, n = 4, with_ties = FALSE),
                    filter(movies, num_votes > 1500) |>
                      slice_min(average_rating, n = 4, with_ties = FALSE)) |>
  distinct(tconst, .keep_all = TRUE)

p3 <- ggplot(movies, aes(num_votes, average_rating)) +
  geom_point(aes(colour = title_type), size = 2, alpha = 0.6) +
  geom_text_repel(data = p3_lab, aes(label = str_trunc(primary_title, 28)),
                  size = 2.9, colour = "grey88", bg.color = night, bg.r = 0.14,
                  box.padding = 0.55, force = 6, seed = 5, max.overlaps = Inf,
                  segment.colour = "grey55") +
  scale_x_log10(labels = comma) +
  scale_colour_manual(values = tpal, labels = tlab, name = NULL) +
  labs(
    title    = "Votes against rating",
    subtitle = "Every monster title on IMDb, votes on a log scale",
    x = "IMDb votes", y = "Average IMDb rating", caption = src
  ) +
  theme_tt(dark = TRUE)

ggsave("plot3.png", p3, width = 9.4, height = 6.2, dpi = 300, bg = night)

# ---- Plot 4: ratings by decade and format ------------------------------------
p4_dat <- movies |>
  filter(year >= 1950) |>
  mutate(decade = 10 * (year %/% 10))

p4 <- ggplot(p4_dat, aes(factor(decade), average_rating, fill = title_type)) +
  geom_boxplot(width = 0.68, outlier.shape = NA, alpha = 0.6, linewidth = 0.35,
               colour = "grey75", position = position_dodge(width = 0.76)) +
  scale_fill_manual(values = tpal, labels = tlab, name = NULL) +
  scale_x_discrete(labels = function(x) paste0(x, "s")) +
  labs(
    title    = "Monster movie ratings by decade",
    subtitle = "IMDb rating distribution by decade and kind of release",
    x = NULL, y = "Average IMDb rating", caption = src
  ) +
  theme_tt(grid = "y", dark = TRUE)

ggsave("plot4.png", p4, width = 9.4, height = 5.6, dpi = 300, bg = night)

# ---- Plot 5: how genre mixes changed -----------------------------------------
p5_dat <- movies |>
  filter(year >= 1950) |>
  mutate(decade = 10 * (year %/% 10)) |>
  select(tconst, decade) |>
  inner_join(mgenre, by = "tconst") |>
  mutate(genres = fct_lump_n(genres, 8, other_level = "Other genres", ties.method = "first")) |>
  count(decade, genres) |>
  mutate(share = n / sum(n), .by = decade)

p5 <- ggplot(p5_dat, aes(decade, share, fill = genres)) +
  geom_area(colour = night, linewidth = 0.25) +
  scale_fill_viridis_d(option = "turbo", end = 0.92, name = NULL) +
  scale_x_continuous(breaks = seq(1950, 2020, 10), expand = c(0, 0),
                     labels = function(x) paste0(x, "s")) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Horror loses its monopoly on the monster",
    subtitle = "Share of genre tags in each decade of monster titles",
    x = NULL, y = "Share of genre tags", caption = src
  ) +
  theme_tt(grid = "none", dark = TRUE)

ggsave("plot5.png", p5, width = 9.4, height = 5.6, dpi = 300, bg = night)
