# TidyTuesday 2024-06-25 -- LGBTQ Movies
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-06-25
# Every title TMDB tags with an LGBTQ keyword.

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

src  <- "Source: TidyTuesday 2024-06-25 - The Movie Database (via Cara Thompson)"
rain <- c("#E40303", "#FF8C00", "#FFED00", "#008026", "#24408E", "#732982")

lgbtq <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-06-25/lgbtq_movies.csv",
  show_col_types = FALSE
) |>
  filter(!is.na(id), !is.na(release_date)) |>
  mutate(year = year(release_date),
         decade = 10 * (year %/% 10),
         kind = if_else(adult, "Tagged adult", "Not tagged adult"))

tmdb_genres <- tibble(
  gid  = c(28, 12, 16, 35, 80, 99, 18, 10751, 14, 36, 27, 10402, 9648, 10749,
           878, 10770, 53, 10752, 37),
  name = c("Action", "Adventure", "Animation", "Comedy", "Crime", "Documentary",
           "Drama", "Family", "Fantasy", "History", "Horror", "Music", "Mystery",
           "Romance", "Science fiction", "TV movie", "Thriller", "War", "Western")
)

# ---- Plot 1: a catalogue that grew --------------------------------------------
p1 <- lgbtq |>
  filter(year >= 1930, year <= 2023) |>
  count(year, kind) |>
  ggplot(aes(year, n, fill = kind)) +
  geom_area(colour = "white", linewidth = 0.2) +
  scale_fill_manual(values = c(`Not tagged adult` = "#24408E",
                               `Tagged adult` = "#E40303"), name = NULL) +
  scale_x_continuous(breaks = seq(1930, 2020, 10), expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(c(0, 0.05))) +
  labs(
    title    = "LGBTQ titles released each year",
    subtitle = "Films and videos carrying an LGBTQ keyword on TMDB",
    x = NULL, y = "Titles released", caption = src
  )

ggsave("plot1.png", p1, width = 9.2, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 2: the languages of queer cinema -----------------------------------
p2_dat <- lgbtq |>
  count(original_language) |>
  slice_max(n, n = 18, with_ties = FALSE) |>
  mutate(original_language = fct_reorder(original_language, n))

p2 <- ggplot(p2_dat, aes(n, original_language)) +
  geom_segment(aes(x = 1, xend = n, yend = original_language), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.4) +
  scale_colour_gradientn(colours = rev(rain), guide = "none", trans = "log10") +
  scale_x_log10(labels = comma, expand = expansion(c(0.02, 0.07))) +
  labs(
    title    = "Which languages the films are made in",
    subtitle = "Titles by original language, log scale",
    x = "Titles (log scale)", y = "ISO language code", caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8.4, height = 6, dpi = 300, bg = "white")

# ---- Plot 3: what genres they are filed under --------------------------------
p3_dat <- lgbtq |>
  filter(!is.na(genre_ids), genre_ids != "[]") |>
  transmute(id, gid = str_extract_all(genre_ids, "\\d+")) |>
  unnest(gid) |>
  mutate(gid = as.integer(gid)) |>
  inner_join(tmdb_genres, by = "gid") |>
  count(name) |>
  mutate(name = fct_reorder(name, n))

p3 <- ggplot(p3_dat, aes(n, name, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#FFED00", "#FF8C00", "#E40303", "#732982"),
                       guide = "none") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Drama, romance, documentary",
    subtitle = "TMDB genre tags across the LGBTQ catalogue; titles can carry several",
    x = "Titles tagged", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.6, height = 6, dpi = 300, bg = "white")

# ---- Plot 4: the few that everyone rates -------------------------------------
p4_dat <- lgbtq |> filter(vote_count >= 10, vote_average > 0)
p4_lab <- bind_rows(slice_max(p4_dat, vote_count, n = 10, with_ties = FALSE),
                    filter(p4_dat, vote_count > 800) |>
                      slice_max(vote_average, n = 5, with_ties = FALSE))

p4 <- ggplot(p4_dat, aes(vote_count, vote_average)) +
  geom_point(aes(colour = year), size = 1.9, alpha = 0.55) +
  geom_text_repel(data = p4_lab, aes(label = str_trunc(title, 28)), size = 2.9,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 6, max.overlaps = Inf, seed = 6,
                  segment.colour = "grey65") +
  scale_x_log10(labels = comma) +
  scale_colour_viridis_c(option = "plasma", direction = -1, end = 0.9,
                         guide = cbar("Year of release")) +
  labs(
    title    = "Audience size against audience score",
    subtitle = "TMDB rating and vote count for titles with at least ten votes",
    x = "TMDB votes (log scale)", y = "Average TMDB rating", caption = src
  )

ggsave("plot4.png", p4, width = 9.4, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 5: ratings by decade -----------------------------------------------
p5_dat <- lgbtq |>
  filter(vote_count >= 10, vote_average > 0, decade >= 1960, decade <= 2020) |>
  mutate(decade = factor(decade, levels = rev(seq(1960, 2020, 10))))

p5 <- ggplot(p5_dat, aes(vote_average, decade, fill = after_stat(x))) +
  geom_density_ridges_gradient(scale = 1.8, colour = "white", linewidth = 0.4,
                               rel_min_height = 0.01) +
  scale_fill_gradientn(colours = c("#24408E", "#008026", "#FFED00", "#FF8C00",
                                   "#E40303"), guide = cbar("Average rating")) +
  scale_x_continuous(limits = c(0, 10), breaks = seq(0, 10, 2)) +
  scale_y_discrete(labels = function(x) paste0(x, "s")) +
  labs(
    title    = "Ratings hold steady across the decades",
    subtitle = "Distribution of TMDB scores for titles with at least ten votes",
    x = "Average TMDB rating", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9, height = 6, dpi = 300, bg = "white")
