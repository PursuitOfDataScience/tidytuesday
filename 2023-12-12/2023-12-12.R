# TidyTuesday 2023-12-12 -- Holiday Movies
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2023/2023-12-12
# 2,265 IMDb titles whose name mentions Christmas, Hanukkah, Kwanzaa or "holiday".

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

src  <- "Source: TidyTuesday 2023-12-12 - IMDb holiday movies"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2023/2023-12-12/"

movies <- read_csv(paste0(base, "holiday_movies.csv"),       show_col_types = FALSE)
mgenre <- read_csv(paste0(base, "holiday_movie_genres.csv"), show_col_types = FALSE) |>
  filter(!is.na(genres))

tpal <- c(movie = "#C1121F", tvMovie = "#0B6E4F", video = "#F0A202")
tlab <- c(movie = "Cinema release", tvMovie = "TV movie", video = "Direct to video")

# ---- Plot 1: the holiday movie boom ------------------------------------------
p1 <- movies |>
  count(year, title_type) |>
  ggplot(aes(year, n, fill = title_type)) +
  geom_area(colour = "white", linewidth = 0.25) +
  scale_fill_manual(values = tpal, labels = tlab, name = NULL) +
  scale_x_continuous(breaks = seq(1930, 2020, 15), expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(c(0, 0.05))) +
  labs(
    title    = "The holiday movie is a 21st-century industry",
    subtitle = "Titles released per year, by kind of release",
    x = NULL, y = "Titles released", caption = src
  )

ggsave("plot1.png", p1, width = 9, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 2: what genre is a Christmas film? ---------------------------------
p2_dat <- mgenre |>
  count(genres) |>
  slice_max(n, n = 16) |>
  mutate(genres = fct_reorder(genres, n))

p2 <- ggplot(p2_dat, aes(n, genres)) +
  geom_col(aes(fill = n), width = 0.72) +
  scale_fill_gradientn(colours = c("#0B6E4F", "#F0A202", "#C1121F"), guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Comedy, drama, romance - the holiday formula",
    subtitle = "Number of titles carrying each IMDb genre tag (titles can carry up to three)",
    x = "Titles", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8.4, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 3: which genres travel together ------------------------------------
top_g <- p2_dat$genres |> as.character()

pairs <- mgenre |>
  filter(genres %in% top_g) |>
  inner_join(mgenre |> filter(genres %in% top_g), by = "tconst",
             relationship = "many-to-many") |>
  count(a = genres.x, b = genres.y) |>
  mutate(a = factor(a, top_g), b = factor(b, rev(top_g)))

p3 <- ggplot(pairs, aes(a, b, fill = n)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  scale_fill_viridis_c(option = "rocket", direction = -1, trans = "log10",
                       breaks = c(1, 10, 100, 1000), labels = comma,
                       guide = cbar("Titles sharing both tags (log scale)")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Which holiday genres are billed together",
    subtitle = "Co-occurrence of IMDb genre tags; the diagonal is each genre's own total",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("plot3.png", p3, width = 9, height = 7.6, dpi = 300, bg = "white")

# ---- Plot 4: popularity against affection ------------------------------------
lab <- bind_rows(
  slice_max(movies, num_votes, n = 8, with_ties = FALSE),
  filter(movies, num_votes > 3000) |> slice_max(average_rating, n = 4, with_ties = FALSE),
  filter(movies, num_votes > 3000) |> slice_min(average_rating, n = 4, with_ties = FALSE)
) |> distinct(tconst, .keep_all = TRUE)

p4 <- ggplot(movies, aes(num_votes, average_rating)) +
  geom_point(aes(colour = title_type), alpha = 0.45, size = 1.7) +
  geom_text_repel(data = lab, aes(label = primary_title), size = 3.1, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.6, force = 4,
                  max.overlaps = Inf, seed = 11, segment.colour = "grey65") +
  scale_x_log10(labels = label_number(scale_cut = cut_short_scale())) +
  scale_colour_manual(values = tpal, labels = tlab, name = NULL) +
  labs(
    title    = "A handful of holiday films everybody has actually seen",
    subtitle = "IMDb rating against number of votes, log scale",
    x = "IMDb votes", y = "Average IMDb rating", caption = src
  )

ggsave("plot4.png", p4, width = 9.6, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 5: how long is a holiday film ---------------------------------------
p5 <- movies |>
  filter(!is.na(runtime_minutes), runtime_minutes >= 30, runtime_minutes <= 180) |>
  mutate(title_type = factor(title_type, rev(names(tpal)))) |>
  ggplot(aes(runtime_minutes, title_type, fill = title_type)) +
  geom_density_ridges(scale = 1.5, colour = "white", linewidth = 0.5, alpha = 0.9,
                      quantile_lines = TRUE, quantiles = 2) +
  scale_fill_manual(values = tpal, guide = "none") +
  scale_y_discrete(labels = tlab, expand = expansion(c(0.05, 0.5))) +
  scale_x_continuous(breaks = seq(30, 180, 30)) +
  labs(
    title    = "TV movies are cut to fit a two-hour slot",
    subtitle = "Runtime distribution by kind of release; the line marks each median",
    x = "Runtime (minutes)", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.8, height = 5.4, dpi = 300, bg = "white")
