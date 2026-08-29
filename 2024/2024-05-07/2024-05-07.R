# TidyTuesday 2024-05-07 -- Rolling Stone's 500 Greatest Albums
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-05-07
# 691 albums that made the 2003, 2012 or 2020 edition of the list.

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

src <- "Source: TidyTuesday 2024-05-07 - Rolling Stone 500 Greatest Albums (Kaggle)"
vinyl <- "#22223B"; gold <- "#E9A03C"; rose <- "#C1436A"; teal <- "#2A9D8F"

rs <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-05-07/rolling_stone.csv",
  show_col_types = FALSE
)

# ---- Plot 1: the list rewrites itself ----------------------------------------
p1_dat <- rs |>
  filter(!is.na(rank_2003), !is.na(rank_2020)) |>
  mutate(move = rank_2003 - rank_2020)

p1_lab <- bind_rows(slice_max(p1_dat, move, n = 6, with_ties = FALSE),
                    slice_min(p1_dat, move, n = 6, with_ties = FALSE))

p1 <- ggplot(p1_dat, aes(rank_2003, rank_2020)) +
  geom_abline(slope = 1, colour = "grey75", linetype = "22") +
  geom_point(aes(colour = move), size = 2.2, alpha = 0.85) +
  geom_text_repel(data = p1_lab, aes(label = str_trunc(album, 30)), size = 2.9,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 6, max.overlaps = Inf, seed = 3,
                  segment.colour = "grey65") +
  scale_colour_gradient2(low = rose, mid = "grey82", high = teal, midpoint = 0,
                         guide = cbar("Places gained since 2003")) +
  scale_x_reverse(breaks = c(1, 100, 250, 400, 500)) +
  scale_y_reverse(breaks = c(1, 100, 250, 400, 500)) +
  coord_equal() +
  labs(
    title    = "Seventeen years of second thoughts",
    subtitle = "Rank in the 2003 list against rank in the 2020 list",
    x = "Rank in 2003", y = "Rank in 2020", caption = src
  )

ggsave("plot1.png", p1, width = 8.6, height = 8.4, dpi = 300, bg = "white")

# ---- Plot 2: which decades each edition loved --------------------------------
p2_dat <- rs |>
  select(release_year, rank_2003, rank_2012, rank_2020) |>
  pivot_longer(-release_year, names_to = "edition", values_to = "rank") |>
  filter(!is.na(rank)) |>
  mutate(edition = str_remove(edition, "rank_")) |>
  count(edition, release_year)

p2 <- ggplot(p2_dat, aes(release_year, n, colour = edition)) +
  geom_line(linewidth = 0.9, alpha = 0.9) +
  geom_point(size = 1.3) +
  scale_colour_manual(values = c(`2003` = vinyl, `2012` = gold, `2020` = rose),
                      name = "List edition") +
  scale_x_continuous(breaks = seq(1955, 2020, 10)) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "The canon shifts forward, slowly",
    subtitle = "Albums in each edition of the list, by year of release",
    x = "Year of release", y = "Albums in the list", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot2.png", p2, width = 9.2, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 3: genre and gender ------------------------------------------------
p3_dat <- rs |>
  filter(!is.na(genre), !is.na(artist_gender), !is.na(rank_2020)) |>
  count(genre, artist_gender) |>
  mutate(total = sum(n), .by = genre) |>
  mutate(genre = fct_reorder(str_trunc(genre, 40), total))

p3 <- ggplot(p3_dat, aes(n, genre, fill = artist_gender)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = c(Male = vinyl, Female = rose, `Male/Female` = gold),
                    name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  labs(
    title    = "What the 2020 list is made of",
    subtitle = "Albums by genre, split by the gender make-up of the act",
    x = "Albums in the 2020 list", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.2, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 4: critical rank against streaming popularity ----------------------
p4_dat <- rs |> filter(!is.na(rank_2020), !is.na(spotify_popularity))
p4_lab <- bind_rows(slice_max(p4_dat, spotify_popularity, n = 7, with_ties = FALSE),
                    filter(p4_dat, rank_2020 <= 10))

p4 <- ggplot(p4_dat, aes(rank_2020, spotify_popularity)) +
  geom_point(aes(colour = release_year), size = 2.2, alpha = 0.85) +
  geom_smooth(method = "loess", formula = y ~ x, colour = vinyl, fill = "grey88",
              linewidth = 0.9) +
  geom_text_repel(data = p4_lab, aes(label = str_trunc(album, 28)), size = 2.9,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 6, max.overlaps = Inf, seed = 4,
                  segment.colour = "grey65") +
  scale_colour_viridis_c(option = "plasma", direction = -1, end = 0.92,
                         guide = cbar("Year of release")) +
  labs(
    title    = "Critical rank barely predicts streaming",
    subtitle = "Spotify popularity score against 2020 list position",
    x = "Rank in the 2020 list", y = "Spotify popularity (0-100)", caption = src
  )

ggsave("plot4.png", p4, width = 9.4, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 5: the artists with the most entries -------------------------------
p5_dat <- rs |>
  filter(!is.na(rank_2020)) |>
  summarise(albums = n(), best = min(rank_2020), .by = clean_name) |>
  slice_max(albums, n = 20, with_ties = FALSE) |>
  mutate(clean_name = fct_reorder(clean_name, albums))

p5 <- ggplot(p5_dat, aes(albums, clean_name)) +
  geom_segment(aes(x = 0, xend = albums, yend = clean_name), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = best), size = 4.6) +
  scale_colour_viridis_c(option = "magma", direction = 1, end = 0.85,
                         guide = cbar("Best position on the 2020 list")) +
  scale_x_continuous(breaks = pretty_breaks(6), expand = expansion(c(0, 0.07))) +
  labs(
    title    = "The most-listed artists of 2020",
    subtitle = "Albums each act placed in the 2020 edition",
    x = "Albums in the list", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.8, height = 6.4, dpi = 300, bg = "white")
