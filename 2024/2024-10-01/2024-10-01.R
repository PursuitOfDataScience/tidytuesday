# TidyTuesday 2024-10-01 -- Chess Game Dataset
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-10-01
# 20,058 Lichess games with ratings, openings, moves and outcomes.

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
src   <- "Source: TidyTuesday 2024-10-01 - Lichess game dataset (Mitchell J, Kaggle)"
night <- "#14161C"
wpal  <- c(white = "#F0EAD6", black = "#3A3A3A", draw = "#8C8C8C")
wlab  <- c(white = "White wins", black = "Black wins", draw = "Draw")

chess <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-10-01/chess.csv",
  show_col_types = FALSE
) |>
  mutate(diff = white_rating - black_rating,
         mean_rating = (white_rating + black_rating) / 2,
         family = str_remove(opening_name, ":.*$") |> str_remove(" \\|.*$") |>
                  str_squish())

# ---- Plot 1: how games end ----------------------------------------------------
p1 <- chess |>
  count(victory_status, winner) |>
  mutate(victory_status = fct_reorder(str_to_sentence(
           recode(victory_status, outoftime = "out of time")), n, sum)) |>
  ggplot(aes(n, victory_status, fill = winner)) +
  geom_col(width = 0.7, colour = night, linewidth = 0.3) +
  scale_fill_manual(values = wpal, labels = wlab, name = NULL) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "How 20,058 Lichess games ended",
    subtitle = "Result by way the game finished",
    x = "Games", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot1.png", p1, width = 8.8, height = 4.8, dpi = 300, bg = night)

# ---- Plot 2: rating gap decides the game --------------------------------------
p2_dat <- chess |>
  filter(abs(diff) <= 500) |>
  mutate(bin = 50 * round(diff / 50)) |>
  count(bin, winner) |>
  mutate(share = n / sum(n), .by = bin)

p2 <- ggplot(p2_dat, aes(bin, share, fill = winner)) +
  geom_area(colour = night, linewidth = 0.2) +
  geom_vline(xintercept = 0, colour = "grey70", linetype = "22") +
  scale_fill_manual(values = wpal, labels = wlab, name = NULL) +
  scale_x_continuous(breaks = seq(-500, 500, 250)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  labs(
    title    = "Rating gap decides the game",
    subtitle = "Outcome by White's rating minus Black's, in 50-point bins",
    x = "White rating minus Black rating", y = "Share of games", caption = src
  ) +
  theme_tt(grid = "none", dark = TRUE)

ggsave("plot2.png", p2, width = 9.2, height = 5.4, dpi = 300, bg = night)

# ---- Plot 3: the opening book -------------------------------------------------
p3_dat <- chess |>
  count(family) |>
  slice_max(n, n = 20, with_ties = FALSE) |>
  left_join(chess |> summarise(white_win = mean(winner == "white"), .by = family),
            by = "family") |>
  mutate(family = fct_reorder(family, n))

p3 <- ggplot(p3_dat, aes(n, family)) +
  geom_segment(aes(x = 0, xend = n, yend = family), colour = "grey32",
               linewidth = 0.9) +
  geom_point(aes(colour = white_win), size = 4.8) +
  scale_colour_gradient2(low = "#3A3A3A", mid = "#8C8C8C", high = "#F0EAD6",
                         midpoint = 0.5, labels = percent,
                         guide = cbar("White's win rate in the opening")) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.07))) +
  labs(
    title    = "The twenty most-played openings",
    subtitle = "Games in the dataset, coloured by how often White won",
    x = "Games", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot3.png", p3, width = 9.4, height = 6.4, dpi = 300, bg = night)

# ---- Plot 4: length of a game -------------------------------------------------
p4 <- chess |>
  filter(turns <= 200) |>
  ggplot(aes(turns, fill = victory_status)) +
  geom_histogram(binwidth = 4, boundary = 0, colour = night, linewidth = 0.15) +
  scale_fill_manual(values = c(resign = "#E4572E", mate = "#F7B32B",
                               outoftime = "#4EA5D9", draw = "#8C8C8C"),
                    labels = c(resign = "Resignation", mate = "Checkmate",
                               outoftime = "Out of time", draw = "Draw"),
                    name = NULL) +
  scale_x_continuous(breaks = seq(0, 200, 25)) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "How long a Lichess game lasts",
    subtitle = "Number of turns, capped at 200",
    x = "Turns", y = "Games", caption = src
  ) +
  theme_tt(grid = "y", dark = TRUE)

ggsave("plot4.png", p4, width = 9.2, height = 5.4, dpi = 300, bg = night)

# ---- Plot 5: who plays whom ----------------------------------------------------
p5 <- chess |>
  ggplot(aes(white_rating, black_rating)) +
  geom_hex(bins = 48) +
  geom_abline(slope = 1, colour = "grey65", linetype = "22") +
  scale_fill_viridis_c(option = "inferno", trans = "log10", labels = comma,
                       guide = cbar("Games per cell")) +
  coord_equal() +
  labs(
    title    = "Lichess matches like with like",
    subtitle = "Rating of the two players in every game",
    x = "White's rating", y = "Black's rating", caption = src
  ) +
  theme_tt(grid = "xy", dark = TRUE)

ggsave("plot5.png", p5, width = 8.4, height = 8, dpi = 300, bg = night)
