# TidyTuesday 2025-09-23 -- FIDE Chess Ratings
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-09-23
# The August and September 2025 FIDE standard rating lists.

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

src  <- "Source: TidyTuesday 2025-09-23 - FIDE standard rating lists"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-09-23/"
light <- "#F0EAD6"; dark <- "#3A3A3A"; move <- "#E4572E"; calm <- "#2A6F97"

aug <- read_csv(paste0(base, "fide_ratings_august.csv"),    show_col_types = FALSE)
sep <- read_csv(paste0(base, "fide_ratings_september.csv"), show_col_types = FALSE)

# ---- Plot 1: the shape of the rating pool ----------------------------------------
p1 <- sep |>
  mutate(sex = factor(sex, c("M", "F"), c("Men", "Women"))) |>
  ggplot(aes(rating, fill = sex)) +
  geom_histogram(binwidth = 25, boundary = 1400, colour = "white",
                 linewidth = 0.12) +
  scale_fill_manual(values = c(Men = calm, Women = move), name = NULL) +
  scale_x_continuous(breaks = seq(1400, 2800, 200)) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Every rated chess player in September 2025",
    subtitle = "FIDE standard ratings, 25-point bins",
    x = "FIDE rating", y = "Players", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.4, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 2: ratings by federation --------------------------------------------------
p2_dat <- sep |>
  add_count(fed) |>
  filter(n >= 1500) |>
  mutate(fed = fct_reorder(fed, rating, median))

p2 <- ggplot(p2_dat, aes(rating, fed, fill = after_stat(x))) +
  geom_density_ridges_gradient(scale = 2.2, colour = "white", linewidth = 0.3,
                               rel_min_height = 0.005) +
  scale_fill_viridis_c(option = "mako", direction = -1,
                       guide = cbar("FIDE rating")) +
  scale_x_continuous(breaks = seq(1400, 2800, 200)) +
  labs(
    title    = "Rating distributions by federation",
    subtitle = "Federations with at least 1,500 rated players",
    x = "FIDE rating", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.2, height = 8, dpi = 300, bg = "white")

# ---- Plot 3: rating against age -------------------------------------------------------
p3_dat <- sep |>
  filter(bday > 1920, bday <= 2020) |>
  mutate(age = 2025 - bday)

p3 <- ggplot(p3_dat, aes(age, rating)) +
  geom_hex(bins = 48) +
  geom_smooth(method = "gam", formula = y ~ s(x, bs = "cs"), colour = move,
              linewidth = 1, se = FALSE) +
  scale_fill_viridis_c(option = "rocket", direction = -1, trans = "log10",
                       labels = comma, guide = cbar("Players per cell")) +
  labs(
    title    = "Rating peaks in the mid-thirties",
    subtitle = "Every rated player by age in 2025",
    x = "Age (years)", y = "FIDE rating", caption = src
  )

ggsave("plot3.png", p3, width = 9.2, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 4: who holds a title ---------------------------------------------------------
p4_dat <- sep |>
  filter(!is.na(title)) |>
  count(title, sex) |>
  mutate(total = sum(n), .by = title) |>
  mutate(title = fct_reorder(title, total),
         sex = factor(sex, c("M", "F"), c("Men", "Women")))

p4 <- ggplot(p4_dat, aes(n, title, fill = sex)) +
  geom_col(width = 0.72) +
  geom_text(data = ~distinct(.x, title, total),
            aes(x = total, y = title, label = comma(total)), inherit.aes = FALSE,
            hjust = -0.2, size = 3.1, colour = "grey35") +
  scale_fill_manual(values = c(Men = calm, Women = move), name = NULL) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.12))) +
  labs(
    title    = "FIDE titles in the September list",
    subtitle = "Players holding each title",
    x = "Players", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 8.8, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 5: one month of rating change -------------------------------------------------
p5_dat <- aug |>
  distinct(id, .keep_all = TRUE) |>
  select(id, rating_aug = rating) |>
  inner_join(distinct(sep, id, .keep_all = TRUE) |>
               select(id, name, fed, sex, rating_sep = rating, games, bday),
             by = "id") |>
  mutate(delta = rating_sep - rating_aug) |>
  filter(games > 0, abs(delta) <= 150)

p5_lab <- bind_rows(slice_max(p5_dat, delta, n = 5, with_ties = FALSE),
                    slice_min(p5_dat, delta, n = 5, with_ties = FALSE))

p5 <- ggplot(p5_dat, aes(games, delta)) +
  geom_hline(yintercept = 0, colour = "grey60", linetype = "22") +
  geom_point(aes(colour = rating_sep), size = 1, alpha = 0.35) +
  geom_text_repel(data = p5_lab, aes(label = str_trunc(name, 24)), size = 2.9,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 6, seed = 3, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_colour_viridis_c(option = "mako", direction = -1,
                         guide = cbar("September rating")) +
  labs(
    title    = "One month of rating movement",
    subtitle = "Change from the August to the September list, players who played",
    x = "Games played in the period", y = "Rating change", caption = src
  )

ggsave("plot5.png", p5, width = 9.4, height = 6, dpi = 300, bg = "white")
