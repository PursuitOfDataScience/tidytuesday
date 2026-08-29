# TidyTuesday 2025-10-28 -- British Literary Prizes
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-10-28
# 952 shortlistings and wins across fifteen UK literary prizes, 1991-2022.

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

src <- "Source: TidyTuesday 2025-10-28 - Post45 Data Collective, British literary prizes"
ink <- "#2F3E46"; gold <- "#C8963E"; rose <- "#A4243B"; sage <- "#588157"

prizes <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-10-28/prizes.csv",
  show_col_types = FALSE
)

# ---- Plot 1: who gets shortlisted -----------------------------------------------
p1 <- prizes |>
  count(prize_year, gender) |>
  mutate(share = n / sum(n), .by = prize_year) |>
  mutate(gender = fct_reorder(gender, n, sum)) |>
  ggplot(aes(prize_year, share, fill = gender)) +
  geom_area(colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = c(man = ink, woman = rose, `non-binary` = sage,
                               transman = gold), name = NULL) +
  scale_x_continuous(breaks = seq(1992, 2022, 5), expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Gender of shortlisted and winning authors",
    subtitle = "Share of each year's listings across fifteen prizes",
    x = NULL, y = "Share of listings", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot1.png", p1, width = 9.4, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 2: the prizes and their genres -----------------------------------------
p2_dat <- prizes |>
  count(prize_alias, prize_genre) |>
  mutate(total = sum(n), .by = prize_alias) |>
  mutate(prize_alias = fct_reorder(str_trunc(prize_alias, 38), total))

p2 <- ggplot(p2_dat, aes(n, prize_alias, fill = prize_genre)) +
  geom_col(width = 0.72) +
  scale_fill_viridis_d(option = "turbo", end = 0.94, name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Fifteen prizes, nine genres",
    subtitle = "Listings per prize",
    x = "Listings", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.4, height = 6, dpi = 300, bg = "white")

# ---- Plot 3: where the authors studied ----------------------------------------------
p3_dat <- prizes |>
  filter(!degree_institution %in% c("unknown", "none")) |>
  count(degree_institution, person_role) |>
  mutate(total = sum(n), .by = degree_institution) |>
  filter(degree_institution %in% head(unique(degree_institution[order(-total)]), 20)) |>
  mutate(degree_institution = fct_reorder(str_trunc(degree_institution, 34), total))

p3 <- ggplot(p3_dat, aes(n, degree_institution, fill = person_role)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = c(winner = gold, shortlisted = ink), name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  labs(
    title    = "The universities behind the shortlists",
    subtitle = "Listings by the author's degree institution",
    x = "Listings", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: ethnicity and the prize lists -------------------------------------------
p4 <- prizes |>
  mutate(era = cut(prize_year, c(1990, 2000, 2010, 2023),
                   labels = c("1991-2000", "2001-2010", "2011-2022"))) |>
  count(era, ethnicity_macro) |>
  mutate(share = n / sum(n), .by = era) |>
  mutate(ethnicity_macro = fct_reorder(ethnicity_macro, n, sum)) |>
  ggplot(aes(share, era, fill = ethnicity_macro)) +
  geom_col(width = 0.7) +
  scale_fill_viridis_d(option = "rocket", direction = -1, end = 0.94, name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 3)) +
  labs(
    title    = "Who appears on British prize lists",
    subtitle = "Share of listings by recorded ethnicity, in three eras",
    x = "Share of listings", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9.6, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: the most-listed authors -------------------------------------------------
p5_dat <- prizes |>
  summarise(listings = n(), wins = sum(person_role == "winner"),
            prizes = n_distinct(prize_alias), .by = name) |>
  slice_max(listings, n = 24, with_ties = FALSE) |>
  mutate(name = fct_reorder(name, listings))

p5 <- ggplot(p5_dat, aes(listings, name)) +
  geom_segment(aes(x = 0, xend = listings, yend = name), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(size = prizes, colour = wins)) +
  scale_colour_viridis_c(option = "inferno", direction = -1, end = 0.9,
                         breaks = pretty_breaks(4), guide = cbar("Wins")) +
  scale_size_area(max_size = 6, name = "Different prizes") +
  scale_x_continuous(breaks = pretty_breaks(6), expand = expansion(c(0, 0.07))) +
  labs(
    title    = "The authors who keep being listed",
    subtitle = "Shortlistings and wins across all fifteen prizes",
    x = "Listings", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9, height = 8, dpi = 300, bg = "white")
