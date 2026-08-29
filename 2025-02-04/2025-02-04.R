# TidyTuesday 2025-02-04 -- The Simpsons
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-02-04
# Characters, locations, episodes and 31,793 script lines from seasons 21-28.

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

src  <- "Source: TidyTuesday 2025-02-04 - The Simpsons dataset (Prashant Banerjee, Kaggle)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-02-04/"
yellow <- "#FED41D"; blue <- "#70D1FE"; hair <- "#0057A8"; dress <- "#D6E69F"

chars   <- read_csv(paste0(base, "simpsons_characters.csv"),  show_col_types = FALSE)
eps     <- read_csv(paste0(base, "simpsons_episodes.csv"),    show_col_types = FALSE)
locs    <- read_csv(paste0(base, "simpsons_locations.csv"),   show_col_types = FALSE)
lines   <- read_csv(paste0(base, "simpsons_script_lines.csv"), show_col_types = FALSE)

# ---- Plot 1: the audience walks away ------------------------------------------
p1_lab <- bind_rows(slice_max(eps, us_viewers_in_millions, n = 3, with_ties = FALSE),
                    slice_max(eps, imdb_rating, n = 3, with_ties = FALSE),
                    slice_min(eps, imdb_rating, n = 3, with_ties = FALSE))

p1 <- eps |>
  filter(!is.na(us_viewers_in_millions)) |>
  ggplot(aes(original_air_date, us_viewers_in_millions)) +
  geom_line(colour = "grey84", linewidth = 0.4) +
  geom_point(aes(colour = imdb_rating), size = 2.4) +
  geom_smooth(method = "loess", formula = y ~ x, span = 0.4, se = FALSE,
              colour = hair, linewidth = 1) +
  geom_text_repel(data = p1_lab, aes(label = str_trunc(title, 26)), size = 2.9,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 6, seed = 3, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_colour_viridis_c(option = "inferno", direction = -1, end = 0.9,
                         guide = cbar("IMDb rating")) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = label_number(suffix = "M")) +
  labs(
    title    = "Seasons 21 to 28, week by week",
    subtitle = "US viewers for each episode",
    x = NULL, y = "US viewers", caption = src
  )

ggsave("plot1.png", p1, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 2: who gets the lines -----------------------------------------------
p2_dat <- lines |>
  filter(speaking_line, !is.na(raw_character_text)) |>
  summarise(lines = n(), words = sum(word_count, na.rm = TRUE),
            .by = raw_character_text) |>
  slice_max(words, n = 22, with_ties = FALSE) |>
  mutate(raw_character_text = fct_reorder(raw_character_text, words))

p2 <- ggplot(p2_dat, aes(words, raw_character_text)) +
  geom_col(aes(fill = words / lines), width = 0.72) +
  scale_fill_gradientn(colours = c(dress, yellow, "#E08D0F"),
                       guide = cbar("Mean words per line")) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Who does the talking in Springfield",
    subtitle = "Words spoken across seasons 21 to 28",
    x = "Words spoken", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.2, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 3: where the show happens --------------------------------------------
p3_dat <- lines |>
  filter(!is.na(raw_location_text)) |>
  count(raw_location_text) |>
  slice_max(n, n = 20, with_ties = FALSE) |>
  mutate(raw_location_text = fct_reorder(str_trunc(raw_location_text, 34), n))

p3 <- ggplot(p3_dat, aes(n, raw_location_text)) +
  geom_segment(aes(x = 0, xend = n, yend = raw_location_text), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.6) +
  scale_colour_gradientn(colours = c(blue, hair), guide = "none") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.07))) +
  labs(
    title    = "The sets that get the most screen time",
    subtitle = "Script lines set in each location",
    x = "Script lines", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.8, height = 6, dpi = 300, bg = "white")

# ---- Plot 4: the family's share of the script ---------------------------------
family <- c("Homer Simpson", "Marge Simpson", "Bart Simpson", "Lisa Simpson")

p4_dat <- lines |>
  filter(speaking_line, !is.na(raw_character_text)) |>
  inner_join(select(eps, id, season, number_in_season), by = c("episode_id" = "id")) |>
  mutate(who = if_else(raw_character_text %in% family, raw_character_text,
                       "Everyone else")) |>
  summarise(words = sum(word_count, na.rm = TRUE), .by = c(season, who)) |>
  mutate(share = words / sum(words), .by = season) |>
  mutate(who = factor(who, c(family, "Everyone else")))

p4 <- ggplot(p4_dat, aes(season, share, fill = who)) +
  geom_area(colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = c(`Homer Simpson` = "#FED41D",
                               `Marge Simpson` = "#70D1FE",
                               `Bart Simpson` = "#F0803C",
                               `Lisa Simpson` = "#D6E69F",
                               `Everyone else` = "grey72"), name = NULL) +
  scale_x_continuous(breaks = 21:28, expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "How much of the script the family speaks",
    subtitle = "Share of words per season",
    x = "Season", y = "Share of words spoken", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 5: ratings against viewers -------------------------------------------
p5 <- eps |>
  filter(!is.na(imdb_rating), !is.na(us_viewers_in_millions)) |>
  ggplot(aes(us_viewers_in_millions, imdb_rating)) +
  geom_point(aes(colour = factor(season), size = imdb_votes), alpha = 0.85) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey25", fill = "grey88",
              linewidth = 0.9) +
  scale_colour_viridis_d(option = "turbo", end = 0.92, name = "Season") +
  scale_size_area(max_size = 6, name = "IMDb votes") +
  scale_x_continuous(labels = label_number(suffix = "M")) +
  guides(colour = guide_legend(nrow = 1)) +
  labs(
    title    = "Bigger audience, better rating",
    subtitle = "Every episode of seasons 21 to 28",
    x = "US viewers", y = "IMDb rating", caption = src
  )

ggsave("plot5.png", p5, width = 9.4, height = 6.2, dpi = 300, bg = "white")
