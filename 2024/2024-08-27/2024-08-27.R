# TidyTuesday 2024-08-27 -- Power Rangers
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-08-27
# 921 episodes across 28 seasons of Power Rangers, with IMDb ratings.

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

src  <- "Source: TidyTuesday 2024-08-27 - Power Rangers IMDb data (Tati Micheletti)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-08-27/"
ranger <- c(Saban = "#E63946", `Saban Brands` = "#F4A261",
            Disney = "#2A9D8F", `Saban/Disney` = "#7B4B94")

eps <- read_csv(paste0(base, "power_rangers_episodes.csv"), show_col_types = FALSE)
sea <- read_csv(paste0(base, "power_rangers_seasons.csv"),  show_col_types = FALSE) |>
  mutate(across(starts_with("air_date"), ~ as.Date(.x)))

eps <- eps |> left_join(select(sea, season_title, season_num, producer),
                        by = "season_title")

# ---- Plot 1: every episode, in order -----------------------------------------
p1 <- eps |>
  filter(episode_num >= 1) |>
  ggplot(aes(episode_num, fct_rev(fct_reorder(season_title, season_num)),
             fill = IMDB_rating)) +
  geom_tile(colour = "white", linewidth = 0.4) +
  scale_fill_viridis_c(option = "turbo", guide = cbar("IMDb rating")) +
  scale_x_continuous(breaks = seq(5, 60, 5), expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Twenty-eight seasons, one tile per episode",
    subtitle = "IMDb rating of every Power Rangers episode",
    x = "Episode number within the season", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot1.png", p1, width = 10, height = 7.4, dpi = 300, bg = "white")

# ---- Plot 2: the ratings drift ------------------------------------------------
p2_lab <- bind_rows(slice_max(eps, IMDB_rating, n = 5, with_ties = FALSE),
                    slice_min(eps, IMDB_rating, n = 5, with_ties = FALSE))

p2 <- ggplot(eps, aes(air_date, IMDB_rating)) +
  geom_point(aes(colour = producer, size = total_votes), alpha = 0.6) +
  geom_smooth(method = "loess", formula = y ~ x, span = 0.3, se = FALSE,
              colour = "grey20", linewidth = 0.9) +
  geom_text_repel(data = p2_lab, aes(label = str_trunc(episode_title, 26)),
                  size = 2.9, colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 6, seed = 4, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_colour_manual(values = ranger, name = NULL) +
  scale_size_area(max_size = 5, name = "IMDb votes") +
  scale_x_date(date_breaks = "4 years", date_labels = "%Y") +
  labs(
    title    = "Thirty years of Power Rangers ratings",
    subtitle = "Every episode by air date",
    x = NULL, y = "IMDb rating", caption = src
  )

ggsave("plot2.png", p2, width = 9.8, height = 6, dpi = 300, bg = "white")

# ---- Plot 3: season by season -------------------------------------------------
p3 <- eps |>
  mutate(season_title = fct_reorder(season_title, season_num, .desc = TRUE)) |>
  ggplot(aes(IMDB_rating, season_title, fill = producer)) +
  geom_boxplot(width = 0.62, outlier.shape = NA, alpha = 0.6, linewidth = 0.35,
               colour = "grey30") +
  geom_jitter(height = 0.14, size = 0.9, alpha = 0.45, colour = "grey25") +
  scale_fill_manual(values = ranger, name = NULL) +
  labs(
    title    = "Which season did fans like best?",
    subtitle = "Distribution of episode ratings in each season, oldest at the top",
    x = "IMDb rating", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.4, height = 7.6, dpi = 300, bg = "white")

# ---- Plot 4: attention against affection --------------------------------------
p4 <- ggplot(eps, aes(total_votes, IMDB_rating)) +
  geom_hex(bins = 30) +
  geom_smooth(method = "loess", formula = y ~ x, colour = "#E63946",
              linewidth = 0.9, se = FALSE) +
  scale_fill_viridis_c(option = "mako", direction = -1,
                       guide = cbar("Episodes per cell")) +
  scale_x_log10() +
  labs(
    title    = "Votes against rating",
    subtitle = "IMDb rating and number of votes for every episode, log scale",
    x = "IMDb votes", y = "IMDb rating", caption = src
  )

ggsave("plot4.png", p4, width = 9, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 5: the shape of a season run ----------------------------------------
p5_dat <- sea |>
  mutate(days = as.numeric(air_date_last_ep - air_date_first_ep),
         per_week = number_of_episodes / (days / 7),
         season_title = fct_reorder(season_title, season_num, .desc = TRUE))

p5 <- ggplot(p5_dat, aes(y = season_title)) +
  geom_segment(aes(x = air_date_first_ep, xend = air_date_last_ep,
                   yend = season_title, colour = IMDB_rating), linewidth = 3.2,
               lineend = "round") +
  scale_colour_viridis_c(option = "turbo", guide = cbar("Season IMDb rating")) +
  scale_x_date(date_breaks = "5 years", date_labels = "%Y") +
  labs(
    title    = "When each season was on air",
    subtitle = "First to last broadcast, coloured by the season's IMDb rating",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.6, height = 7, dpi = 300, bg = "white")
