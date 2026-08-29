# TidyTuesday 2023-11-28 -- Doctor Who Episodes
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2023/2023-11-28
# 175 episodes of the revived series (2005-2022) with UK viewers, AI rating,
# plus the writer and director credits for each story.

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

src <- "Source: TidyTuesday 2023-11-28 - {datardis} Doctor Who data (Jonathan Kitt)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2023/2023-11-28/"

episodes  <- read_csv(paste0(base, "drwho_episodes.csv"),  show_col_types = FALSE)
writers   <- read_csv(paste0(base, "drwho_writers.csv"),   show_col_types = FALSE)
directors <- read_csv(paste0(base, "drwho_directors.csv"), show_col_types = FALSE)

# The Doctor of the day, from the broadcast date.
doctor_of <- function(d) case_when(
  d < as.Date("2010-01-02") ~ "Eccleston / Tennant",
  d < as.Date("2014-08-23") ~ "Matt Smith",
  d < as.Date("2018-10-07") ~ "Peter Capaldi",
  TRUE                      ~ "Jodie Whittaker"
)
dpal <- c("Eccleston / Tennant" = "#1B4079", "Matt Smith" = "#4D7C8A",
          "Peter Capaldi" = "#C1666B", "Jodie Whittaker" = "#E8AE68")

eps <- episodes |>
  mutate(doctor = factor(doctor_of(first_aired), names(dpal)))

# ---- Plot 1: every episode as a tile -----------------------------------------
p1 <- eps |>
  filter(type == "episode", !is.na(season_number), !is.na(episode_number)) |>
  ggplot(aes(episode_number, fct_rev(factor(season_number)), fill = rating)) +
  geom_tile(colour = "white", linewidth = 0.9) +
  scale_fill_viridis_c(option = "cividis", guide = cbar("Audience Appreciation Index")) +
  scale_x_continuous(breaks = 1:13, expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Thirteen series of Doctor Who, one tile per episode",
    subtitle = "Audience Appreciation Index; specials and the Flux serial are left out",
    x = "Episode within the series", y = "Series", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot1.png", p1, width = 9.4, height = 6, dpi = 300, bg = "white")

# ---- Plot 2: the audience drains away ----------------------------------------
p2 <- ggplot(eps, aes(first_aired, uk_viewers)) +
  geom_line(colour = "grey82", linewidth = 0.4) +
  geom_point(aes(colour = doctor, shape = type), size = 2.4) +
  geom_smooth(method = "loess", formula = y ~ x, span = 0.4, se = FALSE,
              colour = "grey25", linewidth = 0.9, linetype = "22") +
  scale_colour_manual(values = dpal, name = NULL) +
  scale_shape_manual(values = c(episode = 16, special = 17), name = NULL) +
  scale_x_date(date_breaks = "3 years", date_labels = "%Y") +
  labs(
    title    = "Doctor Who lost two thirds of its UK audience",
    subtitle = "Overnight-plus-catch-up viewers for every broadcast, 2005-2022",
    x = "First broadcast", y = "UK viewers (millions)", caption = src
  )

ggsave("plot2.png", p2, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 3: how each series was received ------------------------------------
p3 <- eps |>
  filter(!is.na(season_number)) |>
  mutate(series = factor(season_number)) |>
  ggplot(aes(series, rating, fill = doctor)) +
  geom_boxplot(width = 0.62, outlier.shape = NA, alpha = 0.55, linewidth = 0.4,
               colour = "grey25") +
  geom_jitter(aes(colour = doctor), width = 0.14, size = 1.7, alpha = 0.9,
              show.legend = FALSE) +
  scale_fill_manual(values = dpal, name = NULL) +
  scale_colour_manual(values = dpal) +
  labs(
    title    = "Ratings held up better than viewing figures",
    subtitle = "Audience Appreciation Index by series; each dot is an episode",
    x = "Series", y = "Audience Appreciation Index", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot3.png", p3, width = 9.4, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 4: the writers' room -----------------------------------------------
p4_dat <- writers |>
  inner_join(select(eps, story_number, rating, uk_viewers), by = "story_number") |>
  summarise(episodes = n(), rating = mean(rating), .by = writer) |>
  filter(episodes >= 3) |>
  mutate(writer = fct_reorder(writer, episodes))

p4 <- ggplot(p4_dat, aes(episodes, writer)) +
  geom_segment(aes(x = 0, xend = episodes, yend = writer), colour = "grey85", linewidth = 0.9) +
  geom_point(aes(colour = rating), size = 5.4) +
  scale_colour_viridis_c(option = "cividis", guide = cbar("Mean Appreciation Index")) +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  labs(
    title    = "Who writes Doctor Who",
    subtitle = "Writers with three or more credited stories in the revived series",
    x = "Stories credited", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 8.8, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 5: big audience, or well liked? ------------------------------------
lab <- bind_rows(
  slice_max(eps, rating,      n = 4, with_ties = FALSE),
  slice_min(eps, rating,      n = 4, with_ties = FALSE),
  slice_max(eps, uk_viewers,  n = 4, with_ties = FALSE),
  slice_min(eps, uk_viewers,  n = 4, with_ties = FALSE)
) |> distinct(episode_title, .keep_all = TRUE)

p5 <- ggplot(eps, aes(uk_viewers, rating)) +
  geom_point(aes(colour = doctor), size = 2.8, alpha = 0.9) +
  geom_text_repel(data = lab, aes(label = episode_title), size = 3.1, colour = "grey25",
                  min.segment.length = 0, segment.colour = "grey70", segment.size = 0.3,
                  bg.color = "white", bg.r = 0.12,
                  box.padding = 0.75, point.padding = 0.25, force = 4,
                  max.overlaps = Inf, max.iter = 50000, seed = 7) +
  scale_x_continuous(expand = expansion(mult = 0.09)) +
  scale_y_continuous(expand = expansion(mult = 0.09)) +
  scale_colour_manual(values = dpal, name = NULL) +
  labs(
    title    = "Audience size and audience affection are only loosely linked",
    subtitle = "Every revived-series broadcast; labels mark the extremes on either axis",
    x = "UK viewers (millions)", y = "Audience Appreciation Index", caption = src
  )

ggsave("plot5.png", p5, width = 10.2, height = 6.8, dpi = 300, bg = "white")
