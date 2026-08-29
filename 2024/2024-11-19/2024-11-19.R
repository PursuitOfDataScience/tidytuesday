# TidyTuesday 2024-11-19 -- Bob's Burgers Episode Metrics
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-11-19
# Text metrics for 272 episodes across 14 seasons.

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

src <- "Source: TidyTuesday 2024-11-19 - {bobsburgersR} episode metrics (Steven Ponce)"
bun <- "#E9A03C"; patty <- "#8C4A2F"; salad <- "#5B8266"; ketchup <- "#C1121F"

bb <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-11-19/episode_metrics.csv",
  show_col_types = FALSE
)

# ---- Plot 1: the whole run as a grid -----------------------------------------
p1 <- ggplot(bb, aes(episode, fct_rev(factor(season)), fill = unique_words)) +
  geom_tile(colour = "white", linewidth = 0.7) +
  scale_fill_viridis_c(option = "inferno", direction = -1,
                       guide = cbar("Unique words in the episode")) +
  scale_x_continuous(breaks = seq(1, 23, 2), expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Fourteen seasons of Bob's Burgers",
    subtitle = "Distinct words spoken in each episode",
    x = "Episode within the season", y = "Season", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot1.png", p1, width = 9.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 2: the metrics move together, or not -------------------------------
p2_dat <- bb |>
  pivot_longer(dialogue_density:exclamation_ratio, names_to = "metric") |>
  mutate(metric = factor(metric,
    c("dialogue_density", "avg_length", "sentiment_variance", "unique_words",
      "question_ratio", "exclamation_ratio"),
    c("Dialogue density", "Average line length", "Sentiment variance",
      "Unique words", "Questions per line", "Exclamations per line")))

p2 <- ggplot(p2_dat, aes(season, value, group = season)) +
  geom_boxplot(aes(fill = metric), outlier.shape = NA, alpha = 0.55,
               linewidth = 0.35, colour = "grey30", width = 0.66) +
  geom_jitter(width = 0.15, size = 0.8, alpha = 0.4, colour = "grey25") +
  facet_wrap(~metric, scales = "free_y") +
  scale_fill_viridis_d(option = "turbo", end = 0.9, guide = "none") +
  scale_x_continuous(breaks = seq(2, 14, 2)) +
  labs(
    title    = "Six text metrics, season by season",
    subtitle = "Each dot is one episode",
    x = "Season", y = NULL, caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot2.png", p2, width = 9.8, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 3: questions against exclamations ----------------------------------
p3_lab <- bind_rows(slice_max(bb, question_ratio, n = 4, with_ties = FALSE),
                    slice_max(bb, exclamation_ratio, n = 4, with_ties = FALSE),
                    slice_min(bb, question_ratio, n = 3, with_ties = FALSE)) |>
  mutate(tag = paste0("S", season, "E", episode))

p3 <- ggplot(bb, aes(question_ratio, exclamation_ratio)) +
  geom_point(aes(colour = season), size = 2.6, alpha = 0.85) +
  geom_text_repel(data = p3_lab, aes(label = tag), size = 3, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.5, force = 5,
                  seed = 3, max.overlaps = Inf, segment.colour = "grey65") +
  scale_colour_viridis_c(option = "plasma", direction = -1, end = 0.9,
                         breaks = seq(2, 14, 3), guide = cbar("Season")) +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(labels = percent) +
  labs(
    title    = "Questions against exclamations",
    subtitle = "Share of lines ending in each mark, one point per episode",
    x = "Questions per line", y = "Exclamations per line", caption = src
  )

ggsave("plot3.png", p3, width = 9, height = 6, dpi = 300, bg = "white")

# ---- Plot 4: how the show's voice drifted ------------------------------------
p4_dat <- bb |>
  arrange(season, episode) |>
  mutate(idx = row_number()) |>
  select(idx, season, avg_length, unique_words) |>
  pivot_longer(c(avg_length, unique_words)) |>
  mutate(name = factor(name, c("avg_length", "unique_words"),
                       c("Average line length (characters)",
                         "Unique words per episode")))

p4 <- ggplot(p4_dat, aes(idx, value)) +
  geom_line(colour = "grey82", linewidth = 0.4) +
  geom_point(aes(colour = season), size = 1.4) +
  geom_smooth(method = "loess", formula = y ~ x, span = 0.35, se = FALSE,
              colour = patty, linewidth = 1) +
  facet_wrap(~name, scales = "free_y", ncol = 1) +
  scale_colour_viridis_c(option = "plasma", direction = -1, end = 0.9,
                         breaks = seq(2, 14, 3), guide = cbar("Season")) +
  labs(
    title    = "More words, shorter lines",
    subtitle = "Every episode in broadcast order",
    x = "Episode number in the run", y = NULL, caption = src
  )

ggsave("plot4.png", p4, width = 9.4, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 5: the talkiest episodes -------------------------------------------
p5_dat <- bb |>
  slice_max(unique_words, n = 22, with_ties = FALSE) |>
  mutate(tag = fct_reorder(paste0("Season ", season, ", episode ", episode),
                           unique_words))

p5 <- ggplot(p5_dat, aes(unique_words, tag)) +
  geom_segment(aes(x = min(unique_words) - 40, xend = unique_words, yend = tag),
               colour = "grey85", linewidth = 0.9) +
  geom_point(aes(colour = dialogue_density), size = 4.6) +
  scale_colour_viridis_c(option = "viridis", direction = -1, labels = percent,
                         guide = cbar("Share of the script that is dialogue")) +
  scale_x_continuous(expand = expansion(c(0.01, 0.05))) +
  labs(
    title    = "The 22 episodes with the largest vocabulary",
    subtitle = "Distinct words used in the episode",
    x = "Unique words", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9, height = 6.4, dpi = 300, bg = "white")
