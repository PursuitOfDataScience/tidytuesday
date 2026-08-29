# TidyTuesday 2025-03-25 -- Amazon Annual Reports
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-03-25
# 411,626 words from Amazon's 10-K annual reports, 2005 to 2023.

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

src <- "Source: TidyTuesday 2025-03-25 - Amazon annual reports (Gregory Vander Vinne)"
smile <- "#FF9900"; ink <- "#232F3E"; teal <- "#2A9D8F"; rose <- "#C1436A"

words <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-03-25/report_words_clean.csv",
  show_col_types = FALSE
)

totals <- words |> count(year, name = "total")

# ---- Plot 1: the reports keep growing -----------------------------------------
p1 <- totals |>
  ggplot(aes(year, total)) +
  geom_col(aes(fill = total), width = 0.82) +
  scale_fill_gradientn(colours = c("#FFE0B2", smile, "#B36B00"), guide = "none") +
  scale_x_continuous(breaks = seq(2005, 2023, 2)) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Amazon's annual report, word by word",
    subtitle = "Words in each year's cleaned 10-K text",
    x = NULL, y = "Words", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.2, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 2: the words that never change --------------------------------------
p2_dat <- words |>
  count(word) |>
  slice_max(n, n = 26, with_ties = FALSE) |>
  mutate(word = fct_reorder(word, n))

p2 <- ggplot(p2_dat, aes(n, word)) +
  geom_segment(aes(x = 0, xend = n, yend = word), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.4) +
  scale_colour_gradientn(colours = c("#FFE0B2", smile, "#B36B00"), guide = "none") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.07))) +
  labs(
    title    = "The vocabulary of a 10-K",
    subtitle = "Most frequent words across all nineteen reports",
    x = "Times used", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8.4, height = 7, dpi = 300, bg = "white")

# ---- Plot 3: words that arrived, words that left ------------------------------
share <- words |>
  count(year, word) |>
  left_join(totals, by = "year") |>
  mutate(share = n / total)

watch <- c("cloud", "aws", "advertising", "prime", "streaming", "logistics",
           "subscription", "grocery", "artificial", "devices", "kindle",
           "sustainability")

p3 <- share |>
  filter(word %in% watch) |>
  complete(year = 2005:2023, word = watch, fill = list(share = 0)) |>
  ggplot(aes(year, share, colour = word)) +
  geom_line(linewidth = 0.9) +
  facet_wrap(~word, scales = "free_y") +
  scale_colour_viridis_d(option = "turbo", end = 0.92, guide = "none") +
  scale_x_continuous(breaks = seq(2006, 2022, 8)) +
  scale_y_continuous(labels = label_percent(accuracy = 0.01)) +
  labs(
    title    = "Twelve words, nineteen reports",
    subtitle = "Each word's share of that year's report text",
    x = NULL, y = "Share of the year's words", caption = src
  )

ggsave("plot3.png", p3, width = 9.8, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: the biggest movers -------------------------------------------------
p4_dat <- share |>
  filter(year %in% c(2005, 2023)) |>
  select(year, word, share) |>
  pivot_wider(names_from = year, values_from = share, names_prefix = "y",
              values_fill = 0) |>
  filter(y2005 + y2023 > 0.0004) |>
  mutate(change = y2023 - y2005) |>
  slice_max(abs(change), n = 24, with_ties = FALSE) |>
  mutate(word = fct_reorder(word, change))

p4 <- ggplot(p4_dat, aes(y = word)) +
  geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.4) +
  geom_segment(aes(x = 0, xend = change, yend = word, colour = change > 0),
               linewidth = 1.1) +
  geom_point(aes(x = change, colour = change > 0), size = 3.2) +
  scale_colour_manual(values = c(`TRUE` = teal, `FALSE` = rose), name = NULL,
                      labels = c(`TRUE` = "More common in 2023",
                                 `FALSE` = "More common in 2005")) +
  scale_x_continuous(labels = label_percent(accuracy = 0.01)) +
  labs(
    title    = "What Amazon started and stopped talking about",
    subtitle = "Change in each word's share of the report between 2005 and 2023",
    x = "Change in share of report text", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9.4, height = 7, dpi = 300, bg = "white")

# ---- Plot 5: how varied is the language ----------------------------------------
p5_dat <- words |>
  summarise(distinct = n_distinct(word), total = n(), .by = year) |>
  mutate(ttr = distinct / total)

p5 <- ggplot(p5_dat, aes(total, distinct)) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey35", fill = "grey88",
              linewidth = 0.8) +
  geom_point(aes(colour = year), size = 4) +
  geom_text_repel(aes(label = year), size = 3, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.45, force = 4,
                  seed = 5, max.overlaps = Inf, segment.colour = "grey65") +
  scale_colour_viridis_c(option = "inferno", direction = -1, end = 0.88,
                         guide = "none") +
  scale_x_continuous(labels = comma) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "Longer reports, wider vocabulary",
    subtitle = "Distinct words against total words in each annual report",
    x = "Words in the report", y = "Distinct words", caption = src
  )

ggsave("plot5.png", p5, width = 8.8, height = 6, dpi = 300, bg = "white")
