# TidyTuesday 2024-09-24 -- International Mathematical Olympiad
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-09-24
# 65 editions of the IMO: country results, 21,707 individual scores and a timeline.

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

src  <- "Source: TidyTuesday 2024-09-24 - International Mathematical Olympiad results"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-09-24/"
gold <- "#D4AF37"; silver <- "#A8A9AD"; bronze <- "#A97142"; ink <- "#22223B"

country  <- read_csv(paste0(base, "country_results_df.csv"),   show_col_types = FALSE)
indiv    <- read_csv(paste0(base, "individual_results_df.csv"), show_col_types = FALSE)
timeline <- read_csv(paste0(base, "timeline_df.csv"),           show_col_types = FALSE)

# ---- Plot 1: the Olympiad goes global ----------------------------------------
p1 <- timeline |>
  select(year, countries, all_contestant) |>
  pivot_longer(-year) |>
  mutate(name = factor(name, c("countries", "all_contestant"),
                       c("Countries taking part", "Contestants"))) |>
  ggplot(aes(year, value, colour = name)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 1.5) +
  facet_wrap(~name, scales = "free_y", ncol = 1) +
  scale_colour_manual(values = c(ink, "#2A9D8F"), guide = "none") +
  scale_x_continuous(breaks = seq(1960, 2020, 10)) +
  scale_y_continuous(expand = expansion(c(0.03, 0.06))) +
  labs(
    title    = "Sixty-five years of the IMO",
    subtitle = "Participating countries and contestants at each edition",
    x = NULL, y = NULL, caption = src
  )

ggsave("plot1.png", p1, width = 9, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 2: women at the Olympiad -------------------------------------------
p2 <- timeline |>
  filter(!is.na(female_contestant)) |>
  mutate(share = female_contestant / all_contestant) |>
  ggplot(aes(year, share)) +
  geom_col(aes(fill = share), width = 0.85) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = ink,
              linewidth = 0.9) +
  scale_fill_gradientn(colours = c("#F2E9E4", "#C9ADA7", "#9A8C98", "#4A4E69"),
                       guide = "none") +
  scale_x_continuous(breaks = seq(1960, 2020, 10)) +
  scale_y_continuous(labels = percent, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Women are a tenth of the IMO field",
    subtitle = "Female contestants as a share of all contestants at each edition",
    x = NULL, y = "Share of contestants", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot2.png", p2, width = 9, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 3: the all-time medal table ----------------------------------------
p3_dat <- country |>
  summarise(across(c(awards_gold, awards_silver, awards_bronze), \(x) sum(x, na.rm = TRUE)),
            years = n(), .by = country) |>
  mutate(total = awards_gold + awards_silver + awards_bronze) |>
  slice_max(total, n = 22, with_ties = FALSE) |>
  pivot_longer(starts_with("awards_"), names_to = "medal", values_to = "n") |>
  mutate(medal = factor(str_remove(medal, "awards_"), c("gold", "silver", "bronze"),
                        c("Gold", "Silver", "Bronze")),
         country = fct_reorder(country, total))

p3 <- ggplot(p3_dat, aes(n, country, fill = medal)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = c(Gold = gold, Silver = silver, Bronze = bronze),
                    name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  labs(
    title    = "All-time IMO medal table",
    subtitle = "Individual medals won by each country, 1959-2024",
    x = "Medals", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9, height = 7, dpi = 300, bg = "white")

# ---- Plot 4: which problems break the field ----------------------------------
p4_dat <- indiv |>
  select(year, p1:p6) |>
  pivot_longer(p1:p6, names_to = "problem", values_to = "score") |>
  filter(!is.na(score)) |>
  summarise(mean_score = mean(score), n = n(), .by = c(year, problem)) |>
  mutate(problem = factor(problem, paste0("p", 1:6),
                          paste("Problem", 1:6)))

p4 <- ggplot(p4_dat, aes(year, mean_score, colour = problem)) +
  geom_line(linewidth = 0.9) +
  facet_wrap(~problem) +
  scale_colour_viridis_d(option = "turbo", end = 0.9, guide = "none") +
  scale_x_continuous(breaks = seq(1960, 2020, 20)) +
  scale_y_continuous(limits = c(0, 7), breaks = seq(0, 7, 2)) +
  labs(
    title    = "Problems 3 and 6 are the hard ones",
    subtitle = "Mean score out of 7 on each problem, by year",
    x = NULL, y = "Mean score", caption = src
  )

ggsave("plot4.png", p4, width = 9.6, height = 6, dpi = 300, bg = "white")

# ---- Plot 5: perfect scores ---------------------------------------------------
p5_dat <- indiv |>
  filter(!is.na(total)) |>
  summarise(perfect = sum(total == 42), n = n(), .by = c(year, country)) |>
  filter(perfect > 0) |>
  summarise(perfect = sum(perfect), .by = country) |>
  slice_max(perfect, n = 18, with_ties = FALSE) |>
  mutate(country = fct_reorder(country, perfect))

p5 <- ggplot(p5_dat, aes(perfect, country)) +
  geom_segment(aes(x = 0, xend = perfect, yend = country), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = perfect), size = 4.8) +
  scale_colour_gradientn(colours = c("#E9DCC9", gold, "#8A6A12"), guide = "none") +
  scale_x_continuous(breaks = pretty_breaks(6), expand = expansion(c(0, 0.07))) +
  labs(
    title    = "Perfect papers, country by country",
    subtitle = "Contestants scoring the full 42 points, 1959-2024",
    x = "Perfect scores", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.6, height = 5.8, dpi = 300, bg = "white")
