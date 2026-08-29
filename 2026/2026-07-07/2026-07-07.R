# TidyTuesday 2026-07-07 -- UFC Fighters and Fights
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-07-07
# 3,145 UFC athletes with career striking, grappling and record statistics.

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
src   <- "Source: TidyTuesday 2026-07-07 - UFC athlete and fight statistics"
night <- "#14161C"
red   <- "#D20A0A"; gold <- "#F7B32B"; steel <- "#4EA5D9"

ath <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-07-07/ufc_athletes.csv",
  show_col_types = FALSE
) |>
  mutate(fights = wins + losses + draws,
         win_rate = wins / pmax(fights, 1))

wc_order <- c("Strawweight", "Flyweight", "Bantamweight", "Featherweight",
              "Lightweight", "Welterweight", "Middleweight", "Light Heavyweight",
              "Heavyweight")

# ---- Plot 1: the weight classes ----------------------------------------------------
p1 <- ath |>
  filter(!is.na(weight_class)) |>
  count(weight_class, status) |>
  mutate(total = sum(n), .by = weight_class) |>
  mutate(weight_class = fct_reorder(weight_class, total)) |>
  ggplot(aes(n, weight_class, fill = status)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = c(Active = gold, `Not Fighting` = steel,
                               Retired = red), na.value = "grey55", name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Every UFC athlete on record",
    subtitle = "Fighters per weight class and current status",
    x = "Athletes", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot1.png", p1, width = 9.4, height = 5.8, dpi = 300, bg = night)

# ---- Plot 2: striking output against defence -----------------------------------------
p2_dat <- ath |>
  filter(!is.na(sig_str_landed), !is.na(sig_str_defense), sig_str_landed > 0,
         fights >= 3, !is.na(weight_class))

p2_lab <- bind_rows(slice_max(p2_dat, sig_str_landed, n = 6, with_ties = FALSE),
                    slice_max(p2_dat, sig_str_defense, n = 5, with_ties = FALSE))

p2 <- ggplot(p2_dat, aes(sig_str_landed, sig_str_defense)) +
  geom_point(aes(colour = win_rate, size = fights), alpha = 0.8) +
  geom_text_repel(data = p2_lab, aes(label = name), size = 2.9, colour = "grey88",
                  bg.color = night, bg.r = 0.14, box.padding = 0.55, force = 6,
                  seed = 3, max.overlaps = Inf, segment.colour = "grey55") +
  scale_colour_viridis_c(option = "inferno", direction = -1, end = 0.92,
                         labels = percent, guide = cbar("Career win rate")) +
  scale_size_area(max_size = 7, name = "Recorded fights") +
  scale_y_continuous(labels = percent) +
  labs(
    title    = "Strikes landed against strikes avoided",
    subtitle = "Significant strikes landed per minute and significant-strike defence",
    x = "Significant strikes landed per minute", y = "Significant strike defence",
    caption = src
  ) +
  theme_tt(dark = TRUE)

ggsave("plot2.png", p2, width = 9.6, height = 6.4, dpi = 300, bg = night)

# ---- Plot 3: the body of a fighter -----------------------------------------------------
p3_dat <- ath |>
  filter(!is.na(weight_class), height > 55, reach > 55, weight > 90) |>
  mutate(weight_class = factor(weight_class, wc_order)) |>
  filter(!is.na(weight_class))

p3 <- ggplot(p3_dat, aes(height, reach)) +
  geom_abline(slope = 1, colour = "grey45", linetype = "22") +
  geom_point(aes(colour = weight_class), size = 1.8, alpha = 0.7) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey85", se = FALSE,
              linewidth = 0.9) +
  scale_colour_viridis_d(option = "turbo", end = 0.94, name = NULL) +
  guides(colour = guide_legend(nrow = 3, override.aes = list(size = 3))) +
  labs(
    title    = "Height against reach",
    subtitle = "Inches; above the dashed line a fighter out-reaches their height",
    x = "Height (in)", y = "Reach (in)", caption = src
  ) +
  theme_tt(dark = TRUE)

ggsave("plot3.png", p3, width = 9.4, height = 6.2, dpi = 300, bg = night)

# ---- Plot 4: the fighting styles ---------------------------------------------------------
p4_dat <- ath |>
  filter(!is.na(fighting_style), fights >= 3) |>
  summarise(n = n(), win = mean(win_rate), td = mean(takedown_avg, na.rm = TRUE),
            .by = fighting_style) |>
  filter(n >= 8) |>
  mutate(fighting_style = fct_reorder(fighting_style, win))

p4 <- ggplot(p4_dat, aes(win, fighting_style)) +
  geom_segment(aes(x = min(win), xend = win, yend = fighting_style),
               colour = "grey32", linewidth = 0.9) +
  geom_point(aes(size = n, colour = td)) +
  scale_colour_viridis_c(option = "mako", direction = -1,
                         guide = cbar("Takedowns per 15 minutes")) +
  scale_size_area(max_size = 8, name = "Fighters") +
  scale_x_continuous(labels = percent, expand = expansion(c(0.02, 0.07))) +
  labs(
    title    = "Which style wins",
    subtitle = "Mean career win rate by self-described fighting style",
    x = "Mean win rate", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot4.png", p4, width = 9.2, height = 5.8, dpi = 300, bg = night)

# ---- Plot 5: where the fighters come from --------------------------------------------------
p5_dat <- ath |>
  filter(!is.na(place_of_birth)) |>
  mutate(country = str_squish(str_extract(place_of_birth, "[^,]+$"))) |>
  count(country) |>
  slice_max(n, n = 24, with_ties = FALSE) |>
  mutate(country = fct_reorder(str_trunc(country, 26), n))

p5 <- ggplot(p5_dat, aes(n, country, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#7A3A3A", red, gold), guide = "none") +
  scale_x_log10(labels = comma, expand = expansion(c(0.02, 0.05))) +
  labs(
    title    = "Where UFC fighters were born",
    subtitle = "Athletes per country of birth, log scale",
    x = "Athletes", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot5.png", p5, width = 8.8, height = 6.8, dpi = 300, bg = night)
