# TidyTuesday 2025-05-27 -- D&D Monsters (2024 rules)
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-05-27
# 330 monsters from the 2024 Dungeons & Dragons Monster Manual.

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
src   <- "Source: TidyTuesday 2025-05-27 - D&D System Reference Document 5.2.1"
night <- "#14161C"

mon <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-05-27/monsters.csv",
  show_col_types = FALSE
) |>
  mutate(size = factor(size, c("Tiny", "Small", "Medium or Small", "Medium",
                               "Medium or Large", "Large", "Huge", "Gargantuan")))

# ---- Plot 1: challenge rating against hit points --------------------------------
p1_lab <- bind_rows(slice_max(mon, hp_number, n = 8, with_ties = FALSE),
                    slice_max(mon, cr, n = 5, with_ties = FALSE)) |>
  distinct(name, .keep_all = TRUE)

p1 <- ggplot(mon, aes(cr, hp_number)) +
  geom_point(aes(colour = type, size = ac), alpha = 0.8) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey75", se = FALSE,
              linewidth = 0.8) +
  geom_text_repel(data = p1_lab, aes(label = name), size = 3, colour = "grey88",
                  bg.color = night, bg.r = 0.14, box.padding = 0.55, force = 6,
                  seed = 3, max.overlaps = Inf, segment.colour = "grey55") +
  scale_colour_viridis_d(option = "turbo", end = 0.94, name = NULL) +
  scale_size_area(max_size = 5, name = "Armour class") +
  scale_y_log10(labels = comma) +
  guides(colour = guide_legend(nrow = 3, override.aes = list(size = 3))) +
  labs(
    title    = "Challenge rating against hit points",
    subtitle = "Every monster in the 2024 Monster Manual, log hit points",
    x = "Challenge rating", y = "Hit points", caption = src
  ) +
  theme_tt(dark = TRUE)

ggsave("plot1.png", p1, width = 9.6, height = 6.8, dpi = 300, bg = night)

# ---- Plot 2: the six ability scores ---------------------------------------------
p2_dat <- mon |>
  select(name, type, str:cha) |>
  pivot_longer(str:cha, names_to = "ability", values_to = "score") |>
  mutate(ability = factor(str_to_upper(ability),
                          c("STR", "DEX", "CON", "INT", "WIS", "CHA"))) |>
  summarise(score = mean(score), .by = c(type, ability)) |>
  mutate(type = fct_reorder(type, score, sum))

p2 <- ggplot(p2_dat, aes(ability, type, fill = score)) +
  geom_tile(colour = night, linewidth = 0.7) +
  geom_text(aes(label = round(score), colour = score > 16), size = 3,
            show.legend = FALSE) +
  scale_fill_viridis_c(option = "inferno", guide = cbar("Mean ability score")) +
  scale_colour_manual(values = c(`TRUE` = "grey12", `FALSE` = "grey92")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "The ability profile of each creature type",
    subtitle = "Mean ability score by monster type",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none", dark = TRUE)

ggsave("plot2.png", p2, width = 8.6, height = 6.4, dpi = 300, bg = night)

# ---- Plot 3: size and danger ----------------------------------------------------
p3 <- mon |>
  filter(!is.na(size)) |>
  ggplot(aes(cr, size, fill = size)) +
  geom_violin(colour = NA, alpha = 0.5, scale = "width") +
  geom_jitter(height = 0.14, size = 1.5, alpha = 0.6, colour = "grey85") +
  stat_summary(fun = median, geom = "point", colour = "white", size = 2.4) +
  scale_fill_viridis_d(option = "plasma", end = 0.92, guide = "none") +
  labs(
    title    = "Bigger monsters are more dangerous",
    subtitle = "Challenge rating by size category; white dots are medians",
    x = "Challenge rating", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot3.png", p3, width = 9.2, height = 5.6, dpi = 300, bg = night)

# ---- Plot 4: the alignment chart -------------------------------------------------
p4_dat <- mon |>
  count(type, alignment) |>
  mutate(total = sum(n), .by = type) |>
  mutate(type = fct_reorder(type, total),
         alignment = fct_reorder(alignment, n, sum))

p4 <- ggplot(p4_dat, aes(n, type, fill = alignment)) +
  geom_col(width = 0.74) +
  scale_fill_viridis_d(option = "turbo", end = 0.94, name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 3)) +
  labs(
    title    = "Alignment by creature type",
    subtitle = "Monsters of each type and moral alignment",
    x = "Monsters", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot4.png", p4, width = 9.6, height = 6.4, dpi = 300, bg = night)

# ---- Plot 5: armour, speed and menace --------------------------------------------
p5_dat <- mon |> filter(!is.na(speed_base_number))

p5 <- ggplot(p5_dat, aes(speed_base_number, ac)) +
  geom_count(aes(colour = after_stat(n)), alpha = 0.9) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "#F7B32B", se = FALSE,
              linewidth = 0.9) +
  scale_colour_viridis_c(option = "mako", direction = -1,
                         guide = cbar("Monsters at this point")) +
  scale_size_area(max_size = 9, guide = "none") +
  scale_x_continuous(labels = label_number(suffix = " ft")) +
  labs(
    title    = "Walking speed against armour class",
    subtitle = "Base speed in feet per round",
    x = "Base walking speed", y = "Armour class", caption = src
  ) +
  theme_tt(dark = TRUE)

ggsave("plot5.png", p5, width = 9, height = 5.8, dpi = 300, bg = night)
