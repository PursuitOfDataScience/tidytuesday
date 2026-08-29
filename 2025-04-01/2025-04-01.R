# TidyTuesday 2025-04-01 -- Pokemon
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-04-01
# 949 Pokemon with types, base stats and physical measurements.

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

src <- "Source: TidyTuesday 2025-04-01 - {pokemon} package (Frank Hull)"

poke <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-04-01/pokemon_df.csv",
  show_col_types = FALSE
) |>
  mutate(total = hp + attack + defense + special_attack + special_defense + speed)

# The dataset ships the canonical type colours; use them.
tpal <- poke |> distinct(type_1, color_1) |> deframe()

# ---- Plot 1: the eighteen types ------------------------------------------------
p1_dat <- poke |>
  count(type_1) |>
  mutate(type_1 = fct_reorder(type_1, n))

p1 <- ggplot(p1_dat, aes(n, type_1, fill = type_1)) +
  geom_col(width = 0.74) +
  geom_text(aes(label = n), hjust = -0.3, size = 3.2, colour = "grey35") +
  scale_fill_manual(values = tpal, guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.1))) +
  labs(
    title    = "How many Pokemon of each primary type",
    subtitle = "Bars use each type's canonical colour",
    x = "Pokemon", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 8.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 2: which types pair up -------------------------------------------------
p2_dat <- poke |>
  filter(!is.na(type_2)) |>
  count(type_1, type_2) |>
  complete(type_1, type_2, fill = list(n = 0)) |>
  mutate(type_1 = factor(type_1, sort(unique(type_1))),
         type_2 = factor(type_2, sort(unique(type_2))))

p2 <- ggplot(p2_dat, aes(type_2, fct_rev(type_1), fill = n)) +
  geom_tile(colour = "white", linewidth = 0.7) +
  scale_fill_viridis_c(option = "mako", direction = -1,
                       guide = cbar("Pokemon with this pairing")) +
  scale_x_discrete(expand = c(0, 0), position = "top") +
  scale_y_discrete(expand = c(0, 0)) +
  coord_equal() +
  labs(
    title    = "Which type pairs actually exist",
    subtitle = "Primary type down the side, secondary type across the top",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text.x = element_text(angle = 45, hjust = 0))

ggsave("plot2.png", p2, width = 8.6, height = 9.4, dpi = 300, bg = "white")

# ---- Plot 3: the stat profile of each type ---------------------------------------
p3_dat <- poke |>
  select(pokemon, type_1, hp:speed) |>
  pivot_longer(hp:speed, names_to = "stat", values_to = "value") |>
  summarise(value = mean(value), .by = c(type_1, stat)) |>
  mutate(stat = factor(stat, c("hp", "attack", "defense", "special_attack",
                               "special_defense", "speed"),
                       c("HP", "Attack", "Defence", "Sp. attack", "Sp. defence",
                         "Speed")),
         type_1 = fct_reorder(type_1, value, sum))

p3 <- ggplot(p3_dat, aes(stat, type_1, fill = value)) +
  geom_tile(colour = "white", linewidth = 0.7) +
  geom_text(aes(label = round(value), colour = value > 85), size = 3,
            show.legend = FALSE) +
  scale_fill_viridis_c(option = "inferno", direction = -1,
                       guide = cbar("Mean base stat")) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey20")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "What each type is good at",
    subtitle = "Mean base stat by primary type",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot3.png", p3, width = 8.6, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 4: size and weight ------------------------------------------------------
p4_lab <- bind_rows(slice_max(poke, weight, n = 6, with_ties = FALSE),
                    slice_max(poke, height, n = 4, with_ties = FALSE),
                    slice_min(poke, weight, n = 3, with_ties = FALSE)) |>
  distinct(id, .keep_all = TRUE)

p4 <- ggplot(poke, aes(height, weight)) +
  geom_point(aes(colour = type_1, size = total), alpha = 0.8) +
  geom_text_repel(data = p4_lab, aes(label = str_to_title(pokemon)), size = 3,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 6, seed = 3, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_colour_manual(values = tpal, guide = "none") +
  scale_size_area(max_size = 7, name = "Total base stats") +
  scale_x_log10() +
  scale_y_log10(labels = comma) +
  labs(
    title    = "Height against weight",
    subtitle = "Every Pokemon, coloured by primary type; both axes log",
    x = "Height (decimetres)", y = "Weight (hectograms)", caption = src
  )

ggsave("plot4.png", p4, width = 9.4, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 5: power creep across generations ---------------------------------------
p5_dat <- poke |> filter(!is.na(generation_id))

p5 <- ggplot(p5_dat, aes(factor(generation_id), total)) +
  geom_violin(aes(fill = factor(generation_id)), colour = NA, alpha = 0.5,
              scale = "width") +
  geom_boxplot(width = 0.16, outlier.shape = NA, fill = "white", linewidth = 0.4) +
  geom_text_repel(data = slice_max(p5_dat, total, n = 6, with_ties = FALSE),
                  aes(label = str_to_title(pokemon)), size = 3, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.5, force = 5,
                  seed = 4, max.overlaps = Inf, segment.colour = "grey65") +
  scale_fill_viridis_d(option = "turbo", end = 0.9, guide = "none") +
  labs(
    title    = "Base stat totals by generation",
    subtitle = "Sum of the six base stats for every Pokemon",
    x = "Generation", y = "Total base stats", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 9, height = 5.8, dpi = 300, bg = "white")
