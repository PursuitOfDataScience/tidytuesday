# TidyTuesday 2025-03-18 -- Palm Trees
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-03-18
# PalmTraits 1.0: 2,557 palm species with growth form, size and fruit traits.

library(tidyverse)
library(scales)
library(ggrepel)
library(ggridges)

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

src <- "Source: TidyTuesday 2025-03-18 - PalmTraits 1.0 via {palmtrees} (Emil Hvitfeldt)"
frond <- "#3E6B48"; trunk <- "#8B5E34"; fruit <- "#C1436A"; sand <- "#E9C46A"
spal <- c(Arecoideae = "#3E6B48", Calamoideae = "#8B5E34",
          Coryphoideae = "#E9C46A", Ceroxyloideae = "#3E7CB1",
          Nypoideae = "#C1436A")

palms <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-03-18/palmtrees.csv",
  show_col_types = FALSE
) |>
  mutate(palm_subfamily = factor(palm_subfamily, names(spal)))

# ---- Plot 1: how tall a palm grows --------------------------------------------
p1_dat <- palms |>
  filter(!is.na(max_stem_height_m), max_stem_height_m > 0,
         !is.na(max_stem_dia_cm), max_stem_dia_cm > 0)

p1_lab <- slice_max(p1_dat, max_stem_height_m, n = 8, with_ties = FALSE)

p1 <- ggplot(p1_dat, aes(max_stem_height_m, max_stem_dia_cm)) +
  geom_point(aes(colour = palm_subfamily), size = 2, alpha = 0.7) +
  geom_text_repel(data = p1_lab, aes(label = spec_name), size = 2.9,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 6, seed = 3, max.overlaps = Inf,
                  segment.colour = "grey65", fontface = "italic") +
  scale_colour_manual(values = spal, name = NULL) +
  scale_x_log10(labels = label_number(suffix = " m")) +
  scale_y_log10(labels = label_number(suffix = " cm")) +
  guides(colour = guide_legend(nrow = 2, override.aes = list(size = 3))) +
  labs(
    title    = "How tall and how thick a palm grows",
    subtitle = "Maximum stem height against maximum stem diameter, both log scales",
    x = "Maximum stem height", y = "Maximum stem diameter", caption = src
  )

ggsave("plot1.png", p1, width = 9.4, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 2: the growth forms ---------------------------------------------------
p2_dat <- palms |>
  select(climbing, acaulescent, erect, stem_armed, leaves_armed,
         understorey_canopy) |>
  pivot_longer(everything(), names_to = "trait", values_to = "value") |>
  filter(!is.na(value)) |>
  mutate(trait = factor(trait,
    c("climbing", "acaulescent", "erect", "stem_armed", "leaves_armed",
      "understorey_canopy"),
    c("Climbing", "Acaulescent", "Erect", "Armed stem", "Armed leaves",
      "Canopy dweller")),
    state = case_when(value == "both"          ~ "Both",
                      str_starts(value, "non-") ~ "No",
                      value == "understorey"    ~ "No",
                      TRUE                      ~ "Yes"),
    state = factor(state, c("Yes", "Both", "No"))) |>
  count(trait, state) |>
  mutate(share = n / sum(n), .by = trait)

p2 <- ggplot(p2_dat, aes(share, fct_rev(trait), fill = state)) +
  geom_col(width = 0.72, colour = "white", linewidth = 0.3,
           position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = if_else(share >= 0.1, percent(share, accuracy = 1), "")),
            position = position_stack(vjust = 0.5, reverse = TRUE),
            size = 3, colour = "white", fontface = "bold") +
  scale_fill_viridis_d(option = "viridis", end = 0.85, name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "The habits of a palm",
    subtitle = "Share of species carrying each trait, where recorded",
    x = "Share of species", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot2.png", p2, width = 9.6, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 3: the biggest genera --------------------------------------------------
p3_dat <- palms |>
  count(acc_genus, palm_subfamily) |>
  slice_max(n, n = 22, with_ties = FALSE) |>
  mutate(acc_genus = fct_reorder(acc_genus, n))

p3 <- ggplot(p3_dat, aes(n, acc_genus, fill = palm_subfamily)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = spal, name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "The largest palm genera",
    subtitle = "Species per genus in PalmTraits",
    x = "Species", y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(face = "italic"))

ggsave("plot3.png", p3, width = 9, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 4: fruit size and shape ------------------------------------------------
p4_dat <- palms |>
  filter(!is.na(average_fruit_length_cm), !is.na(fruit_shape)) |>
  add_count(fruit_shape) |>
  filter(n >= 20) |>
  mutate(fruit_shape = fct_reorder(fruit_shape, average_fruit_length_cm, median))

p4 <- ggplot(p4_dat, aes(average_fruit_length_cm, fruit_shape, fill = after_stat(x))) +
  geom_density_ridges_gradient(scale = 1.5, colour = "white", linewidth = 0.4,
                               rel_min_height = 0.01) +
  scale_fill_viridis_c(option = "rocket", direction = -1, trans = "log10",
                       guide = cbar("Average fruit length (cm)")) +
  scale_x_log10(breaks = c(0.5, 1, 2, 5, 10, 30)) +
  labs(
    title    = "How big is a palm fruit?",
    subtitle = "Average fruit length by shape, log scale",
    x = "Average fruit length (cm)", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: the colours of palm fruit -------------------------------------------
p5_dat <- palms |>
  filter(!is.na(main_fruit_colors), !is.na(conspicuousness)) |>
  separate_longer_delim(main_fruit_colors, "; ") |>
  mutate(colour = str_squish(main_fruit_colors)) |>
  count(colour, conspicuousness) |>
  mutate(total = sum(n), .by = colour) |>
  filter(colour %in% head(unique(colour[order(-total)]), 14)) |>
  mutate(colour = fct_reorder(colour, total))

p5 <- ggplot(p5_dat, aes(n, colour, fill = conspicuousness)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = c(conspicuous = fruit, cryptic = "grey65"),
                    name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  labs(
    title    = "The colours palm fruit come in",
    subtitle = "Species listing each main fruit colour, split by whether the fruit is conspicuous",
    x = "Species", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.4, height = 5.6, dpi = 300, bg = "white")
