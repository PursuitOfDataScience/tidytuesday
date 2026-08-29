# TidyTuesday 2024-12-17 -- D&D Spells (2024 rules)
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-12-17
# 314 spells from the 2024 Dungeons & Dragons Player's Handbook.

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
src   <- "Source: TidyTuesday 2024-12-17 - D&D Free Rules (2024), System Reference Document"
night <- "#14161C"
spal  <- c(abjuration = "#4EA5D9", conjuration = "#F7B32B", divination = "#A0E8AF",
           enchantment = "#E4A0F7", evocation = "#E4572E", illusion = "#8367C7",
           necromancy = "#7A9E7E", transmutation = "#F2545B")

spells <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-12-17/spells.csv",
  show_col_types = FALSE
)

classes <- c("bard", "cleric", "druid", "paladin", "ranger", "sorcerer",
             "warlock", "wizard")

# ---- Plot 1: the spell list by level and school ------------------------------
p1 <- spells |>
  count(level, school) |>
  ggplot(aes(factor(level), n, fill = school)) +
  geom_col(width = 0.78) +
  scale_fill_manual(values = spal, name = NULL,
                    labels = function(x) str_to_sentence(x)) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Every spell, by level and school of magic",
    subtitle = "Level 0 is a cantrip",
    x = "Spell level", y = "Spells", caption = src
  ) +
  theme_tt(grid = "y", dark = TRUE)

ggsave("plot1.png", p1, width = 9.2, height = 5.6, dpi = 300, bg = night)

# ---- Plot 2: which class gets which spells -----------------------------------
p2_dat <- spells |>
  select(name, level, all_of(classes)) |>
  pivot_longer(all_of(classes), names_to = "class", values_to = "has") |>
  filter(has) |>
  count(class, level) |>
  mutate(total = sum(n), .by = class) |>
  mutate(class = fct_reorder(str_to_sentence(class), total))

p2 <- ggplot(p2_dat, aes(n, class, fill = factor(level))) +
  geom_col(width = 0.72) +
  scale_fill_viridis_d(option = "plasma", end = 0.92, name = "Spell level") +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "How big is each class's spell list?",
    subtitle = "Spells available to each class, split by level",
    x = "Spells", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot2.png", p2, width = 9.4, height = 5.4, dpi = 300, bg = night)

# ---- Plot 3: the overlap between class lists ---------------------------------
long <- spells |>
  select(name, all_of(classes)) |>
  pivot_longer(-name, names_to = "class", values_to = "has") |>
  filter(has)

p3_dat <- long |>
  inner_join(long, by = "name", relationship = "many-to-many") |>
  count(a = class.x, b = class.y) |>
  mutate(across(c(a, b), \(x) factor(str_to_sentence(x),
                                     str_to_sentence(classes))))

p3 <- ggplot(p3_dat, aes(a, fct_rev(b), fill = n)) +
  geom_tile(colour = night, linewidth = 0.9) +
  geom_text(aes(label = n, colour = n > 90), size = 3.1, show.legend = FALSE) +
  scale_fill_viridis_c(option = "magma", guide = cbar("Spells on both lists")) +
  scale_colour_manual(values = c(`TRUE` = "grey12", `FALSE` = "grey88")) +
  scale_x_discrete(expand = c(0, 0), position = "top") +
  scale_y_discrete(expand = c(0, 0)) +
  coord_equal() +
  labs(
    title    = "Which classes share a spell book",
    subtitle = "Spells appearing on both class lists; the diagonal is each list's size",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none", dark = TRUE)

ggsave("plot3.png", p3, width = 8.4, height = 8.4, dpi = 300, bg = night)

# ---- Plot 4: what casting a spell costs --------------------------------------
p4_dat <- spells |>
  select(level, verbal_component, somatic_component, material_component,
         concentration, ritual) |>
  pivot_longer(-level, names_to = "req", values_to = "needed") |>
  summarise(share = mean(needed), .by = c(level, req)) |>
  mutate(req = factor(req,
    c("verbal_component", "somatic_component", "material_component",
      "concentration", "ritual"),
    c("Verbal", "Somatic", "Material", "Concentration", "Ritual")))

p4 <- ggplot(p4_dat, aes(level, share, colour = req)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.2) +
  scale_colour_manual(values = c("#4EA5D9", "#F7B32B", "#E4572E", "#8367C7",
                                 "#A0E8AF"), name = NULL) +
  scale_x_continuous(breaks = 0:9) +
  scale_y_continuous(labels = percent, limits = c(0, 1)) +
  guides(colour = guide_legend(nrow = 1)) +
  labs(
    title    = "What a spell demands, level by level",
    subtitle = "Share of spells at each level with each requirement",
    x = "Spell level", y = "Share of spells", caption = src
  ) +
  theme_tt(grid = "y", dark = TRUE)

ggsave("plot4.png", p4, width = 9.2, height = 5.4, dpi = 300, bg = night)

# ---- Plot 5: range and duration ------------------------------------------------
p5_dat <- spells |>
  mutate(feet = if_else(range_type == "feet",
                        as.numeric(str_extract(range, "\\d+")), NA_real_),
         dur = case_when(
           duration == "Instantaneous" ~ "Instantaneous",
           str_detect(duration, "Concentration") ~ "Concentration",
           str_detect(duration, "Until dispelled") ~ "Until dispelled",
           TRUE ~ "Fixed duration")) |>
  filter(!is.na(feet))

p5 <- ggplot(p5_dat, aes(factor(level), feet, colour = dur)) +
  geom_jitter(width = 0.2, height = 0, size = 2.6, alpha = 0.85) +
  scale_colour_manual(values = c(Instantaneous = "#E4572E",
                                 Concentration = "#4EA5D9",
                                 `Fixed duration` = "#F7B32B",
                                 `Until dispelled` = "#A0E8AF"), name = NULL) +
  scale_y_log10(labels = comma) +
  guides(colour = guide_legend(nrow = 1)) +
  labs(
    title    = "How far a spell reaches",
    subtitle = "Range in feet for the 174 spells measured that way, log scale",
    x = "Spell level", y = "Range (feet)", caption = src
  ) +
  theme_tt(grid = "y", dark = TRUE)

ggsave("plot5.png", p5, width = 9.2, height = 5.8, dpi = 300, bg = night)
