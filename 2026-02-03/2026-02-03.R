# TidyTuesday 2026-02-03 -- Edible Plants
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-02-03
# 140 edible garden plants with their growing requirements.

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

src <- "Source: TidyTuesday 2026-02-03 - edible plants growing guide"
leaf <- "#4F772D"; soil <- "#7F5539"; sun <- "#E9A03C"; water <- "#3E7CB1"

plants <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-02-03/edible_plants.csv",
  show_col_types = FALSE
) |>
  mutate(across(c(sunlight, water, nutrients, temperature_class),
                \(x) str_to_sentence(str_squish(x))),
         temperature_class = recode(temperature_class, `Very hard` = "Very hardy"),
         ph_mid = (preferred_ph_lower + preferred_ph_upper) / 2)

# ---- Plot 1: the acidity each crop wants ---------------------------------------------
p1_dat <- plants |>
  mutate(common_name = fct_reorder(str_trunc(common_name, 26), ph_mid)) |>
  filter(common_name %in% c(head(unique(common_name[order(-ph_mid)]), 20),
                            head(unique(common_name[order( ph_mid)]), 20)))

p1 <- ggplot(p1_dat, aes(y = common_name)) +
  geom_segment(aes(x = preferred_ph_lower, xend = preferred_ph_upper,
                   yend = common_name, colour = ph_mid), linewidth = 2.4,
               lineend = "round") +
  scale_colour_gradientn(colours = c("#C1436A", sun, leaf, water),
                         guide = cbar("Midpoint of the preferred pH range")) +
  scale_x_continuous(breaks = seq(4.5, 8.5, 0.5)) +
  labs(
    title    = "The soil each crop prefers",
    subtitle = "Preferred pH range; the twenty most acid-loving and twenty most alkaline-loving",
    x = "Soil pH", y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(size = rel(0.72)))

ggsave("plot1.png", p1, width = 9.4, height = 7.4, dpi = 300, bg = "white")

# ---- Plot 2: sun, water and hardiness ---------------------------------------------------
p2_dat <- plants |>
  filter(!is.na(sunlight), !is.na(water)) |>
  mutate(sunlight = fct_lump_n(sunlight, 3, other_level = "Other", ties.method = "first"),
         water = factor(water, c("Very low", "Low", "Medium", "High",
                                 "Very high"))) |>
  filter(!is.na(water)) |>
  count(sunlight, water)

p2 <- ggplot(p2_dat, aes(water, fct_rev(sunlight), fill = n)) +
  geom_tile(colour = "white", linewidth = 0.9) +
  geom_text(aes(label = n, colour = n > 30), size = 3.6, show.legend = FALSE) +
  scale_fill_viridis_c(option = "viridis", direction = -1, guide = cbar("Crops")) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey20")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0), labels = function(x) str_wrap(x, 18)) +
  labs(
    title    = "Sun and water requirements",
    subtitle = "Number of crops in each combination",
    x = "Water need", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot2.png", p2, width = 9, height = 5, dpi = 300, bg = "white")

# ---- Plot 3: the cultivation groups ------------------------------------------------------
p3_dat <- plants |>
  count(cultivation, temperature_class) |>
  mutate(total = sum(n), .by = cultivation) |>
  mutate(cultivation = fct_reorder(cultivation, total),
         temperature_class = factor(temperature_class,
           c("Very hardy", "Hardy", "Half hardy", "Tender", "Very tender")))

p3 <- ggplot(p3_dat, aes(n, cultivation, fill = temperature_class)) +
  geom_col(width = 0.72) +
  scale_fill_viridis_d(option = "mako", direction = -1, end = 0.9, name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Crop groups and how hardy they are",
    subtitle = "Crops per cultivation group",
    x = "Crops", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.6, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 4: germination speed against harvest time -------------------------------------
p4_dat <- plants |>
  mutate(germ = suppressWarnings(as.numeric(str_extract(days_germination, "^\\d+"))),
         harvest = suppressWarnings(as.numeric(str_extract(days_harvest, "^\\d+")))) |>
  filter(!is.na(germ), !is.na(harvest))
p4_lab <- p4_dat |>
  filter(rank(-germ,    ties.method = "first") <= 4 |
         rank(-harvest, ties.method = "first") <= 5 |
         rank( harvest, ties.method = "first") <= 4)

p4 <- ggplot(p4_dat, aes(germ, harvest)) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey35", fill = "grey88",
              linewidth = 0.8) +
  geom_point(aes(colour = cultivation), size = 3, alpha = 0.85) +
  geom_text_repel(data = p4_lab, aes(label = str_trunc(common_name, 32)),
                  size = 3.1, colour = "grey20", bg.color = "white", bg.r = 0.14,
                  box.padding = 0.6, force = 12, seed = 3, max.overlaps = Inf,
                  min.segment.length = 0.1, segment.colour = "grey65") +
  scale_colour_viridis_d(option = "turbo", end = 0.92, name = NULL) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "From seed to plate",
    subtitle = "Days to germinate against days to harvest;\nonly the slowest and quickest crops are named",
    x = "Days to germination", y = "Days to harvest", caption = src
  )

ggsave("plot4.png", p4, width = 9.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 5: the hungriest crops -----------------------------------------------------------
p5_dat <- plants |>
  filter(!is.na(nutrients)) |>
  mutate(nutrients = fct_lump_n(nutrients, 3, other_level = "Other", ties.method = "first")) |>
  count(cultivation, nutrients) |>
  mutate(share = n / sum(n), total = sum(n), .by = cultivation) |>
  filter(total >= 4) |>
  mutate(cultivation = fct_reorder(cultivation,
                                   share * (nutrients == "High"), sum))

p5 <- ggplot(p5_dat, aes(share, cultivation, fill = nutrients)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = c(High = soil, Medium = sun, Low = leaf,
                               Other = "grey72"), name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  labs(
    title    = "Which crops need feeding",
    subtitle = "Share of each group's crops by nutrient requirement",
    x = "Share of crops in the group", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot5.png", p5, width = 9.2, height = 5.4, dpi = 300, bg = "white")
