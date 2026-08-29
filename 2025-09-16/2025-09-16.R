# TidyTuesday 2025-09-16 -- Allrecipes Recipes
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-09-16
# 14,426 Allrecipes recipes, plus 2,218 tagged by national cuisine.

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

src  <- "Source: TidyTuesday 2025-09-16 - Allrecipes (Tanya Shapiro)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-09-16/"
pan <- "#8C4A2F"; herb <- "#4F772D"; spice <- "#E9A03C"; wine <- "#A4243B"

recipes  <- read_csv(paste0(base, "all_recipes.csv"), show_col_types = FALSE)
cuisines <- read_csv(paste0(base, "cuisines.csv"),    show_col_types = FALSE)

# ---- Plot 1: how long a recipe takes ---------------------------------------------
p1_dat <- recipes |>
  filter(total_time > 0, total_time <= 720) |>
  mutate(kind = case_when(total_time <= 30 ~ "Half an hour or less",
                          total_time <= 60 ~ "Up to an hour",
                          total_time <= 180 ~ "One to three hours",
                          TRUE ~ "More than three hours"),
         kind = factor(kind, c("Half an hour or less", "Up to an hour",
                               "One to three hours", "More than three hours")))

p1 <- ggplot(p1_dat, aes(total_time, fill = kind)) +
  geom_histogram(binwidth = 10, boundary = 0, colour = "white", linewidth = 0.15) +
  scale_fill_manual(values = c(herb, spice, pan, wine), name = NULL) +
  scale_x_continuous(breaks = seq(0, 720, 120),
                     labels = function(x) paste0(x %/% 60, "h")) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "How long an Allrecipes recipe takes",
    subtitle = "Total time from prep to plate, capped at twelve hours",
    x = "Total time", y = "Recipes", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.4, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 2: the macronutrient triangle ---------------------------------------------
p2_dat <- recipes |>
  filter(!is.na(calories), !is.na(fat), !is.na(carbs), !is.na(protein),
         calories > 20, calories < 3000, carbs > 0, protein > 0)

p2 <- ggplot(p2_dat, aes(carbs, protein)) +
  geom_hex(bins = 42) +
  geom_smooth(method = "gam", formula = y ~ s(x, bs = "cs"), colour = wine,
              linewidth = 1, se = FALSE) +
  scale_fill_viridis_c(option = "rocket", direction = -1, trans = "log10",
                       labels = comma, guide = cbar("Recipes per cell")) +
  scale_x_log10() +
  scale_y_log10() +
  labs(
    title    = "Carbohydrate against protein",
    subtitle = "Grams per serving, both axes log",
    x = "Carbohydrate (g)", y = "Protein (g)", caption = src
  )

ggsave("plot2.png", p2, width = 9.2, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 3: the cuisines of the site ------------------------------------------------
p3_dat <- cuisines |>
  summarise(recipes = n(), calories = median(calories, na.rm = TRUE),
            rating = mean(avg_rating, na.rm = TRUE), .by = country) |>
  slice_max(recipes, n = 26, with_ties = FALSE) |>
  mutate(country = fct_reorder(str_trunc(country, 30), calories))

p3 <- ggplot(p3_dat, aes(calories, country)) +
  geom_segment(aes(x = min(calories), xend = calories, yend = country),
               colour = "grey85", linewidth = 0.9) +
  geom_point(aes(size = recipes, colour = rating)) +
  scale_colour_viridis_c(option = "viridis", direction = -1,
                         guide = cbar("Mean rating")) +
  scale_size_area(max_size = 6, name = "Recipes") +
  scale_x_continuous(labels = comma, expand = expansion(c(0.01, 0.06))) +
  labs(
    title    = "Calories per serving by cuisine",
    subtitle = "Median calories in each national collection",
    x = "Median calories per serving", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.2, height = 8.6, dpi = 300, bg = "white")

# ---- Plot 4: are slow recipes better? -------------------------------------------------
p4_dat <- recipes |>
  filter(!is.na(avg_rating), total_time > 0, total_time <= 600,
         !is.na(total_ratings), total_ratings >= 5) |>
  mutate(band = cut(total_time, c(0, 20, 30, 45, 60, 90, 150, 600),
                    labels = c("<20 min", "20-30", "30-45", "45-60", "60-90",
                               "90-150", "150 min+")))

p4 <- ggplot(p4_dat, aes(avg_rating, fct_rev(band), fill = after_stat(x))) +
  geom_density_ridges_gradient(scale = 1.6, colour = "white", linewidth = 0.35,
                               rel_min_height = 0.01, bandwidth = 0.12) +
  scale_fill_viridis_c(option = "inferno", direction = -1, end = 0.92,
                       guide = cbar("Average rating")) +
  scale_x_continuous(limits = c(1, 5.2), breaks = 1:5) +
  labs(
    title    = "Cooking time barely moves the rating",
    subtitle = "Distribution of average rating by total cooking time",
    x = "Average rating", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9, height = 6, dpi = 300, bg = "white")

# ---- Plot 5: the most prolific cooks --------------------------------------------------
p5_dat <- recipes |>
  filter(author != "Allrecipes Member") |>
  summarise(recipes = n(), rating = mean(avg_rating, na.rm = TRUE),
            .by = author) |>
  slice_max(recipes, n = 22, with_ties = FALSE) |>
  mutate(author = fct_reorder(str_trunc(author, 28), recipes))

p5 <- ggplot(p5_dat, aes(recipes, author, fill = rating)) +
  geom_col(width = 0.72) +
  scale_fill_viridis_c(option = "magma", direction = -1, end = 0.9,
                       guide = cbar("Mean recipe rating")) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Who writes the recipes",
    subtitle = "Recipes published per author",
    x = "Recipes", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9, height = 6.4, dpi = 300, bg = "white")
