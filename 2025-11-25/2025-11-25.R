# TidyTuesday 2025-11-25 -- Statistical Performance Indicators
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-11-25
# World Bank scores for national statistical systems, 217 countries, 2004-2023.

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

src <- "Source: TidyTuesday 2025-11-25 - World Bank Statistical Performance Indicators"
rpal <- c(`East Asia & Pacific` = "#E76F51", `Europe & Central Asia` = "#2A9D8F",
          `Latin America & Caribbean` = "#E9C46A",
          `Middle East & North Africa` = "#8367C7", `North America` = "#264653",
          `South Asia` = "#F4A261", `Sub-Saharan Africa` = "#457B9D")

spi <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-11-25/spi_indicators.csv",
  show_col_types = FALSE
) |>
  mutate(region = factor(region, names(rpal)),
         income = factor(income, c("High income", "Upper middle income",
                                   "Lower middle income", "Low income",
                                   "Not classified")))

# ---- Plot 1: statistical capacity by region ----------------------------------------
p1 <- spi |>
  filter(!is.na(overall_score)) |>
  summarise(score = median(overall_score), n = n(), .by = c(year, region)) |>
  filter(n >= 5) |>
  ggplot(aes(year, score, colour = region)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 1.6) +
  scale_colour_manual(values = rpal, name = NULL,
                      labels = function(x) str_trunc(x, 26)) +
  scale_x_continuous(breaks = seq(2004, 2023, 3)) +
  guides(colour = guide_legend(nrow = 3)) +
  labs(
    title    = "How well countries measure themselves",
    subtitle = "Median overall Statistical Performance score by region",
    x = NULL, y = "Overall SPI score (0-100)", caption = src
  )

ggsave("plot1.png", p1, width = 9.6, height = 6, dpi = 300, bg = "white")

# ---- Plot 2: the five pillars --------------------------------------------------------
p2_dat <- spi |>
  filter(year == max(year[!is.na(overall_score)])) |>
  select(region, income, data_use_score, data_services_score,
         data_products_score, data_sources_score, data_infrastructure_score) |>
  pivot_longer(-c(region, income), names_to = "pillar", values_to = "score") |>
  filter(!is.na(score), !is.na(region)) |>
  mutate(pillar = factor(pillar,
    c("data_use_score", "data_services_score", "data_products_score",
      "data_sources_score", "data_infrastructure_score"),
    c("Data use", "Data services", "Data products", "Data sources",
      "Data infrastructure")))

p2 <- ggplot(p2_dat, aes(score, fct_rev(pillar), fill = region)) +
  geom_boxplot(width = 0.62, outlier.shape = NA, alpha = 0.6, linewidth = 0.3,
               colour = "grey30", position = position_dodge(width = 0.72)) +
  scale_fill_manual(values = rpal, name = NULL,
                    labels = function(x) str_trunc(x, 26)) +
  guides(fill = guide_legend(nrow = 3)) +
  labs(
    title    = "The five pillars of statistical performance",
    subtitle = "Scores in the most recent year with overall scores",
    x = "Score (0-100)", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.8, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 3: income and capacity -------------------------------------------------------
p3_dat <- spi |>
  filter(!is.na(overall_score), income != "Not classified") |>
  slice_max(year, n = 1, by = country)

p3_lab <- bind_rows(slice_max(p3_dat, overall_score, n = 6, with_ties = FALSE),
                    slice_min(p3_dat, overall_score, n = 6, with_ties = FALSE))

p3 <- ggplot(p3_dat, aes(population, overall_score)) +
  geom_point(aes(colour = income, size = population), alpha = 0.8) +
  geom_text_repel(data = p3_lab, aes(label = str_trunc(country, 24)), size = 2.9,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 6, seed = 3, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_colour_viridis_d(option = "mako", direction = -1, end = 0.9, name = NULL) +
  scale_size_area(max_size = 8, guide = "none") +
  scale_x_log10(labels = label_number(scale_cut = cut_short_scale())) +
  guides(colour = guide_legend(nrow = 1)) +
  labs(
    title    = "Population against statistical capacity",
    subtitle = "Latest score for each country; population on a log scale",
    x = "Population", y = "Overall SPI score", caption = src
  )

ggsave("plot3.png", p3, width = 9.6, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 4: who improved most -----------------------------------------------------------
p4_dat <- spi |>
  filter(!is.na(overall_score)) |>
  summarise(first = overall_score[which.min(year)],
            last = overall_score[which.max(year)],
            y1 = min(year), y2 = max(year), .by = country) |>
  filter(y2 - y1 >= 5) |>
  mutate(change = last - first) |>
  slice_max(abs(change), n = 26, with_ties = FALSE) |>
  mutate(country = fct_reorder(str_trunc(country, 28), change))

p4 <- ggplot(p4_dat, aes(y = country)) +
  geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.4) +
  geom_segment(aes(x = 0, xend = change, yend = country, colour = change > 0),
               linewidth = 1.1) +
  geom_point(aes(x = change, colour = change > 0), size = 3.2) +
  scale_colour_manual(values = c(`TRUE` = "#2A9D8F", `FALSE` = "#A4243B"),
                      name = NULL, labels = c(`TRUE` = "Improved",
                                              `FALSE` = "Fell back")) +
  labs(
    title    = "Who improved their statistics, and who slipped",
    subtitle = "Change in overall SPI score between a country's first and last scored year",
    x = "Change in score", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9.2, height = 7.2, dpi = 300, bg = "white")

# ---- Plot 5: how complete the index is -----------------------------------------------
p5 <- spi |>
  summarise(across(ends_with("_score"), \(x) mean(!is.na(x))), .by = year) |>
  pivot_longer(-year, names_to = "measure", values_to = "coverage") |>
  mutate(measure = factor(measure,
    c("overall_score", "data_use_score", "data_services_score",
      "data_products_score", "data_sources_score", "data_infrastructure_score"),
    c("Overall", "Data use", "Data services", "Data products", "Data sources",
      "Data infrastructure"))) |>
  ggplot(aes(year, measure, fill = coverage)) +
  geom_tile(colour = "white", linewidth = 0.7) +
  scale_fill_viridis_c(option = "mako", direction = -1, labels = percent,
                       guide = cbar("Share of countries with a score")) +
  scale_x_continuous(breaks = seq(2004, 2023, 3), expand = c(0, 0)) +
  scale_y_discrete(limits = rev, expand = c(0, 0)) +
  labs(
    title    = "What the index actually covers",
    subtitle = "Share of the 217 countries scored on each pillar in each year",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot5.png", p5, width = 9.4, height = 4.6, dpi = 300, bg = "white")
