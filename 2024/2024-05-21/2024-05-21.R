# TidyTuesday 2024-05-21 -- Carbon Majors Emissions
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-05-21
# 122 fossil-fuel and cement producers traced to their emissions, 1854-2022.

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

src <- "Source: TidyTuesday 2024-05-21 - Carbon Majors emissions database"
soot <- "#22223B"; flame <- "#E4572E"; gas <- "#3E7CB1"; coal <- "#6D6875"
cpal <- c(`Bituminous Coal` = "#3A3335", `Sub-Bituminous Coal` = "#6D6875",
          `Lignite Coal` = "#9A8C98", `Metallurgical Coal` = "#4A4E69",
          `Anthracite Coal` = "#C9ADA7", `Thermal Coal` = "#B5838D",
          `Oil & NGL` = "#E4572E", `Natural Gas` = "#3E7CB1", Cement = "#E9C46A")

em <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-05-21/emissions.csv",
  show_col_types = FALSE
)

# ---- Plot 1: 170 years of traced emissions -----------------------------------
p1 <- em |>
  summarise(mt = sum(total_emissions_MtCO2e), .by = c(year, commodity)) |>
  mutate(commodity = factor(commodity, names(cpal))) |>
  ggplot(aes(year, mt, fill = commodity)) +
  geom_area(colour = "white", linewidth = 0.15) +
  scale_fill_manual(values = cpal, name = NULL) +
  scale_x_continuous(breaks = seq(1860, 2020, 20), expand = c(0, 0)) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Emissions traced to their producers, 1854-2022",
    subtitle = "Million tonnes of CO2 equivalent per year, by commodity",
    x = NULL, y = "MtCO2e per year", caption = src
  )

ggsave("plot1.png", p1, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 2: the biggest single contributors ---------------------------------
p2_dat <- em |>
  summarise(mt = sum(total_emissions_MtCO2e), .by = c(parent_entity, parent_type)) |>
  slice_max(mt, n = 25, with_ties = FALSE) |>
  mutate(parent_entity = fct_reorder(parent_entity, mt))

p2 <- ggplot(p2_dat, aes(mt, parent_entity, fill = parent_type)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = c(`Investor-owned Company` = flame,
                               `State-owned Entity` = gas,
                               `Nation State` = coal), name = NULL) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "The 25 largest carbon majors",
    subtitle = "Cumulative traced emissions since 1854",
    x = "Cumulative MtCO2e", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.6, height = 7, dpi = 300, bg = "white")

# ---- Plot 3: who owns the carbon ----------------------------------------------
p3 <- em |>
  summarise(mt = sum(total_emissions_MtCO2e), .by = c(year, parent_type)) |>
  mutate(share = mt / sum(mt), .by = year) |>
  ggplot(aes(year, share, fill = parent_type)) +
  geom_area(colour = "white", linewidth = 0.2) +
  scale_fill_manual(values = c(`Investor-owned Company` = flame,
                               `State-owned Entity` = gas,
                               `Nation State` = coal), name = NULL) +
  scale_x_continuous(breaks = seq(1860, 2020, 20), expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "From private hands to state hands",
    subtitle = "Share of each year's traced emissions by type of producer",
    x = NULL, y = "Share of the year's emissions", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot3.png", p3, width = 9.6, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 4: the modern era, decade by decade --------------------------------
p4_dat <- em |>
  filter(year >= 1930) |>
  mutate(decade = 10 * (year %/% 10)) |>
  summarise(mt = sum(total_emissions_MtCO2e), .by = c(parent_entity, decade)) |>
  mutate(total = sum(mt), .by = parent_entity) |>
  filter(parent_entity %in% head(unique(parent_entity[order(-total)]), 22))

p4 <- ggplot(p4_dat, aes(factor(decade), fct_reorder(parent_entity, total), fill = mt)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  scale_fill_viridis_c(option = "inferno", direction = -1, trans = "log10",
                       labels = comma, guide = cbar("MtCO2e in the decade")) +
  scale_x_discrete(expand = c(0, 0), labels = function(x) paste0(x, "s")) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Where the carbon came from, decade by decade",
    subtitle = "Traced emissions of the 22 largest producers since 1930",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9.6, height = 7, dpi = 300, bg = "white")

# ---- Plot 5: how dirty each unit of production is ----------------------------
p5_dat <- em |>
  filter(production_value > 0, total_emissions_MtCO2e > 0) |>
  mutate(commodity = factor(commodity, names(cpal)))

p5 <- ggplot(p5_dat, aes(production_value, total_emissions_MtCO2e, colour = commodity)) +
  geom_point(size = 1.1, alpha = 0.4) +
  facet_wrap(~production_unit, scales = "free_x") +
  scale_colour_manual(values = cpal, name = NULL) +
  scale_x_log10(labels = comma) +
  scale_y_log10(labels = comma) +
  guides(colour = guide_legend(nrow = 2, override.aes = list(size = 3, alpha = 1))) +
  labs(
    title    = "Production against emissions",
    subtitle = "Every entity-commodity-year record, on log scales, split by unit of production",
    x = "Production (in the panel's unit)", y = "MtCO2e", caption = src
  )

ggsave("plot5.png", p5, width = 9.8, height = 6.6, dpi = 300, bg = "white")
