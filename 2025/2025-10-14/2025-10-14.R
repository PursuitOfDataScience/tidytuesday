# TidyTuesday 2025-10-14 -- FAO Food Security Indicators
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-10-14
# 171,232 FAO food-security observations for 249 areas, 2005-2024.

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

src <- "Source: TidyTuesday 2025-10-14 - FAO Suite of Food Security Indicators"
grain <- "#C8963E"; soil <- "#6B4F2A"; leaf <- "#4F772D"; deep <- "#264653"

fs <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-10-14/food_security.csv",
  show_col_types = FALSE
) |>
  mutate(year = Year_End)

regions <- c("Africa", "Asia", "Europe", "Northern America",
             "Latin America and the Caribbean", "Oceania")

# ---- Plot 1: undernourishment by world region ------------------------------------
p1 <- fs |>
  filter(Area %in% regions, str_starts(Item, "Prevalence of undernourishment"),
         Unit == "%", !is.na(Value)) |>
  ggplot(aes(year, Value, colour = Area)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 1.6) +
  scale_colour_viridis_d(option = "turbo", end = 0.92, name = NULL,
                         labels = function(x) str_trunc(x, 26)) +
  scale_x_continuous(breaks = seq(2005, 2024, 3)) +
  scale_y_continuous(labels = label_percent(scale = 1)) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "Prevalence of undernourishment",
    subtitle = "Share of the population undernourished, by region",
    x = NULL, y = "Share of population", caption = src
  )

ggsave("plot1.png", p1, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 2: what the database measures --------------------------------------------
p2_dat <- fs |>
  count(Item, Unit) |>
  slice_max(n, n = 20, with_ties = FALSE) |>
  mutate(Item = fct_reorder(str_trunc(Item, 48), n))

p2 <- ggplot(p2_dat, aes(n, Item, fill = Unit)) +
  geom_col(width = 0.72) +
  scale_fill_viridis_d(option = "mako", direction = -1, end = 0.92, name = NULL) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "The most-reported food security indicators",
    subtitle = "Observations per indicator and unit",
    x = "Observations", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.8, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 3: dietary energy supply against requirement -----------------------------
p3_dat <- fs |>
  filter(Unit == "kcal/cap/d",
         str_detect(Item, "dietary energy requirement|Dietary energy supply")) |>
  mutate(short = if_else(str_starts(Item, "Minimum"), "Minimum requirement",
                  if_else(str_starts(Item, "Average dietary energy requirement"),
                          "Average requirement", "Supply"))) |>
  filter(Area %in% regions, !is.na(Value))

p3 <- ggplot(p3_dat, aes(year, Value, colour = short)) +
  geom_line(linewidth = 1) +
  facet_wrap(~str_trunc(Area, 24)) +
  scale_colour_manual(values = c(`Minimum requirement` = grain,
                                 `Average requirement` = soil,
                                 Supply = leaf), name = NULL) +
  scale_x_continuous(breaks = seq(2006, 2022, 8)) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "Calories needed and calories available",
    subtitle = "Kilocalories per person per day",
    x = NULL, y = "kcal per person per day", caption = src
  )

ggsave("plot3.png", p3, width = 9.8, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 4: income against undernourishment ------------------------------------------
p4_dat <- fs |>
  filter(str_starts(Item, "Prevalence of undernourishment") & Unit == "%" |
         str_starts(Item, "Gross domestic product per capita")) |>
  mutate(what = if_else(str_starts(Item, "Prevalence"), "undernourished", "gdp")) |>
  filter(!is.na(Value)) |>
  summarise(Value = mean(Value), .by = c(Area, year, what)) |>
  pivot_wider(names_from = what, values_from = Value) |>
  drop_na() |>
  filter(year == max(year))

p4_lab <- bind_rows(slice_max(p4_dat, undernourished, n = 8, with_ties = FALSE),
                    slice_max(p4_dat, gdp, n = 5, with_ties = FALSE))

p4 <- ggplot(p4_dat, aes(gdp, undernourished)) +
  geom_smooth(method = "loess", formula = y ~ x, colour = deep, fill = "grey88",
              linewidth = 0.9) +
  geom_point(colour = grain, size = 2.4, alpha = 0.85) +
  geom_text_repel(data = p4_lab, aes(label = str_trunc(Area, 26)), size = 2.9,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 6, seed = 3, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_x_log10(labels = label_dollar(scale_cut = cut_short_scale())) +
  scale_y_continuous(labels = label_percent(scale = 1)) +
  labs(
    title    = "Income against hunger",
    subtitle = "GDP per capita and prevalence of undernourishment in the latest year",
    x = "GDP per capita (log scale)", y = "Share undernourished", caption = src
  )

ggsave("plot4.png", p4, width = 9.4, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 5: how the numbers are sourced ----------------------------------------------
p5 <- fs |>
  count(Year_End, Flag) |>
  mutate(share = n / sum(n), .by = Year_End) |>
  mutate(Flag = fct_reorder(str_trunc(Flag, 34), n, sum)) |>
  ggplot(aes(Year_End, share, fill = Flag)) +
  geom_area(colour = "white", linewidth = 0.3) +
  scale_fill_viridis_d(option = "rocket", direction = -1, end = 0.92, name = NULL) +
  scale_x_continuous(breaks = seq(2005, 2024, 3), expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Where the numbers come from",
    subtitle = "Share of observations by data flag",
    x = NULL, y = "Share of observations", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot5.png", p5, width = 9.6, height = 5.6, dpi = 300, bg = "white")
