# TidyTuesday 2025-07-01 -- Weekly US Gas Prices
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-07-01
# EIA weekly retail prices for petrol and diesel, 1990-2025.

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

src <- "Source: TidyTuesday 2025-07-01 - US Energy Information Administration"
reg <- "#2A6F97"; mid <- "#E9A03C"; prem <- "#A4243B"; dsl <- "#4F772D"

gas <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-07-01/weekly_gas_prices.csv",
  show_col_types = FALSE
)

# ---- Plot 1: 35 years at the pump ------------------------------------------------
p1_dat <- gas |>
  filter((fuel == "gasoline" & grade == "all" & formulation == "all") |
         (fuel == "diesel" & grade == "all"))

p1 <- ggplot(p1_dat, aes(date, price, colour = fuel)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = c(gasoline = reg, diesel = dsl), name = NULL,
                      labels = c(gasoline = "Petrol (all grades)",
                                 diesel = "Diesel (all types)")) +
  scale_x_date(date_breaks = "5 years", date_labels = "%Y") +
  scale_y_continuous(labels = label_dollar()) +
  labs(
    title    = "The price of a US gallon, week by week",
    subtitle = "Retail prices including tax",
    x = NULL, y = "Price per gallon", caption = src
  )

ggsave("plot1.png", p1, width = 9.6, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 2: the grade premium ----------------------------------------------------
p2_dat <- gas |>
  filter(fuel == "gasoline", grade %in% c("regular", "midgrade", "premium"),
         formulation == "all") |>
  select(date, grade, price) |>
  pivot_wider(names_from = grade, values_from = price) |>
  drop_na() |>
  mutate(mid_gap = midgrade - regular, prem_gap = premium - regular) |>
  pivot_longer(c(mid_gap, prem_gap), names_to = "gap", values_to = "usd") |>
  mutate(gap = factor(gap, c("mid_gap", "prem_gap"),
                      c("Midgrade over regular", "Premium over regular")))

p2 <- ggplot(p2_dat, aes(date, usd, colour = gap)) +
  geom_line(linewidth = 0.9) +
  scale_colour_manual(values = c(`Midgrade over regular` = mid,
                                 `Premium over regular` = prem), name = NULL) +
  scale_x_date(date_breaks = "5 years", date_labels = "%Y") +
  scale_y_continuous(labels = label_dollar()) +
  labs(
    title    = "What premium petrol costs you",
    subtitle = "Price gap over regular, per gallon",
    x = NULL, y = "Extra dollars per gallon", caption = src
  )

ggsave("plot2.png", p2, width = 9.6, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 3: the shape of the driving year ---------------------------------------
p3_dat <- gas |>
  filter(fuel == "gasoline", grade == "all", formulation == "all") |>
  mutate(year = year(date), week = week(date)) |>
  mutate(index = price / mean(price), .by = year) |>
  filter(year >= 1995, year <= 2024)

p3 <- ggplot(p3_dat, aes(week, index, group = year)) +
  geom_hline(yintercept = 1, colour = "grey72", linetype = "22") +
  geom_line(aes(colour = year), linewidth = 0.6, alpha = 0.85) +
  scale_colour_viridis_c(option = "inferno", direction = -1, end = 0.9,
                         guide = cbar("Year")) +
  scale_x_continuous(breaks = c(1, 14, 27, 40, 52),
                     labels = c("Jan", "Apr", "Jul", "Oct", "Dec")) +
  scale_y_continuous(labels = percent) +
  labs(
    title    = "Petrol is dearest in summer",
    subtitle = "Weekly price relative to that year's own average",
    x = NULL, y = "Price relative to the year's mean", caption = src
  )

ggsave("plot3.png", p3, width = 9.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 4: reformulated against conventional ------------------------------------
p4_dat <- gas |>
  filter(fuel == "gasoline", grade == "all",
         formulation %in% c("conventional", "reformulated")) |>
  select(date, formulation, price) |>
  pivot_wider(names_from = formulation, values_from = price) |>
  drop_na()

p4 <- ggplot(p4_dat, aes(conventional, reformulated)) +
  geom_abline(slope = 1, colour = "grey75", linetype = "22") +
  geom_point(aes(colour = year(date)), size = 1.4, alpha = 0.7) +
  scale_colour_viridis_c(option = "mako", direction = -1, guide = cbar("Year")) +
  scale_x_continuous(labels = label_dollar()) +
  scale_y_continuous(labels = label_dollar()) +
  coord_equal() +
  labs(
    title    = "Reformulated petrol always costs a little more",
    subtitle = "Weekly price of each formulation, all grades",
    x = "Conventional", y = "Reformulated", caption = src
  )

ggsave("plot4.png", p4, width = 8.2, height = 8, dpi = 300, bg = "white")

# ---- Plot 5: the yearly spread ----------------------------------------------------
p5_dat <- gas |>
  filter(fuel == "gasoline", grade == "all", formulation == "all") |>
  mutate(year = year(date)) |>
  filter(year >= 1995, year <= 2024)

p5 <- ggplot(p5_dat, aes(factor(year), price)) +
  geom_violin(aes(fill = year), colour = NA, alpha = 0.55, scale = "width") +
  geom_boxplot(width = 0.16, outlier.shape = NA, fill = "white", linewidth = 0.35) +
  scale_fill_viridis_c(option = "inferno", direction = -1, end = 0.9,
                       guide = "none") +
  scale_y_continuous(labels = label_dollar()) +
  scale_x_discrete(breaks = seq(1995, 2024, 3)) +
  labs(
    title    = "How much the price moves within a year",
    subtitle = "Weekly petrol prices, all grades",
    x = NULL, y = "Price per gallon", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 9.6, height = 5.4, dpi = 300, bg = "white")
