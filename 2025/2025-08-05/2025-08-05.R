# TidyTuesday 2025-08-05 -- Income Inequality
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-08-05
# Gini coefficients before and after taxes and transfers (LIS via Our World in Data).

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

src  <- "Source: TidyTuesday 2025-08-05 - Luxembourg Income Study via Our World in Data"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-08-05/"
mkt <- "#A4243B"; net <- "#2A6F97"; warm <- "#E9A03C"; cool <- "#4F772D"

ineq <- read_csv(paste0(base, "income_inequality_processed.csv"),
                 show_col_types = FALSE) |>
  mutate(redistribution = gini_mi_eq - gini_dhi_eq)

# ---- Plot 1: before and after the state ------------------------------------------
p1_dat <- ineq |>
  filter(!is.na(gini_mi_eq)) |>
  slice_max(Year, n = 1, by = Entity) |>
  slice_max(gini_mi_eq, n = 26, with_ties = FALSE) |>
  mutate(Entity = fct_reorder(Entity, gini_mi_eq))

p1 <- ggplot(p1_dat, aes(y = Entity)) +
  geom_segment(aes(x = gini_dhi_eq, xend = gini_mi_eq, yend = Entity),
               colour = "grey82", linewidth = 1.1,
               arrow = arrow(length = unit(0.14, "cm"), ends = "first",
                             type = "closed")) +
  geom_point(aes(x = gini_mi_eq, colour = "Before taxes and transfers"), size = 3) +
  geom_point(aes(x = gini_dhi_eq, colour = "After taxes and transfers"), size = 3) +
  scale_colour_manual(values = c(`Before taxes and transfers` = mkt,
                                 `After taxes and transfers` = net), name = NULL) +
  labs(
    title    = "What redistribution does to inequality",
    subtitle = "Gini coefficient in each country's most recent year",
    x = "Gini coefficient", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 9.4, height = 7.2, dpi = 300, bg = "white")

# ---- Plot 2: sixty years of inequality ---------------------------------------------
watch <- c("United States", "United Kingdom", "Germany", "France", "Sweden",
           "Denmark", "Brazil", "Mexico", "Japan", "South Korea")

p2 <- ineq |>
  filter(Entity %in% watch) |>
  ggplot(aes(Year, gini_dhi_eq, colour = Entity)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.2) +
  facet_wrap(~Entity, ncol = 5) +
  scale_colour_viridis_d(option = "turbo", end = 0.92, guide = "none") +
  scale_x_continuous(breaks = seq(1970, 2020, 25)) +
  labs(
    title    = "Post-tax inequality since 1963",
    subtitle = "Gini coefficient of equivalised disposable household income",
    x = NULL, y = "Gini coefficient", caption = src
  )

ggsave("plot2.png", p2, width = 10, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 3: how much the state redistributes ---------------------------------------
p3_dat <- ineq |>
  filter(!is.na(redistribution)) |>
  slice_max(Year, n = 1, by = Entity) |>
  slice_max(redistribution, n = 26, with_ties = FALSE) |>
  mutate(Entity = fct_reorder(Entity, redistribution))

p3 <- ggplot(p3_dat, aes(redistribution, Entity, fill = redistribution)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#CBE0EC", net, "#0F3550"), guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "The size of the redistribution",
    subtitle = "Market Gini minus disposable-income Gini, most recent year",
    x = "Reduction in the Gini coefficient", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.8, height = 7, dpi = 300, bg = "white")

# ---- Plot 4: market against disposable -----------------------------------------------
p4_dat <- ineq |> filter(!is.na(gini_mi_eq))
p4_lab <- p4_dat |>
  slice_max(Year, n = 1, by = Entity) |>
  filter(rank(-gini_mi_eq) <= 6 | rank(gini_dhi_eq) <= 6 | rank(-redistribution) <= 4)

p4 <- ggplot(p4_dat, aes(gini_mi_eq, gini_dhi_eq)) +
  geom_abline(slope = 1, colour = "grey78", linetype = "22") +
  geom_point(aes(colour = Year), size = 1.8, alpha = 0.7) +
  geom_text_repel(data = p4_lab, aes(label = Entity), size = 2.9, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.55, force = 6,
                  seed = 4, max.overlaps = Inf, segment.colour = "grey65") +
  scale_colour_viridis_c(option = "inferno", direction = -1, end = 0.9,
                         guide = cbar("Year")) +
  coord_equal() +
  labs(
    title    = "Every observation, before and after redistribution",
    subtitle = "Points below the line mean taxes and transfers reduced inequality",
    x = "Market-income Gini", y = "Disposable-income Gini", caption = src
  )

ggsave("plot4.png", p4, width = 8.6, height = 8.4, dpi = 300, bg = "white")

# ---- Plot 5: who reports, and for how long -------------------------------------------
p5_dat <- ineq |>
  summarise(first = min(Year), last = max(Year), n = n(), .by = Entity) |>
  mutate(Entity = fct_reorder(Entity, first))

p5 <- ggplot(p5_dat, aes(y = Entity)) +
  geom_segment(aes(x = first, xend = last, yend = Entity, colour = n),
               linewidth = 2.4, lineend = "round") +
  scale_colour_viridis_c(option = "mako", direction = -1,
                         guide = cbar("Observations")) +
  scale_x_continuous(breaks = seq(1965, 2020, 10)) +
  labs(
    title    = "How long each country has been measured",
    subtitle = "First to last year with a Gini observation",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(size = rel(0.68)))

ggsave("plot5.png", p5, width = 9, height = 7.6, dpi = 300, bg = "white")
