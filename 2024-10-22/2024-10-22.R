# TidyTuesday 2024-10-22 -- CIA World Factbook
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-10-22
# Demographic indicators for 259 countries and territories.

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

src <- "Source: TidyTuesday 2024-10-22 - CIA World Factbook (via {openintro})"
ink <- "#22333B"; warm <- "#E4572E"; cool <- "#2A9D8F"; sand <- "#EAC435"

cia <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-10-22/cia_factbook.csv",
  show_col_types = FALSE
) |>
  mutate(net_growth = birth_rate - death_rate,
         internet_share = internet_users / population)

# ---- Plot 1: the demographic transition --------------------------------------
p1_dat <- cia |> filter(!is.na(birth_rate), !is.na(death_rate), !is.na(population))
p1_lab <- bind_rows(slice_max(p1_dat, population, n = 10, with_ties = FALSE),
                    slice_max(p1_dat, birth_rate, n = 4, with_ties = FALSE),
                    slice_max(p1_dat, death_rate, n = 3, with_ties = FALSE)) |>
  distinct(country, .keep_all = TRUE)

p1 <- ggplot(p1_dat, aes(birth_rate, death_rate)) +
  geom_abline(slope = 1, colour = "grey78", linetype = "22") +
  geom_point(aes(size = population, colour = life_exp_at_birth), alpha = 0.85) +
  geom_text_repel(data = p1_lab, aes(label = country), size = 2.9, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.5, force = 6,
                  seed = 3, max.overlaps = Inf, segment.colour = "grey65") +
  scale_colour_viridis_c(option = "viridis", guide = cbar("Life expectancy (years)")) +
  scale_size_area(max_size = 12, labels = label_number(scale_cut = cut_short_scale()),
                  name = "Population") +
  labs(
    title    = "Births against deaths, country by country",
    subtitle = "Rates per 1,000 people; above the dashed line the population is shrinking",
    x = "Birth rate (per 1,000)", y = "Death rate (per 1,000)", caption = src
  )

ggsave("plot1.png", p1, width = 9.6, height = 6.8, dpi = 300, bg = "white")

# ---- Plot 2: infant mortality and life expectancy ----------------------------
p2_dat <- cia |> filter(!is.na(infant_mortality_rate), !is.na(life_exp_at_birth))
p2_lab <- bind_rows(slice_max(p2_dat, infant_mortality_rate, n = 8, with_ties = FALSE),
                    slice_max(p2_dat, life_exp_at_birth, n = 6, with_ties = FALSE))

p2 <- ggplot(p2_dat, aes(infant_mortality_rate, life_exp_at_birth)) +
  geom_smooth(method = "loess", formula = y ~ x, colour = ink, fill = "grey88",
              linewidth = 0.9) +
  geom_point(aes(colour = maternal_mortality_rate), size = 2.6, alpha = 0.9) +
  geom_text_repel(data = p2_lab, aes(label = country), size = 2.9, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.5, force = 6,
                  seed = 4, max.overlaps = Inf, segment.colour = "grey65") +
  scale_colour_viridis_c(option = "rocket", direction = -1, trans = "log10",
                         labels = comma,
                         guide = cbar("Maternal deaths per 100,000 births")) +
  scale_x_log10() +
  labs(
    title    = "Infant mortality against life expectancy",
    subtitle = "Infant deaths per 1,000 live births, log scale",
    x = "Infant mortality rate", y = "Life expectancy at birth (years)", caption = src
  )

ggsave("plot2.png", p2, width = 9.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 3: who is growing, who is shrinking --------------------------------
p3_dat <- cia |>
  filter(!is.na(population_growth_rate), !is.na(population), population > 1e6) |>
  slice_max(abs(population_growth_rate), n = 28, with_ties = FALSE) |>
  mutate(country = fct_reorder(country, population_growth_rate),
         dir = if_else(population_growth_rate >= 0, "Growing", "Shrinking"))

p3 <- ggplot(p3_dat, aes(population_growth_rate, country, fill = dir)) +
  geom_col(width = 0.72) +
  geom_vline(xintercept = 0, colour = "grey35", linewidth = 0.4) +
  scale_fill_manual(values = c(Growing = cool, Shrinking = warm), name = NULL) +
  scale_x_continuous(labels = label_percent(scale = 1)) +
  labs(
    title    = "The fastest growing and fastest shrinking countries",
    subtitle = "Annual population growth rate, countries over one million people",
    x = "Annual population growth", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.8, height = 7.4, dpi = 300, bg = "white")

# ---- Plot 4: how much of a country is online ---------------------------------
p4_dat <- cia |>
  filter(!is.na(internet_share), internet_share <= 1.2, !is.na(life_exp_at_birth))

p4 <- ggplot(p4_dat, aes(internet_share, life_exp_at_birth)) +
  geom_point(aes(size = population, colour = internet_share), alpha = 0.85) +
  geom_smooth(method = "loess", formula = y ~ x, colour = ink, fill = "grey88",
              linewidth = 0.9) +
  scale_colour_viridis_c(option = "mako", direction = -1, labels = percent,
                         guide = cbar("Internet users per person")) +
  scale_size_area(max_size = 11, labels = label_number(scale_cut = cut_short_scale()),
                  name = "Population") +
  scale_x_continuous(labels = percent) +
  labs(
    title    = "Being online tracks living longer",
    subtitle = "Internet users per head of population against life expectancy",
    x = "Internet users per person", y = "Life expectancy at birth (years)",
    caption = src
  )

ggsave("plot4.png", p4, width = 9.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 5: people leaving, people arriving ---------------------------------
p5_dat <- cia |>
  filter(!is.na(net_migration_rate), !is.na(population), population > 5e5) |>
  slice_max(abs(net_migration_rate), n = 26, with_ties = FALSE) |>
  mutate(country = fct_reorder(country, net_migration_rate))

p5 <- ggplot(p5_dat, aes(net_migration_rate, country)) +
  geom_segment(aes(xend = 0, yend = country, colour = net_migration_rate),
               linewidth = 1.1) +
  geom_point(aes(colour = net_migration_rate), size = 3.4) +
  geom_vline(xintercept = 0, colour = "grey35", linewidth = 0.4) +
  scale_colour_gradient2(low = warm, mid = "grey80", high = cool, midpoint = 0,
                         guide = "none") +
  labs(
    title    = "Net migration, at the extremes",
    subtitle = "Net migrants per 1,000 people, countries over half a million",
    x = "Net migration rate (per 1,000)", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.8, height = 7, dpi = 300, bg = "white")
