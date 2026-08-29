# TidyTuesday 2025-01-28 -- Water Insecurity
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-01-28
# American Community Survey estimates of households lacking plumbing, by county.

library(tidyverse)
library(scales)
library(maps)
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

src  <- "Source: TidyTuesday 2025-01-28 - US Census ACS via {tidycensus} (Niha Pereira)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-01-28/"
dry <- "#A4243B"; damp <- "#E9A03C"; wet <- "#2A6F97"

read_wi <- function(f) read_csv(paste0(base, f), show_col_types = FALSE) |>
  select(-geometry) |>
  separate_wider_delim(name, ", ", names = c("county", "state"), too_many = "merge")

wi <- bind_rows(read_wi("water_insecurity_2022.csv"),
                read_wi("water_insecurity_2023.csv"))

# ---- Plot 1: the counties with the least plumbing ----------------------------
p1_dat <- wi |>
  filter(year == 2023, !is.na(percent_lacking_plumbing)) |>
  slice_max(percent_lacking_plumbing, n = 24, with_ties = FALSE) |>
  mutate(lab = fct_reorder(paste0(county, ", ", state), percent_lacking_plumbing))

p1 <- ggplot(p1_dat, aes(percent_lacking_plumbing, lab)) +
  geom_segment(aes(x = 0, xend = percent_lacking_plumbing, yend = lab),
               colour = "grey85", linewidth = 0.9) +
  geom_point(aes(size = total_pop, colour = percent_lacking_plumbing)) +
  scale_colour_gradient(low = damp, high = dry, guide = "none") +
  scale_size_area(max_size = 7, labels = label_number(scale_cut = cut_short_scale()),
                  name = "County population") +
  scale_x_continuous(labels = label_percent(scale = 1),
                     expand = expansion(c(0, 0.07))) +
  labs(
    title    = "Where plumbing is missing",
    subtitle = "Share of households lacking complete plumbing, 2023",
    x = "Households lacking plumbing", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 9.4, height = 7, dpi = 300, bg = "white")

# ---- Plot 2: the county map ----------------------------------------------------
counties <- map_data("county")

p2_dat <- wi |>
  filter(year == 2023) |>
  mutate(region = str_to_lower(state),
         subregion = str_to_lower(str_remove(county,
                       " (County|Parish|Borough|Census Area|Municipality|city)$"))) |>
  # a handful of names repeat within a state (independent cities); keep the largest
  slice_max(total_pop, n = 1, by = c(region, subregion), with_ties = FALSE)

p2 <- counties |>
  left_join(p2_dat, by = c("region", "subregion")) |>
  ggplot(aes(long, lat, group = group, fill = percent_lacking_plumbing)) +
  geom_polygon(colour = "white", linewidth = 0.08) +
  geom_polygon(data = map_data("state"), fill = NA, colour = "grey55",
               linewidth = 0.25) +
  coord_map("albers", lat0 = 29.5, lat1 = 45.5) +
  scale_fill_gradientn(colours = c("#F5F0E6", damp, dry), na.value = "grey93",
                       labels = label_percent(scale = 1),
                       guide = cbar("Households lacking plumbing, 2023")) +
  labs(
    title    = "The counties in the survey",
    subtitle = "Grey counties are not in the published sample",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot2.png", p2, width = 9.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 3: one year on --------------------------------------------------------
p3_dat <- wi |>
  select(geoid, county, state, year, pct = percent_lacking_plumbing) |>
  pivot_wider(names_from = year, values_from = pct, names_prefix = "y") |>
  drop_na() |>
  mutate(change = y2023 - y2022)

p3_lab <- bind_rows(slice_max(p3_dat, change, n = 6, with_ties = FALSE),
                    slice_min(p3_dat, change, n = 6, with_ties = FALSE))

p3 <- ggplot(p3_dat, aes(y2022, y2023)) +
  geom_abline(slope = 1, colour = "grey75", linetype = "22") +
  geom_point(aes(colour = change), size = 2, alpha = 0.8) +
  geom_text_repel(data = p3_lab, aes(label = paste0(county, ", ", state)),
                  size = 2.8, colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.5, force = 6, seed = 5, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_colour_gradient2(low = wet, mid = "grey82", high = dry, midpoint = 0,
                         guide = cbar("Change in percentage points")) +
  scale_x_continuous(labels = label_percent(scale = 1)) +
  scale_y_continuous(labels = label_percent(scale = 1)) +
  coord_equal() +
  labs(
    title    = "2022 against 2023",
    subtitle = "Share of households lacking plumbing in each surveyed county",
    x = "2022", y = "2023", caption = src
  )

ggsave("plot3.png", p3, width = 8.4, height = 8.6, dpi = 300, bg = "white")

# ---- Plot 4: bigger counties, better plumbing? --------------------------------
p4 <- wi |>
  filter(!is.na(percent_lacking_plumbing), percent_lacking_plumbing > 0) |>
  ggplot(aes(total_pop, percent_lacking_plumbing)) +
  geom_point(aes(colour = factor(year)), size = 1.7, alpha = 0.5) +
  geom_smooth(aes(colour = factor(year)), method = "lm", formula = y ~ x,
              se = FALSE, linewidth = 1) +
  scale_colour_manual(values = c(`2022` = wet, `2023` = dry), name = NULL) +
  scale_x_log10(labels = label_number(scale_cut = cut_short_scale())) +
  scale_y_log10(labels = label_percent(scale = 1)) +
  labs(
    title    = "County size against missing plumbing",
    subtitle = "Both axes on log scales",
    x = "County population", y = "Households lacking plumbing", caption = src
  )

ggsave("plot4.png", p4, width = 9, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 5: state by state -----------------------------------------------------
p5_dat <- wi |>
  filter(year == 2023, !is.na(plumbing)) |>
  summarise(households = sum(plumbing), pop = sum(total_pop), n = n(), .by = state) |>
  mutate(rate = households / pop * 100) |>
  filter(n >= 3) |>
  mutate(state = fct_reorder(state, rate))

p5 <- ggplot(p5_dat, aes(rate, state)) +
  geom_col(aes(fill = rate), width = 0.72) +
  geom_text(aes(label = paste0(n, " counties")), hjust = -0.12, size = 2.9,
            colour = "grey40") +
  scale_fill_gradientn(colours = c("#F3E7D3", damp, dry), guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.22))) +
  labs(
    title    = "Missing plumbing, aggregated by state",
    subtitle = "Households lacking plumbing per 100 people in the surveyed counties, 2023",
    x = "Per 100 people in surveyed counties", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9, height = 10.8, dpi = 300, bg = "white")
