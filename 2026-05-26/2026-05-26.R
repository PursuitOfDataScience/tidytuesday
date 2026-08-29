# TidyTuesday 2026-05-26 -- Global Energy Indicators
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-05-26
# World Bank SE4ALL energy indicators for 251 countries, 1990-2010.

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

src <- "Source: TidyTuesday 2026-05-26 - World Bank Sustainable Energy for All"
grid <- "#264653"; sun <- "#E9C46A"; wind <- "#2A9D8F"; coalc <- "#6D6875"

en <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-05-26/energy_cleaned.csv",
  show_col_types = FALSE
) |>
  rename(year = yr)

# ---- Plot 1: electricity reaches more people ----------------------------------------
p1_dat <- en |>
  select(country_name, year, Rural = access_electricity_rural_pop_pct,
         Urban = access_electricity_urban_pop_pct,
         Total = access_electricity_total_pop_pct) |>
  pivot_longer(-c(country_name, year), names_to = "where", values_to = "pct") |>
  filter(!is.na(pct)) |>
  summarise(median = median(pct), q1 = quantile(pct, 0.25),
            q3 = quantile(pct, 0.75), n = n(), .by = c(year, where)) |>
  filter(n >= 20)

p1 <- ggplot(p1_dat, aes(year, median, colour = where, fill = where)) +
  geom_ribbon(aes(ymin = q1, ymax = q3), alpha = 0.16, colour = NA) +
  geom_line(linewidth = 1.2) +
  scale_colour_manual(values = c(Rural = sun, Urban = grid, Total = wind),
                      name = NULL) +
  scale_fill_manual(values = c(Rural = sun, Urban = grid, Total = wind),
                    guide = "none") +
  scale_y_continuous(labels = label_percent(scale = 1)) +
  labs(
    title    = "Access to electricity, 1990-2010",
    subtitle = "Median country with the interquartile band shaded",
    x = NULL, y = "Share of population with access", caption = src
  )

ggsave("plot1.png", p1, width = 9.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 2: the renewable mix -------------------------------------------------------
sources <- c(hydro_energy_consumption_tfec_pct = "Hydro",
             solar_energy_consumption_tfec_pct = "Solar",
             wind_energy_consumption_tfec_pct = "Wind",
             geothermal_energy_consumption_tfec_pct = "Geothermal",
             biogas_consumption_tfec_pct = "Biogas",
             modern_biomass_energy_consumption_tfec_pct = "Modern biomass",
             traditional_biomass_consumption_tfec_pct = "Traditional biomass",
             waste_energy_consumption_tfec_pct = "Waste")

p2_dat <- en |>
  select(year, any_of(names(sources))) |>
  pivot_longer(-year, names_to = "src", values_to = "pct") |>
  filter(!is.na(pct)) |>
  summarise(median = median(pct), .by = c(year, src)) |>
  filter(median > 0) |>
  mutate(src = fct_reorder(sources[src], median, .fun = max))

p2 <- ggplot(p2_dat, aes(year, median, colour = src)) +
  geom_line(linewidth = 1.1) +
  scale_colour_viridis_d(option = "turbo", end = 0.94, name = NULL) +
  scale_y_log10(labels = label_percent(scale = 1)) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "The renewable mix, median country",
    subtitle = "Share of total final energy consumption, log scale",
    x = NULL, y = "Share of final energy consumption", caption = src
  )

ggsave("plot2.png", p2, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 3: energy intensity and access ------------------------------------------------
p3_dat <- en |>
  filter(year == 2010, !is.na(energy_intensity_level_primary_energy_megajoules_per_usd_2005_ppp),
         !is.na(access_electricity_total_pop_pct))

p3_lab <- bind_rows(slice_max(p3_dat, energy_intensity_level_primary_energy_megajoules_per_usd_2005_ppp, n = 8,
                              with_ties = FALSE),
                    slice_min(p3_dat, access_electricity_total_pop_pct, n = 6,
                              with_ties = FALSE))

p3 <- ggplot(p3_dat, aes(energy_intensity_level_primary_energy_megajoules_per_usd_2005_ppp,
                         access_electricity_total_pop_pct)) +
  geom_smooth(method = "loess", formula = y ~ x, colour = "grey35",
              fill = "grey88", linewidth = 0.9) +
  geom_point(aes(colour = renewable_energy_consumption_tfec_pct), size = 2.6,
             alpha = 0.85) +
  geom_text_repel(data = p3_lab, aes(label = str_trunc(country_name, 24)),
                  size = 2.9, colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 6, seed = 3, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_colour_viridis_c(option = "viridis", direction = -1,
                         labels = label_percent(scale = 1),
                         guide = cbar("Renewable share of final energy")) +
  scale_x_log10() +
  scale_y_continuous(labels = label_percent(scale = 1)) +
  labs(
    title    = "Energy intensity against electricity access in 2010",
    subtitle = "Megajoules of primary energy per dollar of GDP, log scale",
    x = "Primary energy intensity", y = "Share of population with electricity",
    caption = src
  )

ggsave("plot3.png", p3, width = 9.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: the renewable leaders ------------------------------------------------------
p4_dat <- en |>
  filter(year == 2010, !is.na(perc_renewable_of_total_electricity_output),
         !is.na(total_electricity_output_gigawatt_hours),
         total_electricity_output_gigawatt_hours > 5000) |>
  slice_max(perc_renewable_of_total_electricity_output, n = 26, with_ties = FALSE) |>
  mutate(country_name = fct_reorder(str_trunc(country_name, 28),
                                    perc_renewable_of_total_electricity_output))

p4 <- ggplot(p4_dat, aes(perc_renewable_of_total_electricity_output, country_name)) +
  geom_col(aes(fill = total_electricity_output_gigawatt_hours), width = 0.72) +
  scale_fill_viridis_c(option = "mako", direction = -1, trans = "log10",
                       labels = label_number(scale_cut = cut_short_scale()),
                       guide = cbar("Total electricity output (GWh)")) +
  scale_x_continuous(labels = label_percent(scale = 1),
                     expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Where the electricity is renewable",
    subtitle = "Renewable share of electricity in 2010, countries above 5,000 GWh",
    x = "Renewable share of electricity", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9.4, height = 7, dpi = 300, bg = "white")

# ---- Plot 5: how much of the record exists -----------------------------------------------
p5_dat <- en |>
  summarise(across(where(is.numeric), \(x) mean(!is.na(x))), .by = year) |>
  pivot_longer(-year, names_to = "field", values_to = "coverage") |>
  mutate(mean_cov = mean(coverage), .by = field) |>
  filter(field %in% head(unique(field[order(-mean_cov)]), 26)) |>
  mutate(field = fct_reorder(str_trunc(str_replace_all(field, "_", " "), 40),
                             mean_cov))

p5 <- ggplot(p5_dat, aes(year, field, fill = coverage)) +
  geom_tile(colour = "white", linewidth = 0.5) +
  scale_fill_viridis_c(option = "rocket", direction = -1, labels = percent,
                       guide = cbar("Share of countries reporting")) +
  scale_x_continuous(breaks = seq(1990, 2010, 5), expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "What the energy database actually covers",
    subtitle = "Share of the 251 countries with a value in each year",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text.y = element_text(size = rel(0.66)))

ggsave("plot5.png", p5, width = 9.6, height = 7, dpi = 300, bg = "white")
