# TidyTuesday 2025-11-11 -- WHO Tuberculosis Data
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-11-11
# WHO TB burden estimates for 215 countries, 2000-2023.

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

src <- "Source: TidyTuesday 2025-11-11 - World Health Organization TB burden estimates"
rpal <- c(Africa = "#E76F51", Americas = "#2A9D8F", `Eastern Mediterranean` = "#E9C46A",
          Europe = "#264653", `South-East Asia` = "#8367C7",
          `Western Pacific` = "#3E7CB1")

tb <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-11-11/who_tb_data.csv",
  show_col_types = FALSE
) |>
  mutate(g_whoregion = factor(g_whoregion, names(rpal)))

# ---- Plot 1: the global burden falls -----------------------------------------------
p1 <- tb |>
  summarise(cases = sum(e_inc_num), deaths = sum(e_mort_num, na.rm = TRUE),
            pop = sum(e_pop_num), .by = c(year, g_whoregion)) |>
  mutate(rate = cases / pop * 1e5) |>
  ggplot(aes(year, rate, colour = g_whoregion)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 1.5) +
  scale_colour_manual(values = rpal, name = NULL) +
  scale_x_continuous(breaks = seq(2000, 2023, 4)) +
  scale_y_continuous(labels = comma) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "Tuberculosis incidence by WHO region",
    subtitle = "Estimated new cases per 100,000 people",
    x = NULL, y = "Cases per 100,000", caption = src
  )

ggsave("plot1.png", p1, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 2: the highest-burden countries ------------------------------------------
p2_dat <- tb |>
  filter(year == 2023) |>
  slice_max(e_inc_100k, n = 26, with_ties = FALSE) |>
  mutate(country = fct_reorder(str_trunc(country, 30), e_inc_100k))

p2 <- ggplot(p2_dat, aes(e_inc_100k, country)) +
  geom_segment(aes(x = 0, xend = e_inc_100k, yend = country), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = g_whoregion, size = e_inc_num)) +
  scale_colour_manual(values = rpal, name = NULL) +
  scale_size_area(max_size = 7, labels = label_number(scale_cut = cut_short_scale()),
                  name = "Estimated cases") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.07))) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "Where tuberculosis hits hardest",
    subtitle = "Estimated incidence per 100,000 people in 2023",
    x = "Cases per 100,000", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.4, height = 7.2, dpi = 300, bg = "white")

# ---- Plot 3: detection against burden ------------------------------------------------
p3_dat <- tb |>
  filter(year == 2023, !is.na(c_cdr), e_inc_100k > 0)

p3_lab <- bind_rows(slice_max(p3_dat, e_inc_num, n = 8, with_ties = FALSE),
                    slice_min(p3_dat, c_cdr, n = 6, with_ties = FALSE))

p3 <- ggplot(p3_dat, aes(e_inc_100k, c_cdr)) +
  geom_hline(yintercept = 100, colour = "grey70", linetype = "22") +
  geom_point(aes(colour = g_whoregion, size = e_inc_num), alpha = 0.85) +
  geom_text_repel(data = p3_lab, aes(label = str_trunc(country, 24)), size = 2.9,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 6, seed = 3, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_colour_manual(values = rpal, name = NULL) +
  scale_size_area(max_size = 9, labels = label_number(scale_cut = cut_short_scale()),
                  name = "Estimated cases") +
  scale_x_log10(labels = comma) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "How many cases get found",
    subtitle = "Case detection rate against incidence, 2023",
    x = "Cases per 100,000 (log scale)", y = "Case detection rate (%)",
    caption = src
  )

ggsave("plot3.png", p3, width = 9.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: mortality, with and without HIV -------------------------------------------
p4 <- tb |>
  summarise(`TB deaths, HIV negative` = sum(e_mort_exc_tbhiv_num, na.rm = TRUE),
            `TB deaths among people with HIV` = sum(e_mort_tbhiv_num, na.rm = TRUE),
            .by = c(year, g_whoregion)) |>
  pivot_longer(-c(year, g_whoregion)) |>
  ggplot(aes(year, value, fill = name)) +
  geom_area(colour = "white", linewidth = 0.2) +
  facet_wrap(~g_whoregion, scales = "free_y") +
  scale_fill_manual(values = c(`TB deaths, HIV negative` = "#264653",
                               `TB deaths among people with HIV` = "#E76F51"),
                    name = NULL) +
  scale_x_continuous(breaks = seq(2000, 2020, 10)) +
  scale_y_continuous(labels = label_number(scale_cut = cut_short_scale()),
                     expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Deaths from tuberculosis",
    subtitle = "Estimated annual deaths by WHO region; note the free vertical scales",
    x = NULL, y = "Deaths", caption = src
  )

ggsave("plot4.png", p4, width = 9.8, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 5: the map of incidence ----------------------------------------------------
name_fix <- c("United States of America" = "USA",
              "United Kingdom of Great Britain and Northern Ireland" = "UK",
              "Russian Federation" = "Russia",
              "Republic of Korea" = "South Korea",
              "Democratic People's Republic of Korea" = "North Korea",
              "Viet Nam" = "Vietnam", "Iran (Islamic Republic of)" = "Iran",
              "Democratic Republic of the Congo" = "Democratic Republic of the Congo",
              "United Republic of Tanzania" = "Tanzania",
              "Bolivia (Plurinational State of)" = "Bolivia",
              "Venezuela (Bolivarian Republic of)" = "Venezuela",
              "Syrian Arab Republic" = "Syria", "Czechia" = "Czech Republic",
              "Lao People's Democratic Republic" = "Laos",
              "Republic of Moldova" = "Moldova",
              "United Arab Emirates" = "United Arab Emirates")

p5_dat <- tb |>
  filter(year == 2023, e_inc_100k > 0) |>
  mutate(region = coalesce(name_fix[country], country))

p5 <- map_data("world") |>
  filter(region != "Antarctica") |>
  left_join(select(p5_dat, region, e_inc_100k), by = "region") |>
  ggplot(aes(long, lat, group = group, fill = e_inc_100k)) +
  geom_polygon(colour = "white", linewidth = 0.12) +
  coord_map("mollweide", xlim = c(-180, 180), ylim = c(-58, 84)) +
  scale_fill_viridis_c(option = "rocket", direction = -1, trans = "log10",
                       labels = comma, na.value = "grey92",
                       guide = cbar("TB cases per 100,000, 2023 (log scale)")) +
  labs(
    title    = "Tuberculosis around the world in 2023",
    subtitle = "Estimated incidence per 100,000 people; grey is unmatched",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot5.png", p5, width = 10.4, height = 6.2, dpi = 300, bg = "white")
