# TidyTuesday 2026-05-12 -- Twin Towns and Sister Cities
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-05-12
# 5,470 cities and 10,596 twinning links from Wikidata.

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

src  <- "Source: TidyTuesday 2026-05-12 - Wikidata twin-town relationships"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-05-12/"
cpal <- c(Europe = "#264653", Asia = "#E76F51", `North America` = "#2A9D8F",
          `South America` = "#E9C46A", Africa = "#8367C7", Oceania = "#3E7CB1")

cities <- read_csv(paste0(base, "cities.csv"), show_col_types = FALSE)
links  <- read_csv(paste0(base, "links.csv"),  show_col_types = FALSE)

edges <- links |>
  inner_join(select(cities, id, a_name = name, a_lng = lng, a_lat = lat,
                    a_country = country, a_cont = continent),
             by = c("source" = "id")) |>
  inner_join(select(cities, id, b_name = name, b_lng = lng, b_lat = lat,
                    b_country = country, b_cont = continent),
             by = c("target" = "id"))

# ---- Plot 1: the world's twinning web ---------------------------------------------
world <- map_data("world") |> filter(region != "Antarctica")

p1 <- ggplot() +
  geom_polygon(data = world, aes(long, lat, group = group), fill = "grey89",
               colour = "white", linewidth = 0.12) +
  geom_segment(data = edges, aes(a_lng, a_lat, xend = b_lng, yend = b_lat,
                                 colour = a_cont), linewidth = 0.14,
               alpha = 0.22) +
  geom_point(data = cities, aes(lng, lat, colour = continent), size = 0.3,
             alpha = 0.6) +
  coord_map("mollweide", xlim = c(-180, 180), ylim = c(-58, 80)) +
  scale_colour_manual(values = cpal, name = NULL) +
  guides(colour = guide_legend(nrow = 1,
                               override.aes = list(size = 3.5, alpha = 1))) +
  labs(
    title    = "Ten thousand town twinnings",
    subtitle = "Each line joins two twinned cities",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot1.png", p1, width = 10.4, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 2: which countries twin most -----------------------------------------------
p2_dat <- bind_rows(select(edges, country = a_country, cont = a_cont),
                    select(edges, country = b_country, cont = b_cont)) |>
  count(country, cont) |>
  slice_max(n, n = 24, with_ties = FALSE) |>
  mutate(country = fct_reorder(str_trunc(country, 26), n))

p2 <- ggplot(p2_dat, aes(n, country, fill = cont)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = cpal, name = NULL) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "The countries with the most twinning links",
    subtitle = "Link endpoints per country",
    x = "Twinning links", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.4, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 3: do towns twin nearby or far away? -----------------------------------------
hav <- function(lon1, lat1, lon2, lat2) {
  r <- 6371
  p <- pi / 180
  a <- sin((lat2 - lat1) * p / 2)^2 +
    cos(lat1 * p) * cos(lat2 * p) * sin((lon2 - lon1) * p / 2)^2
  2 * r * asin(pmin(1, sqrt(a)))
}

p3_dat <- edges |>
  mutate(km = hav(a_lng, a_lat, b_lng, b_lat),
         same = if_else(a_cont == b_cont, "Same continent",
                        "Different continents")) |>
  filter(km > 1)

p3 <- ggplot(p3_dat, aes(km, fill = same)) +
  geom_histogram(bins = 44, colour = "white", linewidth = 0.15) +
  scale_fill_manual(values = c(`Same continent` = "#264653",
                               `Different continents` = "#E76F51"), name = NULL) +
  scale_x_log10(labels = label_number(scale_cut = cut_short_scale(),
                                      suffix = " km")) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "How far apart twin towns are",
    subtitle = "Great-circle distance between twinned cities, log scale",
    x = "Distance", y = "Twinning links", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot3.png", p3, width = 9.2, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 4: continent to continent ----------------------------------------------------
p4_dat <- bind_rows(select(edges, from = a_cont, to = b_cont),
                    select(edges, from = b_cont, to = a_cont)) |>
  count(from, to) |>
  mutate(share = n / sum(n), .by = from)

p4 <- ggplot(p4_dat, aes(to, fct_rev(from), fill = share)) +
  geom_tile(colour = "white", linewidth = 0.9) +
  geom_text(aes(label = comma(n), colour = share > 0.5), size = 3.2,
            show.legend = FALSE) +
  scale_fill_viridis_c(option = "mako", direction = -1, labels = percent,
                       guide = cbar("Share of the row continent's links")) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey20")) +
  scale_x_discrete(expand = c(0, 0), labels = function(x) str_wrap(x, 10)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Most twinning stays on the same continent",
    subtitle = "Where each continent's partners are; 55% of links join two cities on one continent",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 5: the most-connected cities --------------------------------------------------
p5_dat <- bind_rows(select(edges, id = source, name = a_name,
                           country = a_country, cont = a_cont),
                    select(edges, id = target, name = b_name,
                           country = b_country, cont = b_cont)) |>
  count(name, country, cont) |>
  slice_max(n, n = 24, with_ties = FALSE) |>
  mutate(lab = fct_reorder(paste0(name, ", ", str_trunc(country, 18)), n))

p5 <- ggplot(p5_dat, aes(n, lab)) +
  geom_segment(aes(x = 0, xend = n, yend = lab), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = cont), size = 4.4) +
  scale_colour_manual(values = cpal, name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  guides(colour = guide_legend(nrow = 1)) +
  labs(
    title    = "The cities with the most twins",
    subtitle = "Twinning links per city",
    x = "Twinning links", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.4, height = 6.8, dpi = 300, bg = "white")
