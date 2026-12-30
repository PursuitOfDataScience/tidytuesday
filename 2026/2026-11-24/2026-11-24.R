# TidyTuesday 2026-11-24: Filming Locations Around the World
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-11-24
# 7,128 places where 12,134 films and television series were shot, as recorded on Wikidata.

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

src  <- "Source: TidyTuesday 2026-11-24, Wikidata"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-11-24/"

night <- "#14161C"
glow  <- "#FFD98A"

places <- read_csv(paste0(base, "locations.csv"), show_col_types = FALSE)
titles <- read_csv(paste0(base, "productions.csv"), show_col_types = FALSE)
shoots <- read_csv(paste0(base, "production_locations.csv"), show_col_types = FALSE) |>
  distinct() |>
  left_join(titles, by = "production_id") |>
  left_join(places, by = "location_id")

equal_earth <- function(lon, lat) {
  a <- c(1.340264, -0.081106, 0.000893, 0.003796); t <- asin(sqrt(3) / 2 * sin(lat * pi / 180))
  tibble(X = 2 * sqrt(3) * lon * pi / 180 * cos(t) / (3 * (9 * a[4] * t^8 + 7 * a[3] * t^6 + 3 * a[2] * t^2 + a[1])),
         Y = a[4] * t^9 + a[3] * t^7 + a[2] * t^3 + a[1] * t)
}
km_apart <- function(la1, lo1, la2, lo2) {
  r <- pi / 180
  6371 * 2 * asin(pmin(1, sqrt(sin((la2 - la1) * r / 2)^2 + cos(la1 * r) * cos(la2 * r) * sin((lo2 - lo1) * r / 2)^2)))
}

# ---- Plot 1: the world lit by film sets -----------------------------------------------------------
sky <- bind_cols(places, equal_earth(places$longitude, places$latitude)) |> arrange(n_productions)
named <- c("Los Angeles", "New York City", "Paris", "Vancouver", "London", "Madrid", "Hong Kong", "Rio de Janeiro", "Ooty", "Sydney",
           "Buenos Aires", "Moscow", "Istanbul", "Seoul", "New Orleans", "Honolulu", "Cape Town", "Reykjavík", "Marrakesh", "Tokyo")
stars <- sky |> filter(name %in% named, category == "city") |> slice_max(n_productions, n = 1, by = name)
top2  <- slice_max(places, n_productions, n = 2)

halo <- cross_join(sky, tibble(k = seq(2.6, 0.5, length.out = 9)))

p1 <- ggplot(sky, aes(X, Y)) +
  geom_point(data = halo, aes(size = n_productions^0.3 * k), colour = glow, alpha = 0.03, stroke = 0) +
  geom_point(aes(size = pmax(0.28, n_productions^0.4 * 0.22)), colour = "#FFF3D6", alpha = 0.95, stroke = 0) +
  geom_text_repel(data = stars, aes(label = paste0(name, " ", comma(n_productions))), size = 3.1, colour = "white", bg.color = night, bg.r = 0.2,
                  min.segment.length = 0, segment.colour = "grey65", segment.size = 0.3, box.padding = 0.95, max.overlaps = Inf, seed = 12) +
  scale_size_identity() +
  coord_equal(ylim = c(-1.02, 1.3), expand = FALSE) +
  labs(
    title    = "The planet, lit only by film sets",
    subtitle = paste0(comma(nrow(places)), " places where ", comma(nrow(titles)), " films and series were shot. Brighter places hosted more of them.\n",
                      top2$name[1], " and ", top2$name[2], " each count more than a thousand. No coastline has been drawn."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none", dark = TRUE) +
  theme(axis.text = element_blank())

ggsave("plot1.png", p1, width = 12, height = 7.2, dpi = 300, bg = night)

# ---- Plot 2: the busiest cities, decade by decade ---------------------------------------------------
league <- shoots |>
  filter(resolution == "town", between(year, 1910, 2026)) |>
  mutate(decade = year %/% 10 * 10) |>
  count(decade, name) |>
  mutate(all = sum(n), .by = name) |>
  arrange(decade, desc(n), desc(all)) |>
  mutate(rank = row_number(), .by = decade) |>
  filter(rank <= 8)
heroes <- c("Fort Lee" = "#D99B1C", "Los Angeles" = "#B5342A", "New York City" = "#2F5FA8", "Paris" = "#3E9C78", "Vancouver" = "grey15")
swoop <- league |> arrange(name, decade) |>
  mutate(next_rank = lead(rank), gap = lead(decade) - decade, .by = name) |>
  filter(gap == 10) |>
  cross_join(tibble(t = seq(0, 1, length.out = 40))) |>
  mutate(x = decade + 10 * t, y = rank + (next_rank - rank) * (3 * t^2 - 2 * t^3), id = paste(name, decade))
fort <- filter(league, name == "Fort Lee", decade == 1910)

p2 <- ggplot(league, aes(decade, rank)) +
  geom_path(data = filter(swoop, !name %in% names(heroes)), aes(x, y, group = id), colour = "grey86", linewidth = 1.6) +
  geom_path(data = filter(swoop, name %in% names(heroes)), aes(x, y, group = id, colour = name), linewidth = 2.4) +
  geom_point(data = filter(league, !name %in% names(heroes)), colour = "grey76", size = 4.4) +
  geom_point(data = filter(league, name %in% names(heroes)), aes(colour = name), size = 6.4) +
  geom_text(aes(label = n), size = 2.6, colour = if_else(league$name %in% names(heroes), "white", "grey15"), fontface = "bold") +
  geom_text_repel(aes(y = rank + 0.36, label = str_replace(name, "New York City", "New York"), fontface = if_else(name %in% names(heroes), "bold", "plain")),
                  size = 2.9, colour = "grey15", bg.color = "white", bg.r = 0.22, force = 0, force_pull = 0, point.size = NA, max.overlaps = Inf) +
  scale_colour_manual(values = heroes, guide = "none") +
  scale_x_continuous(breaks = seq(1910, 2020, 10), labels = \(x) paste0(x, "s"), position = "top", expand = expansion(add = 5)) +
  scale_y_reverse(breaks = 1:8, expand = expansion(add = c(0.35, 0.55))) +
  labs(
    title    = "Before Hollywood there was Fort Lee, New Jersey",
    subtitle = paste0("Towns and cities by the number of films and series shot there, given in the circles. Fort Lee led the 1910s with ", fort$n, ".\n",
                      "Vancouver enters in the 1990s and is third by the 2000s."),
    x = NULL, y = NULL, caption = paste0(src, ". Productions filmed in several cities count in each. The 2020s run to 2026.")
  ) +
  theme_tt(grid = "none")

ggsave("plot2.png", p2, width = 12.5, height = 7.8, dpi = 300, bg = "white")

# ---- Plot 3: six cities drawn from their exact spots --------------------------------------------------
towns <- tribble(
  ~city,          ~la,    ~lo,     ~reach, ~bar,
  "Paris",        48.858,   2.343,  7.5,   2,
  "London",       51.505,  -0.115, 13,     5,
  "Los Angeles",  34.075, -118.33, 27,    10,
  "New York",     40.735, -73.965, 15,     5,
  "Munich",       48.14,   11.575, 10,     2,
  "Prague",       50.08,   14.42,   8,     2
) |> mutate(city = fct_inorder(city))
kinds <- c("Landmark or castle" = "#C9921E", "Street or square" = "#D9482F", "Park or nature" = "#27A37E", "Studio" = "#6C7FF0")
spots <- towns |>
  cross_join(filter(places, resolution == "exact")) |>
  mutate(kx = (longitude - lo) * 111.32 * cos(la * pi / 180), ky = (latitude - la) * 111.32, x = kx / reach, y = ky / reach) |>
  filter(x^2 + y^2 <= 1) |>
  mutate(kind = c(landmark = "Landmark or castle", castle = "Landmark or castle", street = "Street or square", nature = "Park or nature",
                  studio = "Studio")[category] |> factor(names(kinds)))
derrick <- shoots |> filter(title == "Derrick") |> pull(location_id)
munich  <- mean(filter(spots, city == "Munich")$location_id %in% derrick)
famed <- c("Lloyd's building", "Trafalgar Square", "Old Royal Naval College", "Ealing Studios", "Central Park", "Grand Central Terminal", "Brooklyn Bridge",
           "Griffith Observatory", "Pont des Arts", "Louvre Museum", "avenue des Champs-Élysées", "Eiffel Tower",
           "Charles Bridge", "Barrandov Studios", "Prague Castle", "Universal Studios Hollywood", "Nymphenburg Palace", "Englischer Garten",
           "Paramount Pictures", "Union Station", "Bavaria Film", "Venice Beach", "Olympiapark", "Hampton Court Palace", "Coney Island", "Theresienwiese")
lit <- spots |> filter(name %in% famed) |> mutate(name = recode(name, "avenue des Champs-Élysées" = "Champs-Élysées", "Englischer Garten" = "English Garden"))
rim <- cross_join(towns, tibble(t = seq(0, 2 * pi, length.out = 120)))
head_lab <- spots |> count(city) |> mutate(tag = paste0(city, "  ", n)) |> select(city, tag) |> deframe()

p3 <- ggplot(spots, aes(x, y)) +
  geom_polygon(data = rim, aes(cos(t), sin(t)), fill = "#1D212B") +
  geom_point(aes(colour = kind), size = 1.6, alpha = 0.95, stroke = 0) +
  geom_text_repel(data = lit, aes(label = name), size = 2.9, colour = "white", bg.color = "#1D212B", bg.r = 0.2, min.segment.length = 0,
                  segment.colour = "grey70", segment.size = 0.3, box.padding = 0.7, max.overlaps = Inf, seed = 6) +
  geom_segment(data = towns, aes(x = 0.62, xend = 0.62 + bar / reach, y = -0.98, yend = -0.98), colour = "grey75", linewidth = 0.7) +
  geom_text(data = towns, aes(x = 0.62 + bar / reach / 2, y = -0.91, label = paste(bar, "km")), colour = "grey75", size = 2.8) +
  facet_wrap(~city, nrow = 2, labeller = labeller(city = head_lab)) +
  scale_colour_manual(values = kinds, name = NULL) +
  coord_equal(clip = "off") +
  guides(colour = guide_legend(override.aes = list(size = 3.4))) +
  labs(
    title    = "Six cities, one camera position at a time",
    subtitle = paste0("Every exact filming spot on record within each circle, with the total beside the name. ", percent(munich, 1), " of Munich's\n",
                      "were used by a single detective series, Derrick."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none", dark = TRUE) +
  theme(axis.text = element_blank(), panel.spacing = unit(1, "lines"))

ggsave("plot3.png", p3, width = 11.6, height = 9.2, dpi = 300, bg = night)

# ---- Plot 4: the best-travelled productions ------------------------------------------------------------
trips <- c("Survivor", "The Grand Tour", "The Fall", "Around the World in 80 Days", "Inception", "Spectre")
stops <- shoots |> filter(title %in% trips, !is.na(latitude)) |>
  filter(n_distinct(location_id) == max(n_distinct(location_id)), .by = production_id) |>
  mutate(places = n(), .by = production_id) |> filter(places == max(places), .by = title) |>
  distinct(title, year, location_id, .keep_all = TRUE)
# shortest network that joins every stop, drawn along great circles
bridge <- function(d) {
  g <- igraph::graph_from_adjacency_matrix(outer(seq_len(nrow(d)), seq_len(nrow(d)), \(i, j) km_apart(d$latitude[i], d$longitude[i], d$latitude[j], d$longitude[j])),
                                           mode = "undirected", weighted = TRUE)
  tree <- igraph::mst(g); e <- igraph::as_edgelist(tree, names = FALSE)
  tibble(a = e[, 1], b = e[, 2], km = igraph::E(tree)$weight)
}
unit_xyz <- function(lo, la) cbind(cos(la * pi / 180) * cos(lo * pi / 180), cos(la * pi / 180) * sin(lo * pi / 180), sin(la * pi / 180))
sail <- function(d) {
  bridge(d) |> filter(km > 1) |> mutate(leg = row_number()) |>
    pmap(\(a, b, km, leg) {
      u <- unit_xyz(d$longitude[a], d$latitude[a]); v <- unit_xyz(d$longitude[b], d$latitude[b]); w <- km / 6371; t <- seq(0, 1, length.out = 80)
      m <- (sin((1 - t) * w) %*% u + sin(t * w) %*% v) / sin(w)
      tibble(leg, km, lon = atan2(m[, 2], m[, 1]) * 180 / pi, lat = asin(m[, 3]) * 180 / pi)
    }) |> list_rbind() |>
    mutate(part = cumsum(abs(lon - lag(lon, default = first(lon))) > 180), .by = leg)
}
legs <- stops |> nest(.by = title) |> mutate(way = map(data, sail)) |> select(title, way) |> unnest(way)
legs <- bind_cols(legs, equal_earth(legs$lon, legs$lat))
caps <- stops |> summarise(year = first(year), n = n(), lands = n_distinct(country, na.rm = TRUE), .by = title) |>
  left_join(legs |> distinct(title, leg, km) |> summarise(km = sum(km), .by = title), by = "title") |>
  arrange(desc(km)) |>
  mutate(tag = fct_inorder(paste0(title, ", ", year, "\n", lands, " countries, ", comma(round(km, -3)), " km")))
legs  <- left_join(legs, select(caps, title, tag), by = "title")
stops <- bind_cols(stops, equal_earth(stops$longitude, stops$latitude)) |> left_join(select(caps, title, tag), by = "title")
land  <- map_data("world") |> filter(region != "Antarctica")
land  <- bind_cols(land, equal_earth(land$long, land$lat))

p4 <- ggplot(legs, aes(X, Y)) +
  geom_polygon(data = land, aes(group = group), fill = "grey88") +
  geom_path(aes(group = interaction(leg, part)), colour = "#C8372F", linewidth = 0.7) +
  geom_point(data = stops, colour = "white", size = 2.6) +
  geom_point(data = stops, colour = "#C8372F", size = 1.7) +
  facet_wrap(~tag, nrow = 3) +
  coord_equal(ylim = c(-0.98, 1.3), expand = FALSE) +
  labs(
    title    = paste0(caps$title[1], " has been round the world, more or less"),
    subtitle = "Filming locations of six well-travelled productions, joined by the shortest network that links them all.\nThe order in which they were visited is not on record.",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank(), strip.text = element_text(size = rel(0.95), lineheight = 1.05), panel.spacing.x = unit(1.4, "lines"))

ggsave("plot4.png", p4, width = 10.6, height = 9.2, dpi = 300, bg = "white")

# ---- Plot 5: how far a production strays ----------------------------------------------------------------
spread <- shoots |>
  filter(!is.na(latitude), between(year, 1960, 2026)) |>
  filter(n_distinct(location_id) > 1, .by = production_id) |>
  summarise(km = max(outer(seq_along(latitude), seq_along(latitude), \(i, j) km_apart(latitude[i], longitude[i], latitude[j], longitude[j]))),
            lands = n_distinct(country, na.rm = TRUE), .by = c(production_id, year)) |>
  mutate(era = year %/% 5 * 5)
eras <- spread |> summarise(n = n(), q1 = quantile(km, 0.25), mid = median(km), q3 = quantile(km, 0.75), abroad = mean(lands > 1), .by = era) |> arrange(era)
hi <- filter(eras, era == 2010); lo <- filter(eras, era == 2020)
set.seed(2)

p5 <- ggplot(eras) +
  geom_jitter(data = filter(spread, km >= 1), aes(era + 2.5, km), width = 1.9, height = 0, size = 0.8, alpha = 0.22, colour = "#2468B4", stroke = 0) +
  geom_rect(aes(xmin = era + 0.4, xmax = era + 4.6, ymin = pmax(q1, 1), ymax = q3), fill = "#2468B4", alpha = 0.14) +
  geom_segment(aes(x = era + 0.4, xend = era + 4.6, y = mid, yend = mid), colour = "#1B4F8A", linewidth = 1.7) +
  geom_text(aes(era + 2.5, mid * 1.42, label = comma(round(mid))), size = 3.7, colour = "grey10", fontface = "bold") +
  geom_text(aes(era + 2.5, 0.62, label = percent(abroad, 1)), size = 3.6, colour = "grey30") +
  annotate("text", x = 1959.4, y = 0.62, label = "filmed abroad", hjust = 1, size = 3.4, colour = "grey30") +
  scale_x_continuous(breaks = seq(1962.5, 2027.5, 5), labels = c(paste0(seq(1960, 2020, 5), "\nto ", str_sub(seq(1964, 2024, 5), 3)), "2025\nto 26"),
                     expand = expansion(add = 0.5)) +
  scale_y_log10(breaks = 10^(0:4), labels = c("1 km", "10 km", "100 km", "1,000 km", "10,000 km")) +
  coord_cartesian(ylim = c(0.55, 22000), xlim = c(1960, 2030), clip = "off") +
  labs(
    title    = "Since 2020 the camera has stayed closer to home",
    subtitle = paste0("Greatest distance between two locations of the same production, for the ", comma(nrow(spread)), " shot in more than one place.\n",
                      "Lines are medians and boxes the middle half. The median fell from ", comma(round(hi$mid)), " km in 2010 to 2014 to ", comma(round(lo$mid)), " km in 2020 to 2024."),
    x = NULL, y = NULL, caption = paste0(src, ". Filmed abroad: share of these productions with locations in at least two countries.")
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 11.4, height = 7.6, dpi = 300, bg = "white")
