# TidyTuesday 2026-09-01: World Castles, Fortresses and Palaces
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-09-01
# 5,793 landmarks with coordinates, founding years and Wikipedia readership.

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

src  <- "Source: TidyTuesday 2026-09-01, Castlemap (curated from Wikidata)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-09-01/"

# heraldic tinctures: gold, red, blue, green
type_lv  <- c("castle", "fortress", "palace", "ruin")
type_lab <- c(castle = "Castle", fortress = "Fortress", palace = "Palace", ruin = "Ruin")
tinct    <- c(castle = "#D99B1C", fortress = "#B5342A", palace = "#2F5FA8", ruin = "#3E9C78")
tinct_dk <- c(castle = "#C9921E", fortress = "#D9482F", palace = "#6C7FF0", ruin = "#27A37E")

castles <- read_csv(paste0(base, "world_castles.csv"), show_col_types = FALSE) |>
  mutate(category = factor(category, type_lv),
         nation = if_else(str_starts(iso, "GB"), "United Kingdom", country))

# Lambert azimuthal equal-area projection centred on Europe, in kilometres
R0 <- 6371; lon0 <- 10; lat0 <- 52; rad <- pi / 180
laea <- function(lon, lat) {
  l <- (lon - lon0) * rad; p <- lat * rad; q <- lat0 * rad
  k <- R0 * sqrt(2 / (1 + sin(q) * sin(p) + cos(q) * cos(p) * cos(l)))
  tibble(X = k * cos(p) * sin(l), Y = k * (cos(q) * sin(p) - sin(q) * cos(p) * cos(l)))
}
unlaea <- function(X, Y) {
  r <- pmax(sqrt(X^2 + Y^2), 1e-9); a <- 2 * asin(r / (2 * R0)); q <- lat0 * rad
  tibble(lon = lon0 + atan2(X * sin(a), r * cos(q) * cos(a) - Y * sin(q) * sin(a)) / rad,
         lat = asin(cos(a) * sin(q) + Y * sin(a) * cos(q) / r) / rad)
}

europe <- castles |> filter(between(lon, -25, 45), between(lat, 34.5, 71.5))
europe <- bind_cols(europe, laea(europe$lon, europe$lat))

# ---- Plot 1: a map of Europe with nothing on it but castles ------------------------
landmarks <- c("Neuschwanstein Castle", "Alhambra", "Tower of London", "Acropolis of Athens",
               "Palace of Versailles", "Edinburgh Castle", "Topkapı Palace", "Kremlin",
               "Prague Castle", "Kronborg", "Castel Sant'Angelo", "Malbork Castle",
               "Bran Castle", "Olavinlinna", "Pena Palace", "Akershus Fortress")

p1_dat <- europe |> arrange(desc(fame_rank)) |>
  mutate(fame = rescale(-log10(fame_rank), to = c(0.25, 2.6)))

p1 <- ggplot(p1_dat, aes(X, Y, colour = category)) +
  geom_point(aes(size = fame * 3.4), alpha = 0.06) +
  geom_point(aes(size = fame), alpha = 0.85) +
  geom_text_repel(data = filter(p1_dat, name %in% landmarks),
                  aes(label = str_remove(name, " of Athens| Castle$| Fortress$")),
                  colour = "grey92", size = 3, bg.color = "#14161C", bg.r = 0.18,
                  min.segment.length = 0, segment.colour = "grey60", segment.size = 0.25,
                  box.padding = 0.9, max.overlaps = Inf, seed = 7) +
  scale_size_identity() +
  scale_colour_manual(values = tinct_dk, labels = type_lab, name = NULL) +
  coord_equal(xlim = c(-1700, 2450), ylim = c(-1800, 1900)) +
  guides(colour = guide_legend(override.aes = list(size = 3, alpha = 1))) +
  labs(
    title    = "Europe, drawn with nothing but castles",
    subtitle = paste0(comma(nrow(europe)), " castles, fortresses, palaces and ruins in and around the continent.\n",
                      "No coast or border has been added. Bigger dots are more famous."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none", dark = TRUE) +
  theme(axis.text = element_blank())

ggsave("plot1.png", p1, width = 9.2, height = 9.6, dpi = 300, bg = "#14161C")

# ---- Plot 2: eight centuries of building, as battlements ----------------------------
# Each bar is a wall whose battlements top out exactly at the count.
battlement <- function(x, h, w = 0.94, notch = 14, teeth = 3) {
  k  <- 2 * teeth - 1
  xs <- seq(x - w / 2, x + w / 2, length.out = k + 1)
  ys <- if_else(seq_len(k) %% 2 == 1, h, pmax(h - notch, h * 0.55))
  tibble(x = c(xs[1], rep(xs, each = 2)[-c(1, 2 * k + 2)], xs[k + 1]),
         y = c(0, rep(ys, each = 2), 0))
}

cent <- castles |>
  filter(year > 800, year <= 2000) |>
  mutate(century = ceiling(year / 100)) |>
  count(category, century) |>
  complete(category, century, fill = list(n = 0))

walls <- cent |>
  filter(n > 0) |>
  mutate(poly = map2(century, n, battlement)) |>
  unnest(poly)

flags <- castles |>
  filter(!is.na(year)) |>
  summarise(med = median(year), .by = category) |>
  mutate(century = ceiling(med / 100), x = med / 100 + 0.5) |>
  left_join(cent, by = c("category", "century")) |>
  rowwise() |>
  mutate(top = 50 + max(cent$n[cent$category == category & between(cent$century, century, century + 2)])) |>
  ungroup()

p2 <- ggplot(walls, aes(x, y)) +
  geom_segment(data = flags, aes(x, n, xend = x, yend = top), colour = "grey30", linewidth = 0.5) +
  geom_polygon(aes(group = interaction(category, century), fill = category)) +
  geom_polygon(data = flags |>
                 reframe(x = x + c(0, 0.62, 0), y = top - c(0, 14, 28), .by = category),
               fill = "grey20") +
  geom_text(data = flags, aes(x + 0.75, top - 13, label = paste("median", round(med))),
            hjust = 0, size = 3.1, colour = "grey25") +
  facet_wrap(~category, ncol = 1, labeller = as_labeller(type_lab), strip.position = "left") +
  scale_fill_manual(values = tinct, guide = "none") +
  scale_x_continuous(breaks = 9:20, labels = function(x) paste0(x, "th"), expand = c(0.01, 0)) +
  scale_y_continuous(breaks = c(0, 100, 200), expand = expansion(c(0, 0.06)), position = "right") +
  labs(
    title    = "Castles are medieval, palaces are not",
    subtitle = "Landmarks founded in each century. Flags mark the median founding year of each type.",
    x = "Century founded", y = "Landmarks", caption = src
  ) +
  theme_tt(grid = "y") +
  theme(strip.text.y.left = element_text(angle = 0, hjust = 1, size = rel(1.1)),
        panel.spacing.y = unit(4, "pt"))

ggsave("plot2.png", p2, width = 9.4, height = 7.6, dpi = 300, bg = "white")

# ---- Plot 3: translated or read? -----------------------------------------------------
fame <- castles |>
  filter(pageviews >= 100, sitelinks > 0) |>
  mutate(resid = resid(lm(log10(pageviews) ~ log10(sitelinks))))

picks <- bind_rows(
  fame |> filter(sitelinks >= 26) |> slice_min(resid, n = 9),
  fame |> filter(pageviews > 1.6e5) |> slice_max(resid, n = 9),
  fame |> slice_min(fame_rank, n = 4)
) |>
  distinct(qid, .keep_all = TRUE) |>
  mutate(side = case_when(resid > 0.5 ~ "read", resid < -0.4 ~ "translated", TRUE ~ "both"),
         label = str_remove(name, ", County Mayo| \\(Lebanon\\)|, Graz$"))

side_pal <- c(read = "#B5342A", translated = "#2F5FA8", both = "grey20")

p3 <- ggplot(fame, aes(sitelinks, pageviews)) +
  geom_point(colour = "grey72", size = 0.9, alpha = 0.45) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "grey35", linewidth = 0.5) +
  geom_point(data = picks, aes(colour = side), size = 2.4) +
  geom_text_repel(data = picks, aes(label = label), size = 3.1, colour = "grey15",
                  bg.color = "white", bg.r = 0.15, box.padding = 0.45, max.overlaps = Inf,
                  segment.size = 0.25, segment.colour = "grey55", min.segment.length = 0, seed = 11) +
  scale_colour_manual(values = side_pal, name = NULL, breaks = c("read", "translated"),
                      labels = c(read = "Read far more than its translations suggest",
                                 translated = "Translated widely, read little")) +
  scale_x_log10(breaks = c(2, 5, 10, 25, 50, 100, 200)) +
  scale_y_log10(labels = label_number(scale_cut = cut_short_scale())) +
  labs(
    title    = "Translated everywhere, read by almost no one",
    subtitle = "Wikipedia language editions with an article, against page views in the past year",
    x = "Language editions", y = "Page views per year", caption = src
  )

ggsave("plot3.png", p3, width = 9.6, height = 7, dpi = 300, bg = "white")

# ---- Plot 4: a coat of arms for every country -------------------------------------------
# The bands of each shield are cut so that their AREAS match the shares.
half_width <- function(y) if_else(y >= 0.55, 0.5, 0.5 * sqrt(pmax(0, 1 - ((0.55 - y) / 0.55)^2)))
ys   <- seq(0, 1.12, length.out = 800)
area <- cumsum(half_width(ys)) / sum(half_width(ys))

shield_bands <- function(share) {
  edges <- approx(area, ys, xout = pmin(1, c(0, cumsum(share))), rule = 2)$y
  map_dfr(seq_along(share), function(i) {
    if (share[i] == 0) return(tibble())
    y <- seq(edges[i], edges[i + 1], length.out = 60)
    tibble(category = factor(type_lv[i], type_lv),
           x = c(-half_width(y), rev(half_width(y))), y = c(y, rev(y)))
  })
}

arms <- castles |>
  count(nation, category) |>
  complete(nation, category, fill = list(n = 0)) |>
  mutate(total = sum(n), .by = nation) |>
  filter(dense_rank(-total) <= 24) |>
  arrange(-total, nation, category) |>
  mutate(slot = as.integer(fct_inorder(nation)) - 1L) |>
  filter(slot < 24)

bands <- arms |>
  summarise(poly = list(shield_bands(n / sum(n))), .by = c(nation, total, slot)) |>
  unnest(poly) |>
  mutate(cx = (slot %% 8) * 1.32, cy = -(slot %/% 8) * 1.75)

outline <- tibble(y = seq(0, 1.12, length.out = 200)) |>
  reframe(x = c(-half_width(y), rev(half_width(y))), y = c(y, rev(y)))

p4 <- ggplot(bands) +
  geom_polygon(aes(cx + x, cy + y, group = interaction(nation, category), fill = category),
               colour = "white", linewidth = 0.5) +
  geom_polygon(data = distinct(bands, nation, cx, cy) |> cross_join(outline),
               aes(cx + x, cy + y, group = nation), fill = NA, colour = "grey18", linewidth = 0.9) +
  geom_text(data = distinct(bands, nation, total, cx, cy),
            aes(cx, cy - 0.1, label = nation), size = 3.3, fontface = "bold", colour = "grey15",
            vjust = 1) +
  geom_text(data = distinct(bands, nation, total, cx, cy),
            aes(cx, cy - 0.27, label = total), size = 3.3, colour = "grey40", vjust = 1) +
  scale_fill_manual(values = tinct, labels = type_lab, name = NULL) +
  coord_equal(clip = "off") +
  labs(
    title    = "A coat of arms for the 24 most castled countries",
    subtitle = "Each shield is divided by its country's mix of landmarks; the number is how many are listed",
    x = NULL, y = NULL,
    caption  = paste0(src, ". England, Scotland, Wales and Northern Ireland are combined.")
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot4.png", p4, width = 10.4, height = 6.8, dpi = 300, bg = "white")

# ---- Plot 5: how far is the nearest castle? ------------------------------------------------
eu_names <- c("Albania", "Andorra", "Austria", "Belarus", "Belgium", "Bosnia and Herzegovina",
              "Bulgaria", "Croatia", "Czech Republic", "Denmark", "Estonia", "Finland", "France",
              "Germany", "Greece", "Hungary", "Iceland", "Ireland", "Isle of Man", "Italy", "Kosovo",
              "Latvia", "Liechtenstein", "Lithuania", "Luxembourg", "Malta", "Moldova", "Montenegro",
              "Netherlands", "North Macedonia", "Norway", "Poland", "Portugal", "Romania",
              "San Marino", "Serbia", "Slovakia", "Slovenia", "Spain", "Sweden", "Switzerland",
              "UK", "Ukraine")

cell <- 14
grid <- expand_grid(X = seq(-1750, 2300, cell), Y = seq(-1900, 2250, cell))
grid <- bind_cols(grid, unlaea(grid$X, grid$Y)) |>
  mutate(country = str_remove(maps::map.where("world", lon, lat), ":.*")) |>
  filter(country %in% eu_names)

# great-circle distance to the closest site, through unit vectors
xyz <- function(lon, lat)
  cbind(cos(lat * rad) * cos(lon * rad), cos(lat * rad) * sin(lon * rad), sin(lat * rad))
sites <- t(xyz(europe$lon, europe$lat))
cells <- xyz(grid$lon, grid$lat)
grid$km <- map_dbl(seq_len(nrow(cells)), \(i) R0 * acos(min(1, max(cells[i, ] %*% sites))))

half <- grid |> summarise(km = median(km), .by = country) |> deframe()

borders <- map_data("world") |> filter(region %in% eu_names)
borders <- bind_cols(borders, laea(borders$long, borders$lat))

p5 <- ggplot(grid, aes(X, Y)) +
  geom_tile(aes(fill = pmin(km, 200)), width = cell * 1.03, height = cell * 1.03) +
  geom_polygon(data = borders, aes(group = group), fill = NA, colour = "white", linewidth = 0.2) +
  scale_fill_gradientn(colours = c("#5E1512", "#A63A2B", "#DB8350", "#F2C98B", "#F4EBD6"),
                       values = rescale(c(0, 15, 50, 100, 200)),
                       breaks = c(0, 50, 100, 150, 200), labels = c("0", "50", "100", "150", "200+"),
                       guide = cbar("Kilometres to the nearest listed landmark", 14)) +
  coord_equal(xlim = c(-1700, 2230), ylim = c(-1800, 2200), expand = FALSE) +
  labs(
    title    = "How far is the nearest castle?",
    subtitle = paste0("Half of Czechia lies within ", round(half["Czech Republic"]),
                      " km of a listed castle, fortress, palace or ruin.\n",
                      "Half of Finland is at least ", round(half["Finland"]), " km from one, and Iceland has none."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot5.png", p5, width = 8.2, height = 9.8, dpi = 300, bg = "white")
