# TidyTuesday 2026-10-27: IKEA Sofas and the Places They Are Named After
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-10-27
# Sofas and armchairs from 50 IKEA markets, and the Swedish places that share their names.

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

src  <- "Source: TidyTuesday 2026-10-27, ikea.com and OpenStreetMap contributors"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-10-27/"

blue   <- "#0058A3"
yellow <- "#FFDB00"

places  <- read_csv(paste0(base, "ikea_places.csv"), show_col_types = FALSE) |> add_count(name, name = "matches")
seating <- read_csv(paste0(base, "ikea_seating.csv"), show_col_types = FALSE) |>
  mutate(nation = countrycode::countrycode(toupper(country), "iso2c", "country.name") |>
           recode("United Arab Emirates" = "UAE", "United States" = "United States", "South Korea" = "South Korea",
                  "Hong Kong SAR China" = "Hong Kong", "Bosnia & Herzegovina" = "Bosnia"))

# ---- Plot 1: the map of sofa names ---------------------------------------------------------
home <- c(lon = 14.1374, lat = 56.5525)   # Älmhult, where the first store opened
rad  <- pi / 180
ring <- function(km) {
  b <- seq(0, 2 * pi, length.out = 300); d <- km / 6371
  la <- asin(sin(home["lat"] * rad) * cos(d) + cos(home["lat"] * rad) * sin(d) * cos(b))
  lo <- home["lon"] * rad + atan2(sin(b) * sin(d) * cos(home["lat"] * rad), cos(d) - sin(home["lat"] * rad) * sin(la))
  tibble(km = km, long = lo / rad, lat = la / rad)
}
rings  <- map_dfr(c(200, 400, 600, 800, 1000, 1200), ring)
ringed <- rings |> filter(lat >= home["lat"]) |> slice_min(abs(long - 8.2), n = 1, by = km, with_ties = FALSE)
sweden <- map_data("world", "Sweden")
away   <- function(lat, lon) 6371 * acos(pmin(1, sin(lat * rad) * sin(home["lat"] * rad) +
                                              cos(lat * rad) * cos(home["lat"] * rad) * cos((lon - home["lon"]) * rad)))
sure   <- places |> filter(matches == 1) |> mutate(km = away(latitude, longitude))
show   <- c("LYCKSELE", "SKÅLBODA", "STORSELE", "ARNÄSVALL", "BINGSTA", "FRYKSÅS", "SÖDERHAMN", "GÄVLE", "STOCKHOLM", "VITTSKÄR", "ESKILSTUNA",
            "LINNEBÄCK", "RÅDVIKEN", "SOTENÄS", "MOFALLA", "VIMLE", "JÄTTEBO", "BRISSUND", "OSKARSHAMN", "ISMANTORP", "LANDSKRONA", "KIVIK",
            "GRUNNARP", "BACKSÄLEN", "ANGERSBY", "NYKIL", "TULLSTA", "FINNALA")

p1 <- ggplot() +
  geom_polygon(data = sweden, aes(long, lat, group = group), fill = yellow) +
  geom_path(data = rings, aes(long, lat, group = km), colour = "white", linewidth = 0.3, alpha = 0.75) +
  geom_text_repel(data = ringed, aes(long, lat, label = paste(km, "km")), size = 2.9, colour = "white", bg.color = blue, bg.r = 0.25,
                  force = 0, force_pull = 0) +
  geom_point(data = filter(places, matches > 1), aes(longitude, latitude), shape = 21, size = 1.7, colour = blue, fill = NA, stroke = 0.45) +
  geom_point(data = sure, aes(longitude, latitude), size = 1.9, colour = blue) +
  geom_text_repel(data = filter(sure, name %in% show), aes(longitude, latitude, label = name), size = 2.8, fontface = "bold", colour = "white",
                  bg.color = blue, bg.r = 0.18, segment.colour = "white", segment.size = 0.3, min.segment.length = 0, box.padding = 0.5,
                  force = 3, max.overlaps = Inf, seed = 9, max.iter = 30000) +
  annotate("segment", x = 9.6, y = 55.75, xend = home["lon"], yend = home["lat"], colour = "white", linewidth = 0.4) +
  annotate("point", x = home["lon"], y = home["lat"], shape = 23, size = 4, fill = "#D2413A", colour = "white", stroke = 0.7) +
  annotate("text", x = 8.6, y = 55.6, label = "Älmhult,\nfirst store", size = 3.1, colour = "white", fontface = "bold", lineheight = 0.95) +
  coord_quickmap(xlim = c(6.4, 26), ylim = c(55.1, 69.1), expand = FALSE) +
  labs(
    title    = "Where IKEA sofas get their names",
    subtitle = paste0(nrow(sure), " names match a single Swedish place (solid), half of them more\nthan ", round(median(sure$km)),
                      " km from Älmhult. The other ", n_distinct(places$name[places$matches > 1]), " fit several (hollow)."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank(), panel.background = element_rect(fill = blue, colour = NA))

ggsave("plot1.png", p1, width = 7.2, height = 10, dpi = 300, bg = "white")

# ---- Plot 2: what does the same sofa cost? -----------------------------------------------------
index <- seating |>
  summarise(price_usd = median(price_usd), .by = c(item_no, nation)) |>
  filter(n_distinct(nation) >= 10, .by = item_no) |>
  mutate(rel = price_usd / median(price_usd), .by = item_no) |>
  summarise(mid = median(rel), lo = quantile(rel, 0.25), hi = quantile(rel, 0.75), items = n(), .by = nation) |>
  mutate(nation = fct_reorder(nation, -mid), side = if_else(mid < 1, "Cheaper than usual", "Dearer than usual"))
times <- max(index$mid) / min(index$mid)

p2 <- ggplot(index, aes(mid, nation)) +
  geom_vline(xintercept = 1, colour = "grey35", linewidth = 0.4) +
  geom_segment(aes(x = lo, xend = hi, yend = nation, colour = side), linewidth = 2.6, alpha = 0.35) +
  geom_point(aes(colour = side), size = 2.5) +
  scale_colour_manual(values = c("Cheaper than usual" = blue, "Dearer than usual" = "#D98A00"), name = NULL) +
  scale_x_continuous(trans = "log2", breaks = c(0.5, 0.75, 1, 1.25, 1.5, 2), labels = c("half", "\u221225%", "typical price", "+25%", "+50%", "double")) +
  labs(
    title    = paste0(levels(index$nation)[1], " pays ", number(times, 0.1), " times what ", tail(levels(index$nation), 1), " does for the same sofa"),
    subtitle = "Dollar price of each item against its median across countries, for items sold in at least 10 of them.\nDots are the typical item, bars the middle half.",
    x = NULL, y = NULL, caption = paste0(src, ". US prices are shown before sales tax.")
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(size = rel(0.82)))

ggsave("plot2.png", p2, width = 9.8, height = 9.8, dpi = 300, bg = "white")

# ---- Plot 3: the common core and the local specials ------------------------------------------------
stock <- seating |> filter(!is.na(name)) |> distinct(name, nation)
grid3 <- stock |>
  mutate(sold = TRUE) |>
  complete(name, nation, fill = list(sold = FALSE)) |>
  mutate(k = sum(sold), .by = name) |>
  mutate(m = sum(sold), .by = nation) |>
  mutate(name = fct_reorder(name, k), nation = fct_reorder(nation, -m))
core <- stock |> count(name) |> summarise(all = sum(n == n_distinct(stock$nation)), few = sum(n <= 3))

p3 <- ggplot(grid3, aes(nation, name)) +
  geom_tile(aes(fill = sold), colour = "white", linewidth = 0.25) +
  scale_fill_manual(values = c(`TRUE` = blue, `FALSE` = "#EFF2F5"), breaks = TRUE, labels = "Sold there", name = NULL) +
  scale_x_discrete(position = "top", expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "The same 22 names are sold everywhere",
    subtitle = paste0(n_distinct(stock$name), " sofa and armchair names in ", n_distinct(stock$nation), " markets. ", core$all,
                      " are on sale in every one and ", core$few, " in three or fewer."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text.x.top = element_text(angle = 90, hjust = 0, vjust = 0.5, size = 7.5), axis.text.y = element_text(size = 5.6))

ggsave("plot3.png", p3, width = 9.6, height = 11.8, dpi = 300, bg = "white")

# ---- Plot 4: name tags, sorted by the kind of place ---------------------------------------------------
kinds <- c("Hamlet", "Village", "Lone farm or house", "Town or city", "Island", "Other")
tags  <- sure |>
  mutate(kind = case_when(place_type == "hamlet" ~ kinds[1], place_type == "village" ~ kinds[2],
                          place_type %in% c("isolated_dwelling", "farm") ~ kinds[3], place_type %in% c("town", "city") ~ kinds[4],
                          place_type %in% c("islet", "island") ~ kinds[5], TRUE ~ kinds[6]) |> factor(kinds)) |>
  arrange(kind, name) |>
  mutate(i = row_number() - 1, col = i %% 6, line = i %/% 6, .by = kind)
offs  <- tags |> summarise(lines = max(line) + 1, n = n(), .by = kind) |> arrange(kind) |> mutate(top = lag(cumsum(lines + 0.75), default = 0))
tags  <- tags |> left_join(offs, by = "kind") |> mutate(y = -(top + line))

p4 <- ggplot(tags, aes(col, y)) +
  geom_tile(aes(fill = kind == "Hamlet"), width = 0.94, height = 0.78) +
  geom_text(aes(label = name, colour = kind == "Hamlet"), size = 3.1, fontface = "bold") +
  geom_text(data = offs, aes(x = -0.68, y = -top + 0.06, label = kind), hjust = 1, size = 4, fontface = "bold", colour = "grey15") +
  geom_text(data = offs, aes(x = -0.68, y = -top - 0.42, label = paste(n, if_else(n == 1, "name", "names"))), hjust = 1, size = 3.3, colour = "grey45") +
  scale_fill_manual(values = c(`TRUE` = blue, `FALSE` = yellow), guide = "none") +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "#123A5C"), guide = "none") +
  scale_x_continuous(limits = c(-2.5, 5.5), expand = c(0, 0)) +
  labs(
    title    = "You are probably sitting on a hamlet",
    subtitle = paste0("What each of the ", nrow(tags), " sofa names with a single match in Sweden actually is. ", percent(mean(tags$kind == "Hamlet"), 1), " are hamlets."),
    x = NULL, y = NULL, caption = paste0(src, ". Other: municipality seat, suburb and statistical area.")
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot4.png", p4, width = 9.8, height = 7.6, dpi = 300, bg = "white")

# ---- Plot 5: one item, fifty price tags -------------------------------------------------------------------
wanted <- c("MOFALLA", "ULRIKSBERG", "STRANDMON", "GLOSTAD", "POÄNG", "KLIPPAN", "BÅRSLÖV", "KIVIK", "SÖDERHAMN", "TORNSBORG", "STOCKHOLM", "VIMLE",
            "ÅRSUNDA", "SOTENÄS")
single <- seating |>
  filter(name %in% wanted) |>
  summarise(usd = median(price_usd), .by = c(name, item_no, nation)) |>
  mutate(k = n(), .by = item_no) |>
  arrange(desc(k), item_no) |>
  mutate(first = item_no == item_no[1], .by = name) |>
  filter(first, k >= 40) |>
  left_join(seating |> filter(language == "en") |> distinct(item_no, product_type) |> distinct(item_no, .keep_all = TRUE), by = "item_no") |>
  mutate(label = paste0(name, "\n", str_to_lower(product_type)) |> fct_reorder(usd, .fun = median))
edge <- bind_rows(slice_min(single, usd, n = 1, by = label, with_ties = FALSE) |> mutate(h = 1, d = -0.012),
                  slice_max(single, usd, n = 1, by = label, with_ties = FALSE) |> mutate(h = 0, d = 0.012))

p5 <- ggplot(single, aes(usd, label)) +
  geom_line(aes(group = label), colour = "grey85", linewidth = 2.4) +
  geom_point(shape = 124, size = 4.6, colour = "#7F98B0") +
  geom_point(data = filter(single, nation == "Sweden"), aes(fill = "Sweden"), shape = 21, size = 3.4, colour = blue, stroke = 0.9) +
  geom_point(data = filter(single, nation == "United States"), aes(fill = "United States"), shape = 21, size = 3.4, colour = "white", stroke = 0.7) +
  geom_text(data = edge, aes(x = 10^(log10(usd) + d * 1.6), label = paste0(nation, " ", dollar(usd, 1)), hjust = h), size = 2.9, colour = "grey30") +
  scale_fill_manual(values = c(Sweden = yellow, "United States" = "#D2413A"), name = NULL) +
  scale_x_log10(labels = label_dollar(accuracy = 1), breaks = c(50, 100, 200, 500, 1000, 2000), expand = expansion(mult = c(0.2, 0.17))) +
  labs(
    title    = "One sofa, fifty price tags",
    subtitle = "What the very same article costs in every country that stocks it, converted to US dollars",
    x = NULL, y = NULL, caption = paste0(src, ". Exchange rates of 28 September 2026.")
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(lineheight = 0.95, size = rel(0.85)))

ggsave("plot5.png", p5, width = 9.8, height = 8, dpi = 300, bg = "white")
