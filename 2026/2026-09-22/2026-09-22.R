# TidyTuesday 2026-09-22: Green Areas in Cities
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-09-22
# Share of urban area under permanent vegetation in 1,112 cities, 1990 to 2025, from satellites.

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

src  <- "Source: TidyTuesday 2026-09-22, UN-Habitat Urban Indicators Database"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-09-22/"

leafy <- c("#F4F1DC", "#CFE0A3", "#86B95B", "#3C8442", "#0D4A2A")
gain  <- "#1F6F43"
loss  <- "#D9762B"

# rows without a city code are regional averages; a share of exactly zero marks a missing image
green <- read_csv(paste0(base, "urban.csv"), show_col_types = FALSE) |>
  select(country = countryOrTerritoryName, code = cityCode, city = cityName, sub = sdgSubRegion,
         region = sdgRegion, year, share = averageShareOfGreenAreaInCityUrbanAreaPct,
         per_head = greenAreaPerCapitaM2) |>
  filter(!is.na(code)) |>
  mutate(share = na_if(share, 0),
         short = case_when(str_starts(city, "Halle") ~ "Halle",
                           str_detect(city, "\\(") ~ str_extract(city, "(?<=\\()[^)]+(?=\\)$)"),
                           TRUE ~ city) |> str_remove("^Hong Kong, "),
         region = recode(region,
           "Northern America and Europe" = "Europe and\nNorthern America",
           "Central Asia and Southern Asia" = "Central and\nSouthern Asia",
           "Western Asia and Northern Africa" = "Western Asia and\nNorthern Africa",
           "Eastern Asia and South-eastern Asia" = "Eastern and\nSouth-eastern Asia",
           "Latin America and the Caribbean" = "Latin America and\nthe Caribbean",
           "Sub-Saharan Africa" = "Sub-Saharan\nAfrica"))

# ---- Plot 1: one stripe per city ---------------------------------------------------------
stripes <- green |>
  filter(year < 2025, !str_detect(region, "Australia|Oceania")) |>
  mutate(start = share[year == 1990], .by = code) |>
  filter(!is.na(start)) |>
  mutate(rank = dense_rank(desc(start + as.integer(factor(code)) * 1e-9)), .by = region) |>
  mutate(rank = rank / max(rank), .by = region) |>
  mutate(region = fct_reorder(region, -start))
mid <- stripes |>
  filter(year %in% c(1990, 2020)) |>
  summarise(m = median(share, na.rm = TRUE), .by = c(region, year)) |>
  pivot_wider(names_from = year, values_from = m, names_prefix = "y")

p1 <- ggplot(stripes, aes(rank, factor(year, c(2020, 2010, 2000, 1990)))) +
  geom_tile(aes(fill = pmin(share, 50), width = 1.02 / ave(rank, region, year, FUN = length)), height = 0.96) +
  geom_text(data = mid, aes(x = 1.03, y = 2.5, label = paste0("median\n", round(y1990), "% to ", round(y2020), "%")),
            hjust = 0, size = 3.4, colour = "grey30", lineheight = 0.95) +
  facet_wrap(~region, ncol = 1, strip.position = "left") +
  scale_fill_gradientn(colours = leafy, na.value = "white", breaks = c(0, 10, 20, 30, 40, 50),
                       labels = c("0%", "10%", "20%", "30%", "40%", "50%+"),
                       guide = cbar("Share of the city that is green", 14)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_discrete(position = "left") +
  coord_cartesian(clip = "off") +
  labs(
    title    = "The green is draining out of the greenest cities",
    subtitle = "One stripe per city, ordered from its greenest to its barest in 1990. Read down for each decade.",
    x = NULL, y = NULL, caption = paste0(src, ". Australia, New Zealand and Oceania are not drawn.")
  ) +
  theme_tt(grid = "none") +
  theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 0, hjust = 1),
        axis.text.x = element_blank(), axis.text.y = element_text(size = rel(0.75)),
        panel.spacing.y = unit(9, "pt"), plot.margin = margin(20, 92, 16, 20))

ggsave("plot1.png", p1, width = 10.4, height = 8.2, dpi = 300, bg = "white")

# ---- Plot 2: the greener they were, the further they fell -------------------------------------
pair <- green |>
  filter(year %in% c(1990, 2020)) |>
  pivot_wider(id_cols = c(country, code, short, region), names_from = year,
              values_from = c(share, per_head)) |>
  drop_na(share_1990, share_2020) |>
  mutate(change = share_2020 - share_1990)
lush   <- filter(pair, share_1990 > 30)
famous <- c("Kuala Lumpur", "Moscow", "Bangkok", "Houston", "Warsaw", "Lisbon", "Milan", "London", "Rome",
            "Istanbul", "Santiago", "Philadelphia", "Atlanta", "Auckland", "Beijing", "Delhi")
named  <- pair |>
  filter(short %in% famous, !(short == "London" & country == "Canada"),
         !(short == "Santiago" & country != "Chile")) |>
  bind_rows(slice_max(pair, change, n = 1), slice_min(pair, change, n = 2)) |>
  distinct(code, .keep_all = TRUE)

p2 <- ggplot(pair, aes(share_1990, share_2020)) +
  annotate("rect", xmin = 30, xmax = 90, ymin = 0, ymax = 62, fill = "#F3EFE2") +
  geom_abline(colour = "grey45", linewidth = 0.4) +
  geom_point(aes(colour = change > 0), size = 1.5, alpha = 0.6) +
  geom_point(data = named, aes(colour = change > 0), size = 2.6) +
  geom_text_repel(data = named, aes(label = short), size = 3.3, colour = "grey15", bg.color = "white",
                  bg.r = 0.15, box.padding = 0.5, min.segment.length = 0, segment.size = 0.25,
                  segment.colour = "grey50", max.overlaps = Inf, seed = 3) +
  annotate("text", x = 86, y = 47, hjust = 1, vjust = 1, size = 3.7, colour = "grey30", lineheight = 1,
           label = paste0(nrow(lush), " cities were more than 30%\ngreen in 1990. By 2020 only\n",
                          c("none", "one", "two", "three")[sum(lush$change > 0) + 1], " of them had gained.")) +
  annotate("text", x = 50, y = 50, label = "no change", angle = 40, size = 3.1, colour = "grey40", vjust = -0.5) +
  scale_colour_manual(values = c(`TRUE` = gain, `FALSE` = loss), breaks = c(TRUE, FALSE), name = NULL,
                      labels = c("Greener in 2020 than in 1990", "Less green")) +
  scale_x_continuous(labels = label_percent(scale = 1), expand = c(0.01, 0)) +
  scale_y_continuous(labels = label_percent(scale = 1), expand = c(0.01, 0)) +
  coord_cartesian(xlim = c(0, 88), ylim = c(0, 62)) +
  labs(
    title    = "The greener the city, the further it fell",
    subtitle = paste0("Green share of the urban area in ", comma(nrow(pair)), " cities"),
    x = "Green share in 1990", y = "Green share in 2020", caption = src
  )

ggsave("plot2.png", p2, width = 9.6, height = 7.4, dpi = 300, bg = "white")

# ---- Plot 3: a leaf for each city ------------------------------------------------------------------
leaf <- function(s) {
  y <- seq(0, 1, length.out = 80); w <- 0.40 * sin(pi * y^0.78)^1.15
  tibble(px = s * c(-w, rev(w)), py = s * c(y, rev(y)))
}
wanted <- c("Warsaw", "Lisbon", "Milan", "Rome", "Istanbul", "Beijing", "Madrid", "Vienna", "Manila", "Sydney",
            "Singapore", "Washington, D.C.", "Seattle", "Osaka", "London", "Buenos Aires", "Chicago", "Delhi",
            "Nairobi", "Toronto", "Rio de Janeiro", "Cairo", "Dublin", "Kyiv", "São Paulo", "Santiago", "Bogotá",
            "Stockholm", "Houston", "Moscow", "Bangkok", "Kuala Lumpur")
leaves <- pair |>
  mutate(short = recode(short, Kiev = "Kyiv", "Moskva" = "Moscow")) |>
  filter(short %in% wanted, !(short == "London" & country == "Canada"),
         !(short == "Santiago" & country != "Chile")) |>
  arrange(desc(change)) |>
  mutate(slot = row_number() - 1, cx = (slot %% 8) * 1.08, cy = -(slot %/% 8) * 1.5)
big <- sqrt(max(leaves$share_1990))
now  <- leaves |> mutate(poly = map(sqrt(share_2020) / big, leaf)) |> unnest(poly)
then <- leaves |> mutate(poly = map(sqrt(share_1990) / big, leaf)) |> unnest(poly)
vein <- leaves |>
  mutate(s = sqrt(share_2020) / big) |>
  expand_grid(k = c(0.22, 0.38, 0.54, 0.70), side = c(-1, 1)) |>
  mutate(w = 0.40 * sin(pi * (k + 0.12)^0.78)^1.15 * 0.72)

p3 <- ggplot(leaves) +
  geom_polygon(data = now, aes(cx + px, cy + py, group = short, fill = change > 0)) +
  geom_segment(data = mutate(leaves, s = sqrt(share_2020) / big),
               aes(cx, cy - 0.07, xend = cx, yend = cy + s * 0.93), colour = "white", linewidth = 0.35) +
  geom_segment(data = vein, aes(cx, cy + s * k, xend = cx + side * s * w, yend = cy + s * (k + 0.12)),
               colour = "white", linewidth = 0.25) +
  geom_segment(aes(cx, cy - 0.1, xend = cx, yend = cy), colour = "grey45", linewidth = 0.6) +
  geom_path(data = then, aes(cx + px, cy + py, group = short), colour = "grey25", linewidth = 0.45,
            linetype = "22") +
  geom_text(aes(cx, cy - 0.18, label = str_remove(short, ", D.C.")), size = 3.3, fontface = "bold", colour = "grey15") +
  geom_text(aes(cx, cy - 0.335, label = paste0(round(share_1990), "% to ", round(share_2020), "%")),
            size = 3, colour = "grey40") +
  scale_fill_manual(values = c(`TRUE` = gain, `FALSE` = loss), breaks = c(TRUE, FALSE), name = NULL,
                    labels = c("Greener than in 1990", "Less green")) +
  coord_equal(clip = "off") +
  labs(
    title    = "Thirty-two cities, leaf by leaf",
    subtitle = "Filled leaves show the green share in 2020, dashed outlines the share in 1990. Area is to scale.",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot3.png", p3, width = 10.2, height = 8.6, dpi = 300, bg = "white")

# ---- Plot 4: the thinning forest --------------------------------------------------------------------------
# One tree per city that was more than 30% green in 1990; it becomes a stump once it drops below.
forest <- green |>
  filter(year < 2025) |>
  mutate(start = share[year == 1990], .by = code) |>
  filter(start > 30) |>
  arrange(code, year) |>
  group_by(code) |>
  fill(share) |>
  ungroup() |>
  mutate(slot = dense_rank(desc(start + as.integer(factor(code)) * 1e-9)) - 1, x = slot %% 17, y = -(slot %/% 17) * 1.3,
         stands = share > 30) |>
  mutate(panel = paste0(year, ":  ", sum(stands), if_else(year == 1990, " cities above 30%", " left")), .by = year)
still <- forest |> filter(year == 2020, stands)

p4 <- ggplot(forest, aes(x, y)) +
  geom_segment(aes(xend = x, yend = y + if_else(stands, 0.5, 0.2), linewidth = stands), colour = "#8A6239") +
  geom_point(data = filter(forest, stands), aes(y = y + 0.72, fill = share), shape = 21, size = 4.7, stroke = 0) +
  facet_wrap(~panel, ncol = 2) +
  scale_linewidth_manual(values = c(`TRUE` = 0.9, `FALSE` = 2.1), guide = "none") +
  scale_fill_gradientn(colours = c("#8DBF63", "#3C8442", "#0D4A2A"), limits = c(30, 80), labels = label_percent(scale = 1),
                       guide = cbar("Share of the city that is green", 11)) +
  coord_cartesian(clip = "off") +
  labs(
    title    = "A forest of green cities, thinning by the decade",
    subtitle = paste0("Each tree is one of the ", n_distinct(forest$code), " cities that were more than 30% green in 1990.\n",
                      "It turns into a stump in any year the city is below that. ", nrow(still), " are still standing in 2020."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank(), strip.text = element_text(hjust = 0, size = rel(1.05)), panel.spacing = unit(18, "pt"))

ggsave("plot4.png", p4, width = 10.2, height = 8.2, dpi = 300, bg = "white")

# ---- Plot 5: gains and losses up to 2025 ------------------------------------------------------------------
latest <- green |>
  filter(year %in% c(1990, 2025)) |>
  pivot_wider(id_cols = c(country, code, short), names_from = year, values_from = share, names_prefix = "y") |>
  drop_na() |>
  mutate(change = y2025 - y1990,
         country = str_remove(country, " \\(.*") |> recode("United States of America" = "USA", "Russian Federation" = "Russia",
                                                          "Türkiye" = "Türkiye"),
         label = paste0(short, ", ", country))
ends <- bind_rows(slice_max(latest, change, n = 14), slice_min(latest, change, n = 14)) |>
  mutate(label = fct_reorder(label, change), way = if_else(change > 0, "Gained", "Lost") |> factor(c("Gained", "Lost")))

p5 <- ggplot(ends, aes(y1990, label, colour = way)) +
  geom_segment(aes(xend = y2025, yend = label), linewidth = 1.1,
               arrow = arrow(length = unit(5.5, "pt"), type = "closed")) +
  geom_point(shape = 21, fill = "white", size = 2.2, stroke = 0.9) +
  geom_text(aes(x = pmax(y1990, y2025), label = paste0(if_else(change > 0, "+", "\u2212"), abs(round(change)))),
            hjust = 0, nudge_x = 1.2, size = 3.2, colour = "grey30") +
  facet_grid(way ~ ., scales = "free_y", space = "free_y") +
  scale_colour_manual(values = c(Gained = gain, Lost = loss), guide = "none") +
  scale_x_continuous(labels = label_percent(scale = 1), limits = c(0, 78), expand = c(0.01, 0)) +
  labs(
    title    = "The biggest gains are a fraction of the biggest losses",
    subtitle = paste0("Change in green share from 1990 to 2025, in percentage points, among the ", nrow(latest),
                      " cities\nwith a 2025 figure. ", sum(latest$change > 0), " gained and ", sum(latest$change < 0), " lost."),
    x = "Green share of the urban area", y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(strip.text.y = element_blank(), panel.spacing.y = unit(14, "pt"))

ggsave("plot5.png", p5, width = 9, height = 8.6, dpi = 300, bg = "white")
