# TidyTuesday 2026-10-13: Frogs and Toads of the World
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-10-13
# AmphibiaWeb's list of 8,018 frog and toad species, with ranges, descriptions and threats.

library(tidyverse)
library(scales)
library(packcircles)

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

src  <- "Source: TidyTuesday 2026-10-13, AmphibiaWeb"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-10-13/"

pond <- "#DCEBE7"
yolk <- "#1E2B27"
pad  <- "#3C8442"
deep <- "#1F6F43"

# "NA" is also the country code of Namibia, so missing values are handled by hand:
# a range made of nothing but "NA" is missing, "NA" inside a longer list is Namibia
frogs <- read_csv(paste0(base, "frogs_and_toads_amphibiaweb.csv"), na = "", show_col_types = FALSE,
                  col_types = cols(.default = "c")) |>
  mutate(across(everything(), \(x) na_if(x, "NA")),
         across(c(description, trends_and_threats), \(x) str_to_lower(str_remove_all(x, "<[^>]+>"))))

ranges <- frogs |>
  filter(!is.na(isocc)) |>
  select(amphib_id, isocc) |>
  separate_longer_delim(isocc, ",") |>
  mutate(isocc = str_trim(isocc)) |>
  distinct()

# ---- Plot 1: frogspawn ----------------------------------------------------------------
# One egg per genus, packed into a clutch for its family; clutches are packed in turn.
eggs <- frogs |>
  count(family, genus) |>
  arrange(family, desc(n)) |>
  nest(.by = family) |>
  mutate(data = map(data, \(d) bind_cols(d, circleProgressiveLayout(d$n, sizetype = "area"))),
         data = map(data, \(d) mutate(d, x = x - (min(x - radius) + max(x + radius)) / 2, y = y - (min(y - radius) + max(y + radius)) / 2)),
         total = map_int(data, \(d) sum(d$n)), depth = map_dbl(data, \(d) max(radius <- d$radius - d$y)),
         named = rank(-total) <= 16,
         reach = map_dbl(data, \(d) max(sqrt(d$x^2 + d$y^2) + d$radius)) + if_else(named, 4.8, 0.9)) |>
  arrange(desc(reach))
clutch <- circleProgressiveLayout(eggs$reach, sizetype = "radius") |> select(fx = x, fy = y)
eggs   <- bind_cols(eggs, clutch) |> unnest(data) |> mutate(x = x + fx, y = y + fy, id = row_number())

ring   <- function(d, k, n = 60) {
  d |> cross_join(tibble(t = seq(0, 2 * pi, length.out = n))) |> mutate(px = x + k * radius * cos(t), py = y + k * radius * sin(t))
}
family_lab <- eggs |> filter(named) |> distinct(family, total, fx, fy, depth)
star       <- slice_max(eggs, n, n = 1)

p1 <- ggplot() +
  geom_polygon(data = ring(eggs, 0.97), aes(px, py, group = id), fill = "white", colour = "#A9CCC4", linewidth = 0.25, alpha = 0.8) +
  geom_polygon(data = ring(eggs, 0.46), aes(px, py, group = id), fill = yolk) +
  ggrepel::geom_text_repel(data = family_lab, aes(fx, fy - depth - 1.9, label = paste0(family, "  ", comma(total))), force = 0, force_pull = 0,
                           size = 3.1, colour = "#1E3A33", bg.color = pond, bg.r = 0.2, segment.colour = NA, max.overlaps = Inf) +
  annotate("text", x = star$x, y = star$y - 0.68 * star$radius, label = paste(star$genus, star$n), colour = "grey15", size = 2.9,
           fontface = "italic") +
  coord_equal(clip = "off") +
  labs(
    title    = paste0(comma(nrow(frogs)), " frogs and toads, laid as eggs"),
    subtitle = paste0("One egg per genus, sized by its number of species and laid beside the rest of its family.\n",
                      "The rain frogs of ", star$genus, " hold ", star$n, " species on their own. The 16 largest families are named."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank(), plot.background = element_rect(fill = pond, colour = NA),
        panel.background = element_rect(fill = pond, colour = NA))

ggsave("plot1.png", p1, width = 9.6, height = 10, dpi = 300, bg = pond)

# ---- Plot 2: where frogs live, and where they live only ---------------------------------------
equal_earth <- function(lon, lat) {
  a <- c(1.340264, -0.081106, 0.000893, 0.003796); t <- asin(sqrt(3) / 2 * sin(lat * pi / 180))
  tibble(X = 2 * sqrt(3) * lon * pi / 180 * cos(t) / (3 * (9 * a[4] * t^8 + 7 * a[3] * t^6 + 3 * a[2] * t^2 + a[1])),
         Y = a[4] * t^9 + a[3] * t^7 + a[2] * t^3 + a[1] * t)
}
middle <- map_data("world") |>
  summarise(area = abs(sum(long * lead(lat, default = first(lat)) - lead(long, default = first(long)) * lat)) / 2,
            long = mean(range(long)), lat = mean(range(lat)), .by = c(region, group)) |>
  slice_max(area, n = 1, by = region, with_ties = FALSE)

homes <- ranges |>
  mutate(only = n() == 1, .by = amphib_id) |>
  summarise(n = n(), endemic = sum(only), .by = isocc) |>
  left_join(as_tibble(maps::iso3166) |> distinct(a2, .keep_all = TRUE) |>
              transmute(isocc = a2, region = str_remove(mapname, "[:(].*")), by = "isocc") |>
  left_join(middle, by = "region") |>
  drop_na(long)
homes <- bind_cols(homes, equal_earth(homes$long, homes$lat)) |>
  mutate(r = sqrt(n) * 0.0118) |>
  arrange(desc(n))
moved <- circleRepelLayout(select(homes, X, Y, r), sizetype = "radius", wrap = FALSE, maxiter = 4000,
                           xlim = c(-3.2, 3.2), ylim = c(-1.7, 1.7))$layout
homes <- homes |> mutate(X = moved$x, Y = moved$y, id = row_number(),
                         region = recode(region, "Papua New Guinea" = "Papua\nNew Guinea", "Democratic Republic of the Congo" = "DR Congo"))
bubble <- function(d, r) d |> cross_join(tibble(t = seq(0, 2 * pi, length.out = 90))) |>
  mutate(px = X + {{ r }} * cos(t), py = Y + {{ r }} * sin(t))

p2 <- ggplot() +
  geom_polygon(data = bubble(homes, r), aes(px, py, group = id, fill = "Shared with other countries")) +
  geom_polygon(data = bubble(homes, sqrt(endemic) * 0.0118), aes(px, py, group = id, fill = "Found nowhere else")) +
  geom_text(data = filter(homes, n >= 250), aes(X, Y, label = paste0(region, "\n", endemic, " of ", comma(n))),
            size = rescale(sqrt(filter(homes, n >= 250)$n), c(2.1, 4.2)), colour = "white", lineheight = 0.92, fontface = "bold") +
  geom_text(data = filter(homes, between(n, 100, 249)), aes(X, Y, label = str_wrap(region, 9)), size = 1.9, colour = "white", lineheight = 0.88) +
  scale_fill_manual(values = c("Found nowhere else" = deep, "Shared with other countries" = "#8DBF9C"), name = NULL) +
  coord_equal() +
  labs(
    title    = "Madagascar shares almost none of its frogs",
    subtitle = "One bubble per country, sized by the number of frog and toad species.\nThe dark core is the species recorded in that country alone.",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot2.png", p2, width = 10.4, height = 6.8, dpi = 300, bg = "white")

# ---- Plot 3: the paint box ------------------------------------------------------------------------
paint <- tribble(
  ~colour,  ~hex,      ~rx,
  "brown",  "#7A5230", "\\bbrown(ish)?\\b",
  "white",  "#FFFFFF", "\\bwhit(e|ish)\\b",
  "yellow", "#F2C230", "\\byellow(ish)?\\b",
  "black",  "#1C1C1C", "\\bblack(ish)?\\b",
  "grey",   "#9A9A9A", "\\bgr[ea]y(ish)?\\b",
  "green",  "#4F9A3D", "\\bgreen(ish)?\\b",
  "red",    "#C5352B", "\\bred(dish)?\\b",
  "orange", "#EE8A2C", "\\borange\\b",
  "blue",   "#3673B8", "\\bblu(e|ish)\\b",
  "gold",   "#C9A03A", "\\bgold(en)?\\b",
  "pink",   "#EFA3B5", "\\bpink(ish)?\\b"
)
described <- frogs |> filter(!is.na(description))
painted <- paint |>
  mutate(hit = map(rx, \(k) described |> summarise(share = mean(str_detect(description, k)), n = n(), .by = family))) |>
  unnest(hit) |>
  filter(n >= 40)
overall <- paint |> mutate(share = map_dbl(rx, \(k) mean(str_detect(described$description, k))))
painted <- painted |>
  mutate(top = share == max(share), .by = family) |>
  mutate(colour = factor(colour, rev(overall$colour[order(-overall$share)])), family = fct_reorder(family, -n))

p3 <- ggplot(painted, aes(family, colour)) +
  geom_point(aes(size = share, fill = hex), shape = 21, colour = "grey55", stroke = 0.35) +
  geom_text(data = filter(painted, top), aes(label = percent(share, 1), colour = colour %in% c("white", "yellow")), size = 2.9, fontface = "bold") +
  geom_text(data = overall, aes(x = 15.4, y = colour, label = percent(share, 1)), size = 3.6, colour = "grey30") +
  annotate("text", x = 15.4, y = 11.85, label = "all", size = 3.6, fontface = "bold", colour = "grey30") +
  scale_colour_manual(values = c(`TRUE` = "grey15", `FALSE` = "white"), guide = "none") +
  scale_fill_identity() +
  scale_size_area(max_size = 15, guide = "none") +
  scale_x_discrete(position = "bottom", expand = expansion(add = c(0.7, 1.9))) +
  scale_y_discrete(expand = expansion(add = c(0.7, 1.1))) +
  labs(
    title    = "What colour is a frog? Brown, mostly",
    subtitle = paste0("Share of species descriptions that use each colour word, by family. ", comma(nrow(described)), " species are described.\n",
                      "The most used colour of each family is labelled."),
    x = NULL, y = NULL, caption = paste0(src, ". Families with at least 40 described species.")
  ) +
  theme(axis.text.x = element_text(angle = 40, hjust = 1), axis.text.y = element_text(size = rel(1.05)))

ggsave("plot3.png", p3, width = 10.2, height = 8, dpi = 300, bg = "white")

# ---- Plot 4: what we know, drawn as lily pads --------------------------------------------------------
fields <- c(common_name = "Common\nname", distribution = "Range", life_history = "Life\nhistory", description = "Looks",
            trends_and_threats = "Threats", larva = "Tadpole", relation_to_humans = "Ties to\npeople")
known <- frogs |>
  mutate(total = n(), .by = family) |>
  filter(dense_rank(-total) <= 16) |>
  summarise(across(all_of(names(fields)), \(x) mean(!is.na(x))), total = n(), .by = family) |>
  pivot_longer(all_of(names(fields)), names_to = "field", values_to = "share") |>
  mutate(cx = match(field, names(fields)) * 1.6, family = fct_reorder(family, total), cy = as.integer(family))
pads <- known |>
  filter(share > 0) |>
  cross_join(tibble(t = c(NA, seq(0.28, 2 * pi - 0.28, length.out = 60)))) |>
  mutate(r = 0.47 * sqrt(share), tilt = (cx * 1.7 + cy * 2.3),
         px = cx + if_else(is.na(t), 0, r * cos(t + tilt)), py = cy + if_else(is.na(t), 0, r * sin(t + tilt)))
allk <- frogs |> summarise(across(all_of(names(fields)), \(x) mean(!is.na(x)))) |> pivot_longer(everything()) |> mutate(cx = match(name, names(fields)) * 1.6)

p4 <- ggplot() +
  geom_polygon(data = pads, aes(px, py, group = interaction(family, field), fill = share)) +
  geom_text(data = allk, aes(cx, 17.2, label = percent(value, 1)), size = 4, fontface = "bold", colour = "grey20") +
  annotate("text", x = 0.6, y = 17.2, label = "All frogs", hjust = 1, size = 4, fontface = "bold", colour = "grey20") +
  scale_fill_gradientn(colours = c("#9CC98C", pad, "#0D4A2A"), limits = c(0, 1), guide = "none") +
  scale_x_continuous(breaks = seq_along(fields) * 1.6, labels = fields, position = "top", limits = c(0.55, 12), expand = c(0, 0)) +
  scale_y_continuous(breaks = seq_len(16), labels = levels(known$family), expand = expansion(add = c(0.6, 0.6))) +
  coord_equal(clip = "off") +
  labs(
    title    = "Three frogs in four are still little more than a name",
    subtitle = "Share of species in the 16 largest families with anything written under each heading.\nPads are sized by that share, and one that fills its row would cover every species.",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(plot.background = element_rect(fill = pond, colour = NA), panel.background = element_rect(fill = pond, colour = NA),
        axis.text.x.top = element_text(lineheight = 0.95, colour = "grey20"))

ggsave("plot4.png", p4, width = 8.8, height = 10.4, dpi = 300, bg = pond)

# ---- Plot 5: what the danger is called on each continent -----------------------------------------------------
danger <- c("Farming" = "agricultur|farm|crop|plantation|cultivat", "Logging" = "deforest|logging|timber|clearing|clearance|clear-cut",
            "Towns and roads" = "urban|settlement|road|housing|tourism|development", "Livestock" = "livestock|grazing|cattle|pasture",
            "Chytrid fungus" = "chytrid|batrachochytrium", "Pollution" = "pollut|pesticide|herbicide|fertili|contaminat|runoff",
            "Invasive species" = "invasive|introduced|alien|exotic|non-native", "Climate change" = "climate change|global warming|warming|drought|climatic",
            "Collecting and trade" = "pet trade|overcollect|over-collect|harvest|hunting|trade", "Mining" = "\\bmining|\\bmine\\b|quarry", "Fire" = "\\bfire")
north <- c("US", "CA", "MX", "GT", "BZ", "HN", "SV", "NI", "CR", "PA")
isles <- c("CU", "HT", "DO", "JM", "PR", "TT", "BS", "GP", "MQ", "DM", "LC", "GD", "VC", "BB", "AG", "KN", "MS", "AI", "KY", "VG", "VI", "TC")
worry <- ranges |>
  mutate(place = case_when(isocc %in% north ~ "North and\nCentral America", isocc %in% isles ~ "Caribbean",
                           TRUE ~ countrycode::countrycode(isocc, "iso2c", "continent", warn = FALSE)) |>
           recode(Americas = "South\nAmerica")) |>
  distinct(amphib_id, place) |>
  inner_join(frogs |> filter(!is.na(trends_and_threats)) |> select(amphib_id, trends_and_threats), by = "amphib_id") |>
  drop_na(place)
worry <- imap_dfr(danger, \(rx, k) worry |> summarise(share = mean(str_detect(trends_and_threats, rx)), n = n(), .by = place) |> mutate(threat = k)) |>
  mutate(top = share == max(share), .by = place) |>
  mutate(threat = fct_reorder(threat, share), place = fct_reorder(paste0(place, "\n(", n, ")"), -n))

p5 <- ggplot(worry, aes(place, threat)) +
  geom_tile(aes(fill = share), colour = "white", linewidth = 1.4) +
  geom_tile(data = filter(worry, top), fill = NA, colour = "grey10", linewidth = 0.9, width = 0.95, height = 0.93) +
  geom_text(aes(label = percent(share, 1), colour = share > 0.24), size = 3.7) +
  scale_fill_gradientn(colours = c("#FCF1E6", "#F3BE8C", "#D9742F", "#8E3413"), guide = "none") +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey25"), guide = "none") +
  scale_x_discrete(position = "top", expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "The fungus is an American story, farming a tropical one",
    subtitle = "Share of species accounts that mention each threat, with the most mentioned one outlined.\nThe number of accounts is in brackets.",
    x = NULL, y = NULL, caption = paste0(src, ". A species found on two continents counts in both.")
  ) +
  theme_tt(grid = "none") +
  theme(axis.text.x.top = element_text(colour = "grey20", lineheight = 0.95), axis.text.y = element_text(colour = "grey20"))

ggsave("plot5.png", p5, width = 10.2, height = 6.8, dpi = 300, bg = "white")
