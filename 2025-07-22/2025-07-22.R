# TidyTuesday 2025-07-22 -- MTA Permanent Art Catalog
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-07-22
# 381 permanent artworks in New York's transit stations.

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

src  <- "Source: TidyTuesday 2025-07-22 - MTA Permanent Art Catalog"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-07-22/"
apal <- c(NYCT = "#0039A6", `Metro-North` = "#009B3A", LIRR = "#00985F",
          SIR = "#0078C6", `MTA Bus Company` = "#FF6319", `B&T` = "#6CBE45")

art   <- read_csv(paste0(base, "mta_art.csv"),       show_col_types = FALSE)
lines <- read_csv(paste0(base, "station_lines.csv"), show_col_types = FALSE)

# ---- Plot 1: four decades of commissions --------------------------------------
p1 <- art |>
  count(art_date, agency) |>
  mutate(agency = factor(agency, names(apal))) |>
  ggplot(aes(art_date, n, fill = agency)) +
  geom_col(width = 0.85) +
  scale_fill_manual(values = apal, name = NULL) +
  scale_x_continuous(breaks = seq(1980, 2020, 5)) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Public art installed in the transit system",
    subtitle = "Artworks by year of installation",
    x = NULL, y = "Artworks", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.6, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 2: the materials of transit art ---------------------------------------
p2_dat <- art |>
  mutate(material = str_to_lower(art_material)) |>
  separate_longer_delim(material, ", ") |>
  mutate(material = str_squish(material)) |>
  count(material) |>
  slice_max(n, n = 22, with_ties = FALSE) |>
  mutate(material = fct_reorder(material, n))

p2 <- ggplot(p2_dat, aes(n, material, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#B7C7E4", "#0039A6", "#001A4D"),
                       guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "What the artworks are made of",
    subtitle = "Materials listed in the catalogue",
    x = "Artworks", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 3: the busiest artists ---------------------------------------------------
p3_dat <- art |>
  count(artist, agency) |>
  slice_max(n, n = 22, with_ties = FALSE) |>
  mutate(artist = fct_reorder(str_trunc(artist, 30), n),
         agency = factor(agency, names(apal)))

p3 <- ggplot(p3_dat, aes(n, artist, fill = agency)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = apal, name = NULL) +
  scale_x_continuous(breaks = pretty_breaks(5), expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Artists with the most works in the system",
    subtitle = "Catalogued artworks per artist",
    x = "Artworks", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.8, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: art against interchange size -------------------------------------------
p4_dat <- lines |>
  count(station_name, name = "lines") |>
  left_join(count(art, station_name, name = "artworks"), by = "station_name") |>
  mutate(artworks = replace_na(artworks, 0))

p4_lab <- bind_rows(slice_max(p4_dat, lines, n = 8, with_ties = FALSE),
                    slice_max(p4_dat, artworks, n = 6, with_ties = FALSE)) |>
  distinct(station_name, .keep_all = TRUE)

p4 <- ggplot(p4_dat, aes(lines, artworks)) +
  geom_count(aes(colour = after_stat(n)), alpha = 0.9) +
  geom_text_repel(data = p4_lab, aes(label = station_name), size = 3,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 6, seed = 3, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_colour_viridis_c(option = "mako", direction = -1,
                         guide = cbar("Stations at this point")) +
  scale_size_area(max_size = 9, guide = "none") +
  labs(
    title    = "Do bigger stations get more art?",
    subtitle = "Artworks against the number of service lines at the station",
    x = "Lines serving the station", y = "Artworks", caption = src
  )

ggsave("plot4.png", p4, width = 9.2, height = 6, dpi = 300, bg = "white")

# ---- Plot 5: the lines with the most art ---------------------------------------------
p5_dat <- lines |>
  inner_join(select(art, station_name, art_title, art_date), by = "station_name",
             relationship = "many-to-many") |>
  count(line, name = "artworks") |>
  slice_max(artworks, n = 24, with_ties = FALSE) |>
  mutate(line = fct_reorder(line, artworks))

p5 <- ggplot(p5_dat, aes(artworks, line)) +
  geom_segment(aes(x = 0, xend = artworks, yend = line), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = artworks), size = 4.6) +
  scale_colour_gradientn(colours = c("#B7C7E4", "#0039A6", "#001A4D"),
                         guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  labs(
    title    = "Which lines run past the most art",
    subtitle = "Artworks at the stations each line serves",
    x = "Artworks reachable on the line", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.4, height = 6.4, dpi = 300, bg = "white")
